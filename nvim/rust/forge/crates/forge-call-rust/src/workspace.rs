//! Build rust-analyzer's virtual source roots from captured manifests and source text.

mod registry;

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};

use forge_call_analysis::{Comparison, SideTiming, Sources};
use ra_ap_base_db::{
    AbsPathBuf, CrateBuilderId, CrateGraphBuilder, CrateName, CrateOrigin, CrateWorkspaceData,
    DependencyBuilder, Env, FileSet, SourceRoot,
};
use ra_ap_cfg::CfgOptions;
use ra_ap_hir::{Semantics, Symbol};
use ra_ap_ide::AnalysisHost;
use ra_ap_ide_db::ChangeWithProcMacros;
use ra_ap_syntax::Edition;
use ra_ap_vfs::{FileId, VfsPath};
use serde::Deserialize;

pub(super) type Files<'a> = BTreeMap<&'a str, FileId>;

/// Assign IDs from the union so that adding a file cannot reassign another
/// file's ID or move the standard library into a different range.
pub(super) struct Workspace<'a> {
    pub host: AnalysisHost,
    pub files: Files<'a>,
    /// Collect wrapper imports during declaration discovery on both sides.
    pub wrappers: BTreeMap<String, BTreeSet<String>>,
    registry: registry::Registry,
    previous: Option<&'a Sources>,
}

impl<'a> Workspace<'a> {
    pub fn new(comparison: &'a Comparison) -> Result<Self, String> {
        let mut files = Files::new();
        for path in comparison.before.keys().chain(comparison.after.keys()) {
            if path.ends_with(".rs") && !files.contains_key(path.as_str()) {
                let id = FileId::from_raw(u32::try_from(files.len()).map_err(|e| e.to_string())?);
                files.insert(path, id);
            }
        }
        Ok(Self {
            host: AnalysisHost::new(None), files, previous: None,
            wrappers: BTreeMap::new(), registry: registry::Registry::default(),
        })
    }

    pub fn load(
        &mut self,
        comparison: &Comparison,
        sources: &'a Sources,
        timing: &mut Option<SideTiming>,
    ) -> Result<(), String> {
        let started = timing.as_ref().map(|_| std::time::Instant::now());
        let previous = self.previous.replace(sources);
        let mut change = ChangeWithProcMacros::default();
        let mut structural = previous.is_none();
        for (&path, &id) in &self.files {
            let old = previous.and_then(|side| side.get(path));
            let new = sources.get(path);
            if old != new {
                structural |= old.is_none() || new.is_none();
                change.change_file(id, new.map(|text| text.to_string()));
            }
        }
        if structural || previous.is_some_and(|old| metadata(old).ne(metadata(sources))) {
            let files = self.files.iter()
                .filter(|(path, _)| sources.contains_key(**path))
                .map(|(&path, &id)| (path, id))
                .collect();
            configure(
                self, comparison, sources, &files, change, timing,
                previous.is_some_and(|old| manifests(old).next().is_some()),
            )?;
        } else {
            self.host.apply_change(change);
        }
        if let (Some(stats), Some(start)) = (timing.as_mut(), started) {
            stats.cached = previous.is_some();
            stats.workspace_us = super::microseconds(start);
        }
        Ok(())
    }
}

#[derive(Deserialize)]
#[serde(untagged)]
enum Dependency {
    Spec {
        package: Option<String>,
        path: Option<String>,
        workspace: Option<bool>,
        git: Option<String>,
        registry: Option<String>,
        #[serde(default)]
        features: Vec<String>,
        #[serde(rename = "default-features")]
        default_features: Option<bool>,
    },
    Version(serde::de::IgnoredAny),
}

#[derive(Deserialize, Default)]
struct Manifest {
    package: Option<Package>,
    lib: Option<Target>,
    #[serde(default)]
    bin: Vec<Target>,
    #[serde(default)]
    dependencies: BTreeMap<String, Dependency>,
    workspace: Option<WorkspaceManifest>,
}

#[derive(Deserialize)]
struct WorkspaceManifest {
    #[serde(default)]
    dependencies: BTreeMap<String, Dependency>,
}

#[derive(Deserialize)]
struct Package {
    name: String,
}

#[derive(Deserialize, Default)]
struct Target {
    name: Option<String>,
    path: Option<String>,
}

fn manifests(sources: &Sources) -> impl Iterator<Item = (&str, &str)> {
    sources.iter().filter_map(|(path, text)| Some((path.strip_suffix("Cargo.toml")?, text.as_ref())))
}

fn metadata(sources: &Sources) -> impl Iterator<Item = (&String, &std::sync::Arc<str>)> {
    sources.iter().filter(|(path, _)| path.ends_with("Cargo.toml") || path.ends_with("Cargo.lock"))
}

/// Load local packages and their modules without executing workspace code.
fn configure(
    workspace: &mut Workspace<'_>,
    comparison: &Comparison,
    sources: &Sources,
    files: &Files<'_>,
    mut change: ChangeWithProcMacros,
    timing: &mut Option<SideTiming>,
    library_cached: bool,
) -> Result<(), String> {
    let manifests: BTreeMap<_, _> = manifests(sources)
        .filter_map(|(dir, text)| Some((dir, toml::from_str::<Manifest>(text).ok()?)))
        .collect();
    let absolute = std::path::absolute(comparison.root.join(".")).map_err(|error| error.to_string())?;
    let cwd = AbsPathBuf::try_from(absolute.to_str().ok_or("Rust workspace path is not UTF-8")?)
        .map_err(|_| "Rust workspace path is not absolute")?;
    let mut graph = CrateGraphBuilder::default();
    let mut roots = HashSet::new();
    let mut libraries = HashMap::new();
    let mut packages = Vec::new();
    for (&dir, manifest) in &manifests {
        let Some(package) = &manifest.package else { continue };
        let mut targets = Vec::new();
        let lib = manifest.lib.as_ref();
        let name = lib.and_then(|lib| lib.name.as_deref()).unwrap_or(&package.name);
        let path = lib.and_then(|lib| lib.path.as_deref()).unwrap_or("src/lib.rs");
        if let Some(&file) = files.get(format!("{dir}{path}").as_str()) {
            let id = add_root(&mut graph, file, &cwd);
            libraries.insert(dir, (id, name));
            targets.push(id);
            roots.insert(file);
        }
        let binaries = manifest.bin.iter().filter_map(|bin| bin.path.as_deref());
        for path in binaries.chain(["src/main.rs"]) {
            if let Some(&file) = files.get(format!("{dir}{path}").as_str())
                && roots.insert(file)
            {
                targets.push(add_root(&mut graph, file, &cwd));
            }
        }
        packages.push((dir, manifest, targets));
    }
    let mut selected = registry::Selection::default();
    for (dir, manifest, targets) in packages {
        let imports: BTreeSet<_> = workspace.wrappers.iter()
            .filter(|(path, _)| sources.contains_key(*path) && package(path, &manifests) == Some(dir))
            .flat_map(|(_, names)| names.iter().map(String::as_str))
            .collect();
        for target in targets {
            if let Some(&(library, name)) = libraries.get(dir)
                && library != target
            {
                link(&mut graph, target, library, name);
            }
            for (alias, dependency) in &manifest.dependencies {
                let (base, spec) = match dependency {
                    Dependency::Spec { workspace: Some(true), .. } => {
                        let Some((base, spec)) = manifests.iter().rev().find_map(|(&root, manifest)| {
                            if !dir.starts_with(root) { return None }
                            Some((root, manifest.workspace.as_ref()?.dependencies.get(alias)?))
                        }) else { continue };
                        (base, spec)
                    }
                    _ => (dir, dependency),
                };
                if let Dependency::Spec { path: Some(path), package, .. } = spec {
                    let Some(destination) = resolve_dir(base, path) else { continue };
                    if let Some(&(library, name)) = libraries.get(destination.as_str()) {
                        link(&mut graph, target, library, if package.is_some() { alias } else { name });
                    }
                } else if imports.contains(alias.replace('-', "_").as_str()) {
                    let owner = &manifest.package.as_ref().expect("local package").name;
                    selected.include(sources, dir, owner, target, alias, spec, dependency);
                }
            }
        }
    }
    // A detached review may have no manifest but still contain a module tree.
    for (&path, &file) in files {
        if matches!(path.rsplit('/').next(), Some("lib.rs" | "main.rs"))
            && roots.insert(file)
        {
            add_root(&mut graph, file, &cwd);
        }
    }
    let mut source_roots = local_roots(files, &manifests);
    if self::manifests(sources).next().is_some() {
        let loading = timing.as_ref().map(|_| std::time::Instant::now());
        workspace.registry.attach(
            selected, &mut graph, &mut change, &mut source_roots, &cwd,
            workspace.files.len() + library_files().map_or(0, Sources::len),
        );
        let clients: Vec<_> = graph.iter().collect();
        if let Some(library) = standard_library(
            &mut graph, &mut change, &cwd, workspace.files.len(), clients, library_cached,
        ) {
            source_roots.insert(0, library);
        }
        if let (Some(stats), Some(start)) = (timing.as_mut(), loading) {
            stats.library_us = super::microseconds(start);
        }
    }
    change.set_roots(source_roots);
    // Determining module ownership can force every dependency's definition map.
    // Only probe files outside packages, where we need synthetic crate roots.
    let loose: Vec<_> = comparison.changed.iter().filter_map(|path| {
        let &file = files.get(path.as_str())?;
        (!roots.contains(&file) && package(path, &manifests).is_none()).then_some(file)
    }).collect();
    if loose.is_empty() {
        change.set_crate_graph(graph);
        workspace.host.apply_change(change);
        return Ok(());
    }
    change.set_crate_graph(graph.clone());
    workspace.host.apply_change(change);
    let semantics = Semantics::new(workspace.host.raw_database());
    let mut detached = false;
    for file in loose {
        if semantics.file_to_module_def(file).is_none() {
            add_root(&mut graph, file, &cwd);
            detached = true;
        }
    }
    if detached {
        let mut change = ChangeWithProcMacros::default();
        change.set_crate_graph(graph);
        workspace.host.apply_change(change);
    }
    Ok(())
}

fn package<'a>(path: &'a str, manifests: &BTreeMap<&str, Manifest>) -> Option<&'a str> {
    path.rmatch_indices('/')
        .map(|(index, _)| &path[..=index])
        .chain([""])
        .find(|dir| manifests.get(dir).is_some_and(|manifest| manifest.package.is_some()))
}

/// rust-analyzer searches all targets in a file's source root for its module.
/// Keep sibling packages separate and let detached files share a fallback root.
fn local_roots(files: &Files<'_>, manifests: &BTreeMap<&str, Manifest>) -> Vec<SourceRoot> {
    let mut sets = BTreeMap::<_, FileSet>::new();
    for (&path, &file) in files {
        let owner = package(path, manifests).unwrap_or("");
        sets.entry(owner).or_default().insert(file, VfsPath::new_virtual_path(format!("/{path}")));
    }
    sets.into_values().map(SourceRoot::new_local).collect()
}

/// Normalize an in-repository dependency without consulting the checkout.
fn resolve_dir(base: &str, path: &str) -> Option<String> {
    if path.starts_with('/') { return None }
    let mut parts = Vec::new();
    for part in base.split('/').chain(path.split('/')) {
        match part {
            "" | "." => {}
            ".." => { parts.pop()?; }
            _ => parts.push(part),
        }
    }
    Some(parts.into_iter().map(|part| format!("{part}/")).collect())
}

/// Create a source-only crate with tests and procedural macros disabled.
fn add_root(graph: &mut CrateGraphBuilder, file: FileId, cwd: &AbsPathBuf) -> CrateBuilderId {
    add_crate(graph, file, cwd, CrateOrigin::Local { repo: None, name: None })
}

fn add_crate(graph: &mut CrateGraphBuilder, file: FileId, cwd: &AbsPathBuf, origin: CrateOrigin) -> CrateBuilderId {
    configured_crate(graph, file, cwd, origin, Edition::CURRENT, &BTreeSet::new())
}

fn configured_crate(
    graph: &mut CrateGraphBuilder, file: FileId, cwd: &AbsPathBuf, origin: CrateOrigin,
    edition: Edition, features: &BTreeSet<String>,
) -> CrateBuilderId {
    let mut cfg = CfgOptions::default();
    for feature in features {
        cfg.insert_key_value(Symbol::intern("feature"), Symbol::intern(feature));
    }
    for (key, value) in [
        ("target_has_atomic", "ptr"),
        ("target_arch", std::env::consts::ARCH),
        ("target_os", std::env::consts::OS),
        ("target_family", std::env::consts::FAMILY),
        ("target_pointer_width", &usize::BITS.to_string()),
    ] {
        cfg.insert_key_value(Symbol::intern(key), Symbol::intern(value));
    }
    cfg.insert_atom(Symbol::intern(std::env::consts::FAMILY));
    graph.add_crate_root(
        file, edition, None, None, cfg, None,
        Env::default(), origin,
        Vec::new(), false, cwd.clone().into(),
        CrateWorkspaceData {
            target: Err("source-only analysis has no target layout".into()),
            toolchain: None,
        }.into(),
    )
}

/// Read the host toolchain's rust-src once. A reviewed rust-toolchain file
/// must never trigger toolchain installation or change the active sysroot.
fn library_files() -> Option<&'static Sources> {
    static LIBRARY: std::sync::OnceLock<Option<Sources>> = std::sync::OnceLock::new();
    LIBRARY.get_or_init(|| {
        let root = std::env::var_os("RUST_SRC_PATH").map(std::path::PathBuf::from)
            .filter(|path| path.is_absolute()).or_else(|| {
                let home = option_env!("RUSTUP_HOME").map(std::path::PathBuf::from)
                    .or_else(|| std::env::home_dir().map(|home| home.join(".rustup")))?;
                Some(home.join("toolchains").join(option_env!("RUSTUP_TOOLCHAIN")?)
                    .join("lib/rustlib/src/rust/library"))
            })?;
        let mut sources = Sources::new();
        let mut pending = vec!["core/src".to_owned(), "alloc/src".to_owned(), "std/src".to_owned()];
        while let Some(dir) = pending.pop() {
            for entry in std::fs::read_dir(root.join(&dir)).ok()?.flatten() {
                let kind = entry.file_type().ok()?;
                let relative = format!("{dir}/{}", entry.file_name().to_str()?);
                if kind.is_dir() {
                    pending.push(relative);
                } else if kind.is_file() && relative.ends_with(".rs") {
                    sources.insert(relative, std::fs::read_to_string(entry.path()).ok()?.into());
                }
            }
        }
        Some(sources)
    }).as_ref()
}

fn standard_library(
    graph: &mut CrateGraphBuilder,
    change: &mut ChangeWithProcMacros,
    cwd: &AbsPathBuf,
    start: usize,
    clients: Vec<CrateBuilderId>,
    cached: bool,
) -> Option<SourceRoot> {
    let mut files = FileSet::default();
    let mut roots = HashMap::new();
    for (index, (path, text)) in library_files()?.iter().enumerate() {
        let file = FileId::from_raw(u32::try_from(start + index).ok()?);
        files.insert(file, VfsPath::new_virtual_path(format!("/rust-src/{path}")));
        if !cached {
            change.change_file(file, Some(text.to_string()));
        }
        if let Some(name) = path.strip_suffix("/src/lib.rs") {
            roots.insert(name, add_crate(graph, file, cwd, CrateOrigin::Lang(name.into())));
        }
    }
    let core = *roots.get("core")?;
    let alloc = *roots.get("alloc")?;
    let std = *roots.get("std")?;
    link(graph, alloc, core, "core");
    link(graph, std, core, "core");
    link(graph, std, alloc, "alloc");
    for client in clients {
        for (name, library) in [("core", core), ("alloc", alloc), ("std", std)] {
            let dependency = DependencyBuilder::with_prelude(
                CrateName::normalize_dashes(name), library, name != "alloc", true,
            );
            let _ = graph.add_dep(client, dependency);
        }
    }
    Some(SourceRoot::new_library(files))
}

/// Leave invalid cyclic dependencies unresolved.
fn link(graph: &mut CrateGraphBuilder, from: CrateBuilderId, to: CrateBuilderId, name: &str) {
    let dependency = DependencyBuilder::new(CrateName::normalize_dashes(name), to);
    let _ = graph.add_dep(from, dependency);
}

// The returned calls cannot reveal how many unrelated crates rust-analyzer
// searched to find the module that owns each source file.
#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn module_lookup_only_considers_targets_in_the_nearest_package() {
        let sources = Sources::from([
            ("Cargo.toml".into(), "[workspace]".into()),
            ("app/Cargo.toml".into(), "[package]\nname='app'".into()),
            ("app/src/lib.rs".into(), "mod shared;".into()),
            ("app/src/main.rs".into(), "mod shared;".into()),
            ("app/src/shared.rs".into(), "".into()),
            ("app/api/Cargo.toml".into(), "[package]\nname='api'".into()),
            ("app/api/src/lib.rs".into(), "mod service;".into()),
            ("app/api/src/service.rs".into(), "".into()),
            ("loose/lib.rs".into(), "".into()),
        ]);
        let comparison = Comparison { after: sources, ..Comparison::default() };
        let mut workspace = Workspace::new(&comparison).unwrap();
        workspace.load(&comparison, &comparison.after, &mut None).unwrap();
        let database = workspace.host.raw_database();
        let crates = |path: &str| ra_ap_base_db::relevant_crates(database, workspace.files[path]);
        assert_eq!(crates("app/src/shared.rs").len(), 2);
        assert_eq!(crates("app/api/src/service.rs").len(), 1);
        assert_eq!(crates("loose/lib.rs").len(), 1);
        assert_ne!(crates("app/api/src/service.rs"), crates("loose/lib.rs"));
    }
}
