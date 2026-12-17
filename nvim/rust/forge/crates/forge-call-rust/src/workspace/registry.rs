//! Read locked wrapper libraries from Cargo's local crates.io cache.

use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::path::PathBuf;

use forge_call_analysis::Sources;
use ra_ap_base_db::{AbsPathBuf, CrateBuilderId, CrateGraphBuilder, CrateOrigin, FileSet, SourceRoot};
use ra_ap_hir::Symbol;
use ra_ap_ide_db::ChangeWithProcMacros;
use ra_ap_syntax::Edition;
use ra_ap_vfs::{FileId, VfsPath};
use serde::Deserialize;

use super::{Dependency, Target, configured_crate, link};

#[derive(Default)]
pub(super) struct Selection {
    locks: BTreeMap<String, Option<Lockfile>>,
    libraries: BTreeMap<String, Requested>,
}

#[derive(Default)]
struct Requested {
    clients: Vec<(CrateBuilderId, String)>,
    features: BTreeSet<String>,
}

#[derive(Deserialize)]
struct Lockfile {
    package: Vec<Locked>,
}

#[derive(Deserialize)]
struct Locked {
    name: String,
    version: String,
    source: Option<String>,
    #[serde(default)]
    dependencies: Vec<String>,
}

impl Selection {
    /// Resolve each direct edge against the closest captured lockfile. Skip
    /// ambiguous versions and dependencies from Git or alternate registries.
    pub(super) fn include(
        &mut self, sources: &Sources, dir: &str, owner: &str, target: CrateBuilderId,
        alias: &str, spec: &Dependency, dependency: &Dependency,
    ) {
        let name = match spec {
            Dependency::Spec { package, git: None, registry: None, .. } => package.as_deref().unwrap_or(alias),
            Dependency::Version(_) => alias,
            _ => return,
        };
        let Some((path, text)) = dir.rmatch_indices('/').map(|(index, _)| &dir[..=index])
            .chain([""]).find_map(|prefix| sources.get_key_value(&format!("{prefix}Cargo.lock")))
        else { return };
        let Some(lock) = self.locks.entry(path.clone()).or_insert_with(|| toml::from_str(text).ok())
        else { return };
        let Some(parent) = lock.package.iter().find(|p| p.source.is_none() && p.name == owner)
        else { return };
        let mut matches = lock.package.iter().filter(|p| {
            p.name == name && p.source.as_deref() == Some("registry+https://github.com/rust-lang/crates.io-index")
                && parent.dependencies.iter().any(|item| {
                    let mut parts = item.split_whitespace();
                    parts.next() == Some(name) && parts.next().is_none_or(|v| v == p.version)
                        && parts.next().is_none_or(|source| Some(source.trim_matches(['(', ')'])) == p.source.as_deref())
                })
        });
        let Some(package) = matches.next() else { return };
        if matches.next().is_some() || !name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'-' || b == b'_')
            || !package.version.bytes().all(|b| b.is_ascii_alphanumeric() || b".+-".contains(&b))
        {
            return;
        }
        let library = self.libraries.entry(format!("{name}-{}", package.version)).or_default();
        library.clients.push((target, alias.to_owned()));
        if !matches!(spec, Dependency::Spec { default_features: Some(false), .. }) {
            library.features.insert("default".into());
        }
        for source in [dependency, spec] {
            if let Dependency::Spec { features, .. } = source {
                library.features.extend(features.iter().cloned());
            }
        }
    }
}

/// Keep immutable file IDs and text stable when the other revision changes roots.
#[derive(Default)]
pub(super) struct Registry {
    loaded: BTreeMap<String, Option<Library>>,
    count: usize,
}

struct Library {
    root: FileId,
    files: FileSet,
    manifest: Manifest,
}

#[derive(Deserialize)]
struct Manifest {
    package: Package,
    lib: Option<Target>,
    #[serde(default)]
    features: BTreeMap<String, Vec<String>>,
}

#[derive(Deserialize)]
struct Package {
    name: String,
    version: String,
    edition: Option<String>,
}

impl Registry {
    /// Give the selected packages library roots and link only their local consumers.
    pub(super) fn attach(
        &mut self, selection: Selection, graph: &mut CrateGraphBuilder,
        change: &mut ChangeWithProcMacros, roots: &mut Vec<SourceRoot>, cwd: &AbsPathBuf,
        start: usize,
    ) {
        for (key, requested) in selection.libraries {
            let library = self.loaded.entry(key.clone()).or_insert_with(|| {
                Library::load(&key, start, &mut self.count, change)
            });
            let Some(library) = library else { continue };
            let manifest = &library.manifest;
            let mut features = BTreeSet::new();
            let mut pending: Vec<_> = requested.features.into_iter().collect();
            while let Some(feature) = pending.pop() {
                if features.insert(feature.clone()) && let Some(members) = manifest.features.get(&feature) {
                    pending.extend(members.iter().filter(|item| manifest.features.contains_key(*item)).cloned());
                }
            }
            let origin = CrateOrigin::Library { repo: None, name: Symbol::intern(&manifest.package.name) };
            let edition = manifest.package.edition.as_deref().and_then(|edition| edition.parse().ok())
                .unwrap_or(Edition::DEFAULT);
            let id = configured_crate(graph, library.root, cwd, origin, edition, &features);
            roots.push(SourceRoot::new_library(library.files.clone()));
            for (target, alias) in requested.clients {
                link(graph, target, id, &alias);
            }
        }
    }
}

impl Library {
    fn load(key: &str, start: usize, count: &mut usize, change: &mut ChangeWithProcMacros) -> Option<Self> {
        let home = std::env::var_os("CARGO_HOME").map(PathBuf::from)
            .filter(|path| path.is_absolute())
            .or_else(|| std::env::home_dir().map(|home| home.join(".cargo")))?;
        let root = fs::read_dir(home.join("registry/src")).ok()?.flatten()
            .filter(|entry| entry.file_name().to_string_lossy().starts_with("index.crates.io-"))
            .map(|entry| entry.path().join(key))
            .find(|dir| dir.join(".cargo-ok").is_file())?;
        let manifest: Manifest = toml::from_str(&fs::read_to_string(root.join("Cargo.toml")).ok()?).ok()?;
        if format!("{}-{}", manifest.package.name, manifest.package.version) != key {
            return None;
        }
        let entry = manifest.lib.as_ref().and_then(|lib| lib.path.as_deref()).unwrap_or("src/lib.rs");
        // Stage the source text first. A missing module or interrupted cache
        // extraction must not leave database inputs outside a source root.
        let mut sources = BTreeMap::new();
        let mut pending = vec!["src".to_owned()];
        while let Some(dir) = pending.pop() {
            for child in fs::read_dir(root.join(&dir)).ok()?.flatten() {
                let kind = child.file_type().ok()?;
                let path = format!("{dir}/{}", child.file_name().to_str()?);
                if kind.is_dir() {
                    pending.push(path);
                } else if kind.is_file() && path.ends_with(".rs") {
                    sources.insert(path, fs::read_to_string(child.path()).ok()?);
                }
            }
        }
        if !sources.contains_key(entry) {
            return None;
        }
        let mut files = FileSet::default();
        let mut library = None;
        for (path, text) in sources {
            let id = FileId::from_raw(u32::try_from(start + *count).ok()?);
            *count += 1;
            if path == entry {
                library = Some(id);
            }
            files.insert(id, VfsPath::new_virtual_path(format!("/registry/{key}/{path}")));
            change.change_file(id, Some(text));
        }
        Some(Self { root: library?, files, manifest })
    }
}
