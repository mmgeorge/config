use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};

use forge_syntax::syntax::{ConfigurationFormat, DeclarationIndex};

use super::DeclarationDesign;

#[derive(Clone, Debug, Eq, PartialEq)]
pub(super) struct ReviewFile {
    pub baseline: String,
    pub proposed: String,
}

/// Borrow both names of a file while ordering it by dependencies.
#[derive(Clone, Copy)]
pub(super) struct ReviewFileRef<'path> {
    pub(super) baseline: &'path str,
    pub(super) proposed: &'path str,
}

type SourceText<'source> = BTreeMap<&'source str, &'source str>;

#[derive(Clone, Debug)]
struct Package {
    manifest: String,
    directory: String,
    name: String,
    language: Language,
    root: Vec<(String, u8)>,
}

#[derive(Clone, Debug)]
struct Workspace {
    path: String,
    directory: String,
    language: Language,
    member: Vec<String>,
    exclude: Vec<String>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Language {
    Rust,
    Typescript,
}

#[derive(Clone, Debug, Eq, PartialEq)]
struct Edge {
    destination: String,
    kind: u8,
    position: u32,
}

/// Orders changed and explicitly included snapshots by package and declaration dependencies.
pub(super) fn order(
    design: &DeclarationDesign,
    included: &HashSet<String>,
) -> crate::error::Result<Vec<ReviewFile>> {
    let mut source = design
        .parsed()?
        .proposed
        .iter()
        .map(|(path, text)| (path.as_str(), text.as_str()))
        .collect::<SourceText<'_>>();
    for (path, file) in &design.baseline {
        if design.moved.contains_key(path) {
            continue;
        }
        source.entry(path.as_str()).or_insert(file.text.as_str());
    }
    let destination = design
        .moved
        .values()
        .map(String::as_str)
        .collect::<HashSet<_>>();
    let files = design
        .changed_path_refs()
        .chain(included.iter().map(String::as_str))
        .filter(|path| !destination.contains(*path))
        .map(|path| ReviewFileRef {
            baseline: path,
            proposed: design.moved.get(path).map_or(path, String::as_str),
        });
    Ok(order_files(
        &source,
        files,
        design
            .document
            .walkthrough
            .iter()
            .map(|step| step.path.as_str()),
    )
    .into_iter()
    .map(|file| ReviewFile {
        baseline: file.baseline.to_owned(),
        proposed: file.proposed.to_owned(),
    })
    .collect())
}

/// Order file pairs against borrowed declarations and optional authored walkthrough paths.
pub(super) fn order_files<'path>(
    source: &BTreeMap<&'path str, &'path str>,
    files: impl IntoIterator<Item = ReviewFileRef<'path>>,
    walkthrough: impl IntoIterator<Item = &'path str>,
) -> Vec<ReviewFileRef<'path>> {
    let mut changed_identity = HashMap::new();
    for file in files {
        changed_identity.insert(file.proposed, file);
        changed_identity.insert(file.baseline, file);
    }
    if changed_identity.is_empty() {
        return Vec::new();
    }

    let packages = discover_packages(source);
    let workspaces = discover_workspaces(source);
    let package_workspace = assign_workspaces(&packages, &workspaces);
    let package_by_file = packages_by_file(source, &packages);
    let mut edge = HashMap::<String, Vec<Edge>>::new();
    for (&path, &text) in source {
        let mut outgoing = Vec::new();
        match extension(path) {
            "rs" | "ts" | "tsx" | "mts" | "cts" | "lua" => {
                if let Ok(index) = super::analysis::index(path, text) {
                    match extension(path) {
                        "rs" => rust_edges(path, &index, source, &packages, &package_by_file, &mut outgoing),
                        "lua" => lua_edges(path, &index, source, &mut outgoing),
                        _ => {
                            typescript_edges(path, &index, source, &packages, &package_by_file, &mut outgoing)
                        }
                    }
                }
            }
            _ => {}
        }
        outgoing.retain(|item| item.destination != path);
        outgoing.sort_by(|left, right| {
            (left.kind, left.position, &left.destination).cmp(&(
                right.kind,
                right.position,
                &right.destination,
            ))
        });
        outgoing.dedup_by(|left, right| left.destination == right.destination);
        edge.insert(path.to_owned(), outgoing);
    }

    let package_edge = package_edges(&packages, &package_by_file, &edge, source);
    let package_order = topological_groups(
        &packages.keys().cloned().collect::<Vec<_>>(),
        &package_edge,
        &package_workspace,
    );
    let mut file_order = Vec::new();
    let mut visited = HashSet::new();
    let mut workspace_configuration = source
        .keys()
        .copied()
        .filter(|path| {
            !package_by_file.contains_key(*path) && parent(path).is_empty() && is_configuration(path)
        })
        .map(str::to_owned)
        .collect::<Vec<_>>();
    workspace_configuration.extend(workspaces.keys().cloned());
    workspace_configuration.sort();
    workspace_configuration.dedup();
    traverse_scope(
        &workspace_configuration,
        &workspace_configuration,
        &edge,
        &mut visited,
        &mut file_order,
    );
    for package_group in package_order {
        for package_id in package_group {
            let package = &packages[&package_id];
            let mut files = package_by_file
                .iter()
                .filter(|(_, identity)| **identity == package_id)
                .map(|(path, _)| path.clone())
                .collect::<Vec<_>>();
            let mut roots = vec![package.manifest.clone()];
            let configuration = package_configuration(&package.directory, source);
            files.extend(configuration.iter().cloned());
            roots.extend(configuration);
            let mut target = package.root.clone();
            target.sort_by(|left, right| (left.1, &left.0).cmp(&(right.1, &right.0)));
            roots.extend(target.into_iter().map(|(path, _)| path));
            traverse_scope(&files, &roots, &edge, &mut visited, &mut file_order);
        }
    }
    let loose = source
        .keys()
        .copied()
        .filter(|path| !package_by_file.contains_key(*path))
        .map(str::to_owned)
        .collect::<Vec<_>>();
    let loose_roots = loose
        .iter()
        .filter(|path| is_configuration(path))
        .cloned()
        .collect::<Vec<_>>();
    traverse_scope(&loose, &loose_roots, &edge, &mut visited, &mut file_order);
    let mut emitted = HashSet::new();
    let mut result = Vec::new();
    for path in file_order {
        if let Some(file) = changed_identity.get(path.as_str())
            && emitted.insert(file.baseline)
        {
            result.push(*file);
        }
    }
    let mut first_step = HashMap::new();
    for (index, path) in walkthrough.into_iter().enumerate() {
        first_step.entry(path).or_insert(index);
    }
    if !first_step.is_empty() {
        // A stable sort preserves the dependency order among uncommented files.
        result.sort_by_key(|file| first_step.get(file.proposed).copied().unwrap_or(usize::MAX));
    }
    result
}

#[derive(serde::Deserialize)]
struct CargoManifest {
    package: CargoPackage,
    lib: Option<CargoTarget>,
    #[serde(default)]
    bin: Vec<CargoTarget>,
    #[serde(default)]
    example: Vec<CargoTarget>,
    #[serde(default)]
    test: Vec<CargoTarget>,
    #[serde(default)]
    bench: Vec<CargoTarget>,
}

#[derive(serde::Deserialize)]
struct CargoPackage {
    name: Option<String>,
    build: Option<BuildScript>,
    autobins: Option<bool>,
    autoexamples: Option<bool>,
    autotests: Option<bool>,
    autobenches: Option<bool>,
}

#[derive(serde::Deserialize)]
#[serde(untagged)]
enum BuildScript {
    Path(String),
    Enabled(bool),
}

#[derive(serde::Deserialize)]
struct CargoTarget {
    name: Option<String>,
    path: Option<String>,
}

#[derive(serde::Deserialize)]
struct NodePackage {
    name: Option<String>,
    exports: Option<PackageEntry>,
    source: Option<PackageEntry>,
    module: Option<PackageEntry>,
    main: Option<PackageEntry>,
    types: Option<PackageEntry>,
    typings: Option<PackageEntry>,
    bin: Option<PackageEntry>,
}

/// Conditional exports and fallback lists can nest. A null target blocks an export.
#[derive(serde::Deserialize)]
#[serde(untagged)]
enum PackageEntry {
    Path(String),
    Conditions(BTreeMap<String, PackageEntry>),
    Fallbacks(Vec<PackageEntry>),
    Blocked(()),
    Unsupported(serde::de::IgnoredAny),
}

fn discover_packages(source: &SourceText<'_>) -> BTreeMap<String, Package> {
    let mut result = BTreeMap::new();
    for (&path, &text) in source {
        let directory = parent(path);
        if path.ends_with("Cargo.toml") {
            let Ok(manifest) = toml::from_str::<CargoManifest>(text) else {
                continue;
            };
            let package = manifest.package;
            let name = package.name.unwrap_or_else(|| directory.clone());
            let mut root = Vec::new();
            let library = manifest.lib.and_then(|library| library.path);
            add_root(
                &mut root,
                &directory,
                library.as_deref().unwrap_or("src/lib.rs"),
                3,
                source,
            );
            for (targets, automatic, priority, root_directory) in [
                (manifest.bin, package.autobins, 2, "src/bin"),
                (manifest.example, package.autoexamples, 1, "examples"),
                (manifest.test, package.autotests, 4, "tests"),
                (manifest.bench, package.autobenches, 5, "benches"),
            ] {
                for target in targets {
                    if let Some(path) = target.path {
                        add_root(&mut root, &directory, &path, priority, source);
                    } else if let Some(name) = target.name {
                        for path in [
                            format!("{root_directory}/{name}.rs"),
                            format!("{root_directory}/{name}/main.rs"),
                        ] {
                            add_root(&mut root, &directory, &path, priority, source);
                        }
                    }
                }
                if automatic == Some(false) {
                    continue;
                }
                if root_directory == "src/bin" {
                    add_root(&mut root, &directory, "src/main.rs", priority, source);
                }
                let prefix = join(&directory, root_directory);
                for candidate in source.keys().filter(|candidate| {
                    candidate.starts_with(&format!("{prefix}/")) && candidate.ends_with(".rs")
                }) {
                    if candidate.matches('/').count() <= prefix.matches('/').count() + 1
                        || candidate.ends_with("/main.rs")
                    {
                        root.push(((*candidate).to_owned(), priority));
                    }
                }
            }
            match package.build {
                Some(BuildScript::Path(path)) => add_root(&mut root, &directory, &path, 0, source),
                Some(BuildScript::Enabled(false)) => {}
                _ => add_root(&mut root, &directory, "build.rs", 0, source),
            }
            result.insert(
                path.to_owned(),
                Package {
                    manifest: path.to_owned(),
                    directory,
                    name,
                    language: Language::Rust,
                    root,
                },
            );
        } else if path.ends_with("package.json") {
            let Ok(manifest) = serde_json::from_str::<NodePackage>(text) else {
                continue;
            };
            let name = manifest.name.unwrap_or_else(|| directory.clone());
            let mut root = Vec::new();
            for entry in [
                manifest.exports,
                manifest.source,
                manifest.module,
                manifest.main,
                manifest.types,
                manifest.typings,
            ]
            .into_iter()
            .flatten()
            {
                collect_package_roots(&entry, &directory, source, &mut root, 1);
            }
            if let Some(bin) = manifest.bin {
                collect_package_roots(&bin, &directory, source, &mut root, 0);
            }
            result.insert(
                path.to_owned(),
                Package {
                    manifest: path.to_owned(),
                    directory,
                    name,
                    language: Language::Typescript,
                    root,
                },
            );
        }
    }
    result
}

#[derive(serde::Deserialize)]
struct CargoWorkspaceManifest {
    workspace: CargoWorkspace,
}

#[derive(serde::Deserialize)]
struct CargoWorkspace {
    #[serde(default)]
    members: Vec<String>,
    #[serde(default)]
    exclude: Vec<String>,
}

#[derive(serde::Deserialize)]
struct NodeWorkspaceManifest {
    workspaces: NodeWorkspaces,
}

#[derive(serde::Deserialize)]
#[serde(untagged)]
enum NodeWorkspaces {
    Members(Vec<String>),
    Packages { packages: Vec<String> },
}

fn discover_workspaces(source: &SourceText<'_>) -> BTreeMap<String, Workspace> {
    let mut result = BTreeMap::new();
    for (&path, &text) in source {
        let directory = parent(path);
        let (language, patterns, excludes) = if path.ends_with("Cargo.toml") {
            let Ok(manifest) = toml::from_str::<CargoWorkspaceManifest>(text) else {
                continue;
            };
            (
                Language::Rust,
                manifest.workspace.members,
                manifest.workspace.exclude,
            )
        } else if path.ends_with("package.json") {
            let Ok(manifest) = serde_json::from_str::<NodeWorkspaceManifest>(text) else {
                continue;
            };
            let (NodeWorkspaces::Members(patterns)
            | NodeWorkspaces::Packages { packages: patterns }) = manifest.workspaces;
            (Language::Typescript, patterns, Vec::new())
        } else if path.ends_with("pnpm-workspace.yaml") {
            let mut patterns = Vec::new();
            let mut excludes = Vec::new();
            let mut in_packages = false;
            for line in text.lines() {
                let trimmed = line.trim();
                if trimmed == "packages:" {
                    in_packages = true;
                    continue;
                }
                if !in_packages {
                    continue;
                }
                if !line.starts_with([' ', '\t']) && !trimmed.is_empty() {
                    break;
                }
                let Some(value) = trimmed.strip_prefix('-') else {
                    continue;
                };
                let value = value.trim().trim_matches(['\'', '"']);
                if let Some(excluded) = value.strip_prefix('!') {
                    excludes.push(excluded.to_owned());
                } else if !value.is_empty() {
                    patterns.push(value.to_owned());
                }
            }
            (Language::Typescript, patterns, excludes)
        } else {
            continue;
        };
        result.insert(
            path.to_owned(),
            Workspace {
                path: path.to_owned(),
                directory,
                language,
                member: patterns,
                exclude: excludes,
            },
        );
    }
    result
}

fn assign_workspaces(
    packages: &BTreeMap<String, Package>,
    workspaces: &BTreeMap<String, Workspace>,
) -> HashMap<String, String> {
    let mut result = HashMap::new();
    for (identity, package) in packages {
        let workspace = workspaces
            .values()
            .filter(|workspace| workspace.language == package.language)
            .filter_map(|workspace| {
                let relative = if workspace.directory.is_empty() {
                    package.directory.as_str()
                } else if package.directory == workspace.directory {
                    ""
                } else {
                    package
                        .directory
                        .strip_prefix(&format!("{}/", workspace.directory))?
                };
                let included = relative.is_empty()
                    || workspace
                        .member
                        .iter()
                        .any(|pattern| workspace_pattern(pattern, relative));
                let excluded = workspace
                    .exclude
                    .iter()
                    .any(|pattern| workspace_pattern(pattern, relative));
                (included && !excluded).then_some(workspace)
            })
            .max_by_key(|workspace| workspace.directory.len());
        if let Some(workspace) = workspace {
            result.insert(identity.clone(), workspace.path.clone());
        }
    }
    result
}

fn workspace_pattern(pattern: &str, relative: &str) -> bool {
    let pattern = pattern.trim_start_matches("./");
    let pattern = pattern.split('/').collect::<Vec<_>>();
    let path = relative.split('/').collect::<Vec<_>>();
    let mut reachable = vec![false; path.len() + 1];
    reachable[0] = true;
    for segment in pattern {
        let mut next = vec![false; path.len() + 1];
        if segment == "**" {
            let mut prefix = false;
            for index in 0..=path.len() {
                prefix |= reachable[index];
                next[index] = prefix;
            }
        } else {
            for index in 0..path.len() {
                next[index + 1] = reachable[index] && workspace_segment(segment, path[index]);
            }
        }
        reachable = next;
    }
    reachable[path.len()]
}

fn workspace_segment(pattern: &str, name: &str) -> bool {
    let pattern = pattern.as_bytes();
    let name = name.as_bytes();
    let mut previous = vec![false; name.len() + 1];
    previous[0] = true;
    for character in pattern {
        let mut current = vec![false; name.len() + 1];
        if *character == b'*' {
            current[0] = previous[0];
        }
        for index in 0..name.len() {
            current[index + 1] = if *character == b'*' {
                current[index] || previous[index + 1]
            } else {
                previous[index] && (*character == b'?' || *character == name[index])
            };
        }
        previous = current;
    }
    previous[name.len()]
}

fn add_root(
    root: &mut Vec<(String, u8)>,
    directory: &str,
    path: &str,
    priority: u8,
    source: &SourceText<'_>,
) {
    if let Some(path) = normalized(&join(directory, path))
        && source.contains_key(path.as_str())
    {
        root.push((path, priority));
    }
}

fn collect_package_roots(
    value: &PackageEntry,
    directory: &str,
    source: &SourceText<'_>,
    root: &mut Vec<(String, u8)>,
    priority: u8,
) {
    match value {
        PackageEntry::Path(path) if !path.contains('*') => {
            add_root(root, directory, path, priority, source)
        }
        PackageEntry::Conditions(entry) => {
            for value in entry.values() {
                collect_package_roots(value, directory, source, root, priority);
            }
        }
        PackageEntry::Fallbacks(entry) => {
            for value in entry {
                collect_package_roots(value, directory, source, root, priority);
            }
        }
        _ => {}
    }
}

fn packages_by_file(
    source: &SourceText<'_>,
    packages: &BTreeMap<String, Package>,
) -> HashMap<String, String> {
    let mut result = HashMap::new();
    for &path in source.keys() {
        let language = match extension(path) {
            "rs" => Some(Language::Rust),
            "ts" | "tsx" | "mts" | "cts" => Some(Language::Typescript),
            "json" | "jsonc"
                if path.ends_with("tsconfig.json") || path.ends_with("jsconfig.json") =>
            {
                Some(Language::Typescript)
            }
            _ => None,
        };
        let Some(language) = language else {
            continue;
        };
        let candidates = packages.iter().filter(|(_, package)| {
            package.language == language
                && (package.directory.is_empty()
                    || path
                        .strip_prefix(package.directory.as_str())
                        .is_some_and(|suffix| suffix.starts_with('/')))
        });
        let Some(longest) = candidates.clone().map(|(_, package)| package.directory.len()).max()
        else {
            continue;
        };
        let mut nearest = candidates.filter(|(_, package)| package.directory.len() == longest);
        if let Some((package, _)) = nearest.next()
            && nearest.next().is_none()
        {
            result.insert(path.to_owned(), package.clone());
        }
    }
    for (identity, package) in packages {
        result.insert(package.manifest.clone(), identity.clone());
    }
    result
}

fn rust_edges(
    path: &str,
    index: &DeclarationIndex,
    source: &SourceText<'_>,
    packages: &BTreeMap<String, Package>,
    package_by_file: &HashMap<String, String>,
    result: &mut Vec<Edge>,
) {
    let directory = parent(path);
    let stem = path
        .rsplit('/')
        .next()
        .unwrap_or(path)
        .trim_end_matches(".rs");
    let module_base = if matches!(stem, "lib" | "main" | "mod") {
        directory.clone()
    } else {
        join(&directory, stem)
    };
    for (position, module) in index.module.iter().enumerate() {
        if module.inline {
            continue;
        }
        let module_directory = module
            .scope
            .iter()
            .fold(module_base.clone(), |directory, name| {
                join(&directory, name)
            });
        let bases = if let Some(explicit) = &module.path {
            vec![join(&directory, explicit)]
        } else {
            vec![
                join(&module_directory, &format!("{}.rs", module.name)),
                join(&module_directory, &format!("{}/mod.rs", module.name)),
            ]
        };
        for candidate in bases {
            if let Some(destination) = normalized(&candidate)
                && source.contains_key(destination.as_str())
            {
                result.push(Edge {
                    destination,
                    kind: 0,
                    position: position as u32,
                });
                break;
            }
        }
    }
    let Some(package_id) = package_by_file.get(path) else {
        return;
    };
    let package = &packages[package_id];
    let library = package
        .root
        .iter()
        .find(|(root, priority)| *priority == 1 && root.ends_with(".rs"))
        .map(|(root, _)| root.as_str());
    for import in &index.import {
        let Some(first) = import.path.first() else {
            continue;
        };
        let first = first.as_str();
        let remainder = if matches!(first, "crate" | "self" | "super")
            || first == package.name.replace('-', "_")
        {
            import.path.get(1..).unwrap_or_default()
        } else {
            continue;
        };
        let root = if first == "self" {
            path.to_owned()
        } else if first == "super" {
            directory.clone()
        } else {
            library.unwrap_or(path).to_owned()
        };
        if first == package.name.replace('-', "_")
            && let Some(library) = library
        {
            result.push(Edge {
                destination: library.to_owned(),
                kind: 0,
                position: import.position.line,
            });
        }
        if let Some(destination) = resolve_rust_module(&root, remainder, source) {
            result.push(Edge {
                destination,
                kind: 1,
                position: import.position.line,
            });
        }
    }
}

fn resolve_rust_module(root: &str, parts: &[String], source: &SourceText<'_>) -> Option<String> {
    if parts.is_empty() {
        return source.contains_key(root).then(|| root.to_owned());
    }
    let directory = parent(root);
    let mut segment = parts.to_vec();
    while !segment.is_empty() {
        for suffix in [
            format!("{}.rs", segment.join("/")),
            format!("{}/mod.rs", segment.join("/")),
        ] {
            let candidate = normalized(&join(&directory, &suffix))?;
            if source.contains_key(candidate.as_str()) {
                return Some(candidate);
            }
        }
        segment.pop();
    }
    None
}

fn typescript_edges(
    path: &str,
    index: &DeclarationIndex,
    source: &SourceText<'_>,
    packages: &BTreeMap<String, Package>,
    package_by_file: &HashMap<String, String>,
    result: &mut Vec<Edge>,
) {
    for import in &index.import {
        let Some(origin) = &import.source else {
            continue;
        };
        let destination = if origin.starts_with('.') {
            resolve_typescript(&join(&parent(path), origin), source)
        } else {
            resolve_typescript_alias(origin, path, source)
                .or_else(|| resolve_package_import(origin, path, source, packages, package_by_file))
        };
        if let Some(destination) = destination {
            result.push(Edge {
                destination,
                kind: 1,
                position: import.position.line,
            });
        }
    }
    for reference in &index.path_reference {
        if let Some(destination) = resolve_typescript(&join(&parent(path), reference), source) {
            result.push(Edge {
                destination,
                kind: 1,
                position: 0,
            });
        }
    }
}

fn resolve_typescript(base: &str, source: &SourceText<'_>) -> Option<String> {
    let base = normalized(base)?;
    for (suffix, replacement) in [
        (".js", ".ts"),
        (".jsx", ".tsx"),
        (".mjs", ".mts"),
        (".cjs", ".cts"),
    ] {
        if let Some(stem) = base.strip_suffix(suffix) {
            let candidate = format!("{stem}{replacement}");
            if source.contains_key(candidate.as_str()) {
                return Some(candidate);
            }
        }
    }
    for suffix in [
        "",
        ".ts",
        ".tsx",
        ".mts",
        ".cts",
        "/index.ts",
        "/index.tsx",
        "/index.mts",
        "/index.cts",
    ] {
        let candidate = format!("{base}{suffix}");
        if source.contains_key(candidate.as_str()) {
            return Some(candidate);
        }
    }
    None
}

fn resolve_package_import(
    origin: &str,
    path: &str,
    source: &SourceText<'_>,
    packages: &BTreeMap<String, Package>,
    package_by_file: &HashMap<String, String>,
) -> Option<String> {
    let current = package_by_file.get(path);
    for (identity, package) in packages {
        if package.language != Language::Typescript || current == Some(identity) {
            continue;
        }
        if origin == package.name || origin.starts_with(&format!("{}/", package.name)) {
            let subpath = origin
                .strip_prefix(&package.name)
                .unwrap_or("")
                .trim_start_matches('/');
            if !subpath.is_empty()
                && let Some(candidate) =
                    resolve_typescript(&join(&package.directory, subpath), source)
            {
                return Some(candidate);
            }
            return package
                .root
                .iter()
                .min_by_key(|(path, priority)| (priority, path))
                .map(|(path, _)| path.clone());
        }
    }
    None
}

#[derive(serde::Deserialize)]
struct TypescriptConfig {
    #[serde(rename = "compilerOptions")]
    options: CompilerOptions,
}

#[derive(serde::Deserialize)]
struct CompilerOptions {
    #[serde(rename = "baseUrl")]
    base: Option<String>,
    paths: BTreeMap<String, Vec<String>>,
}

fn resolve_typescript_alias(origin: &str, path: &str, source: &SourceText<'_>) -> Option<String> {
    let mut config = parent(path);
    loop {
        let config_path = join(&config, "tsconfig.json");
        if let Some(text) = source.get(config_path.as_str())
            && let Ok(manifest) = ConfigurationFormat::decode_json::<TypescriptConfig>(text)
        {
            let base = manifest.options.base.as_deref().unwrap_or(".");
            for (pattern, targets) in manifest.options.paths {
                let capture = if let Some((prefix, suffix)) = pattern.split_once('*') {
                    origin
                        .strip_prefix(prefix)
                        .and_then(|tail| tail.strip_suffix(suffix))
                } else {
                    (pattern == origin).then_some("")
                };
                if let Some(capture) = capture {
                    for target in targets {
                        let target = target.replace('*', capture);
                        if let Some(destination) =
                            resolve_typescript(&join(&join(&config, base), &target), source)
                        {
                            return Some(destination);
                        }
                    }
                }
            }
        }
        if config.is_empty() {
            break;
        }
        config = parent(&config);
    }
    None
}

fn lua_edges(
    path: &str,
    index: &DeclarationIndex,
    source: &SourceText<'_>,
    result: &mut Vec<Edge>,
) {
    for import in &index.import {
        let Some(module) = &import.source else {
            continue;
        };
        let module_path = module.replace('.', "/");
        let mut directory = parent(path);
        loop {
            for base in [directory.clone(), join(&directory, "lua")] {
                for suffix in [
                    format!("{module_path}.lua"),
                    format!("{module_path}/init.lua"),
                ] {
                    if let Some(destination) = normalized(&join(&base, &suffix))
                        && source.contains_key(destination.as_str())
                    {
                        result.push(Edge {
                            destination,
                            kind: 1,
                            position: import.position.line,
                        });
                        break;
                    }
                }
            }
            if directory.is_empty() {
                break;
            }
            directory = parent(&directory);
        }
    }
}

fn package_configuration(directory: &str, source: &SourceText<'_>) -> Vec<String> {
    source
        .keys()
        .copied()
        .filter(|path| parent(path) == directory && is_configuration(path))
        .map(str::to_owned)
        .collect()
}

fn is_configuration(path: &str) -> bool {
    if path == ".forge/config.toml" || path == ".forge/checks.toml" {
        return true;
    }
    let name = path.rsplit('/').next().unwrap_or(path);
    matches!(
        name,
        "Cargo.toml"
            | "package.json"
            | "pnpm-workspace.yaml"
            | "tsconfig.json"
            | "jsconfig.json"
            | ".gitignore"
    ) || name.starts_with("tsconfig.") && name.ends_with(".json")
}

#[derive(Default, serde::Deserialize)]
#[serde(default, rename_all = "kebab-case")]
struct CargoDependencies {
    dependencies: BTreeMap<String, CargoDependency>,
    dev_dependencies: BTreeMap<String, CargoDependency>,
    build_dependencies: BTreeMap<String, CargoDependency>,
}

#[derive(serde::Deserialize)]
#[serde(untagged)]
enum CargoDependency {
    Local { path: String },
    Other(serde::de::IgnoredAny),
}

#[derive(Default, serde::Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct NodeDependencies {
    dependencies: BTreeMap<String, serde::de::IgnoredAny>,
    dev_dependencies: BTreeMap<String, serde::de::IgnoredAny>,
    peer_dependencies: BTreeMap<String, serde::de::IgnoredAny>,
}

fn package_edges(
    packages: &BTreeMap<String, Package>,
    package_by_file: &HashMap<String, String>,
    edge: &HashMap<String, Vec<Edge>>,
    source: &SourceText<'_>,
) -> HashMap<String, Vec<String>> {
    let mut result = HashMap::<String, Vec<String>>::new();
    for (path, outgoing) in edge {
        let Some(origin) = package_by_file.get(path) else {
            continue;
        };
        for item in outgoing {
            if let Some(destination) = package_by_file.get(&item.destination)
                && origin != destination
            {
                result
                    .entry(origin.clone())
                    .or_default()
                    .push(destination.clone());
            }
        }
    }
    for (identity, package) in packages {
        let Some(text) = source.get(identity.as_str()) else {
            continue;
        };
        let mut link = |name: &str, local: Option<String>| {
            let target = local
                .filter(|target| packages.contains_key(target) && target != identity)
                .or_else(|| {
                    packages
                        .iter()
                        .find(|(_, package)| package.name == name)
                        .map(|(identity, _)| identity.clone())
                });
            if let Some(target) = target
                && target != *identity
            {
                result.entry(identity.clone()).or_default().push(target);
            }
        };
        match package.language {
            Language::Rust => {
                if let Ok(manifest) = toml::from_str::<CargoDependencies>(text) {
                    for (name, dependency) in manifest
                        .dependencies
                        .into_iter()
                        .chain(manifest.dev_dependencies)
                        .chain(manifest.build_dependencies)
                    {
                        let CargoDependency::Local { path } = dependency else {
                            continue;
                        };
                        let target =
                            normalized(&join(&package.directory, &format!("{path}/Cargo.toml")));
                        link(&name, target);
                    }
                }
            }
            Language::Typescript => {
                if let Ok(manifest) = serde_json::from_str::<NodeDependencies>(text) {
                    for name in manifest
                        .dependencies
                        .keys()
                        .chain(manifest.dev_dependencies.keys())
                        .chain(manifest.peer_dependencies.keys())
                    {
                        link(name, None);
                    }
                }
            }
        }
    }
    for edges in result.values_mut() {
        edges.sort();
        edges.dedup();
    }
    result
}

fn traverse_scope(
    files: &[String],
    roots: &[String],
    edge: &HashMap<String, Vec<Edge>>,
    visited: &mut HashSet<String>,
    result: &mut Vec<String>,
) {
    let allowed = files.iter().cloned().collect::<HashSet<_>>();
    let graph = files
        .iter()
        .map(|path| {
            (
                path.clone(),
                edge.get(path)
                    .into_iter()
                    .flatten()
                    .filter(|item| allowed.contains(&item.destination))
                    .map(|item| item.destination.clone())
                    .collect::<Vec<_>>(),
            )
        })
        .collect::<HashMap<_, _>>();
    let groups = strongly_connected(files, &graph);
    let mut membership = HashMap::new();
    for (index, group) in groups.iter().enumerate() {
        for path in group {
            membership.insert(path.clone(), index);
        }
    }
    let mut outgoing = vec![Vec::<usize>::new(); groups.len()];
    let mut incoming = vec![0usize; groups.len()];
    let mut relation_order = HashMap::<(usize, usize), (u8, u32, String)>::new();
    for (path, neighbors) in edge {
        if !allowed.contains(path) {
            continue;
        }
        let origin = membership[path];
        for neighbor in neighbors {
            let Some(&target) = membership.get(&neighbor.destination) else {
                continue;
            };
            if origin != target && !relation_order.contains_key(&(origin, target)) {
                outgoing[origin].push(target);
                incoming[target] += 1;
            }
            if origin != target {
                let candidate = (
                    neighbor.kind,
                    neighbor.position,
                    neighbor.destination.clone(),
                );
                relation_order
                    .entry((origin, target))
                    .and_modify(|current| {
                        if candidate < *current {
                            *current = candidate.clone();
                        }
                    })
                    .or_insert(candidate);
            }
        }
    }
    for (origin, neighbors) in outgoing.iter_mut().enumerate() {
        neighbors.sort_by_key(|target| relation_order.get(&(origin, *target)).cloned());
    }
    let mut start = roots
        .iter()
        .filter_map(|root| membership.get(root).copied())
        .collect::<Vec<_>>();
    let mut inferred = (0..groups.len())
        .filter(|index| incoming[*index] == 0)
        .collect::<Vec<_>>();
    inferred.sort_by_key(|index| groups[*index].first().cloned().unwrap_or_default());
    start.extend(inferred);
    let mut remainder = (0..groups.len()).collect::<Vec<_>>();
    remainder.sort_by_key(|index| groups[*index].first().cloned().unwrap_or_default());
    start.extend(remainder);
    let mut seen_group = HashSet::new();
    for root in start {
        let mut stack = vec![root];
        while let Some(group_id) = stack.pop() {
            if !seen_group.insert(group_id) {
                continue;
            }
            for path in &groups[group_id] {
                if visited.insert(path.clone()) {
                    result.push(path.clone());
                }
            }
            for target in outgoing[group_id].iter().rev() {
                stack.push(*target);
            }
        }
    }
}

fn topological_groups(
    nodes: &[String],
    edge: &HashMap<String, Vec<String>>,
    workspace: &HashMap<String, String>,
) -> Vec<Vec<String>> {
    let groups = strongly_connected(nodes, edge);
    let priority = groups
        .iter()
        .map(|group| {
            group
                .iter()
                .map(|identity| workspace.get(identity).unwrap_or(identity))
                .min()
                .cloned()
                .unwrap_or_default()
        })
        .collect::<Vec<_>>();
    let mut membership = HashMap::new();
    for (index, group) in groups.iter().enumerate() {
        for path in group {
            membership.insert(path.clone(), index);
        }
    }
    let mut incoming = vec![0usize; groups.len()];
    let mut outgoing = vec![BTreeSet::<usize>::new(); groups.len()];
    for (source, neighbors) in edge {
        let Some(origin) = membership.get(source) else {
            continue;
        };
        for destination in neighbors {
            let Some(target) = membership.get(destination) else {
                continue;
            };
            if origin != target && outgoing[*origin].insert(*target) {
                incoming[*target] += 1;
            }
        }
    }
    let mut ready = BTreeSet::new();
    for (index, count) in incoming.iter().enumerate() {
        if *count == 0 {
            ready.insert((priority[index].clone(), groups[index][0].clone(), index));
        }
    }
    let mut result = Vec::new();
    while let Some((_, _, index)) = ready.pop_first() {
        result.push(groups[index].clone());
        for target in &outgoing[index] {
            incoming[*target] -= 1;
            if incoming[*target] == 0 {
                ready.insert((
                    priority[*target].clone(),
                    groups[*target][0].clone(),
                    *target,
                ));
            }
        }
    }
    result
}

fn strongly_connected(nodes: &[String], edge: &HashMap<String, Vec<String>>) -> Vec<Vec<String>> {
    let allowed = nodes.iter().cloned().collect::<HashSet<_>>();
    let mut seen = HashSet::new();
    let mut finish = Vec::new();
    for node in nodes {
        if !seen.insert(node.clone()) {
            continue;
        }
        let mut stack = vec![(node.clone(), 0usize)];
        while let Some((current, next)) = stack.last_mut() {
            let neighbors = edge.get(current).map(Vec::as_slice).unwrap_or_default();
            if *next == neighbors.len() {
                finish.push(current.clone());
                stack.pop();
                continue;
            }
            let destination = &neighbors[*next];
            *next += 1;
            if allowed.contains(destination) && seen.insert(destination.clone()) {
                stack.push((destination.clone(), 0));
            }
        }
    }
    let mut reverse = HashMap::<String, Vec<String>>::new();
    for (origin, destinations) in edge {
        for destination in destinations {
            if allowed.contains(destination) {
                reverse
                    .entry(destination.clone())
                    .or_default()
                    .push(origin.clone());
            }
        }
    }
    let mut group_seen = HashSet::new();
    let mut groups = Vec::new();
    for node in finish.into_iter().rev() {
        if !group_seen.insert(node.clone()) {
            continue;
        }
        let mut group = Vec::new();
        let mut stack = vec![node];
        while let Some(current) = stack.pop() {
            group.push(current.clone());
            for origin in reverse.get(&current).into_iter().flatten() {
                if group_seen.insert(origin.clone()) {
                    stack.push(origin.clone());
                }
            }
        }
        group.sort();
        groups.push(group);
    }
    groups
}

fn extension(path: &str) -> &str {
    path.rsplit_once('.')
        .map(|(_, extension)| extension)
        .unwrap_or("")
}
fn parent(path: &str) -> String {
    path.rsplit_once('/')
        .map(|(parent, _)| parent.to_owned())
        .unwrap_or_default()
}
fn join(directory: &str, path: &str) -> String {
    if directory.is_empty() {
        path.to_owned()
    } else {
        format!("{directory}/{path}")
    }
}
fn normalized(path: &str) -> Option<String> {
    let mut parts = Vec::new();
    for part in path.replace('\\', "/").split('/') {
        match part {
            "" | "." => {}
            ".." => {
                parts.pop()?;
            }
            _ => parts.push(part.to_owned()),
        }
    }
    Some(parts.join("/"))
}
