//! Resolves declaration references once for validation and source navigation.

pub mod calls;
pub mod comment_lint;
pub mod conformance;
pub mod documentation;
pub mod exposure;
mod sources;
pub mod trace;
mod typescript;

use crate::DeclarationDesign;
use anyhow::Result;
use forge_syntax::syntax::{
    DeclarationIndex, DeclarationIndexTiming, DeclarationPosition, DeclarationReference,
    DeclarationSymbol, LanguageSpec, SymbolVisibility, SyntaxLanguage,
};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::Instant;

/// A resolved declaration in the proposal or an exact source file.
#[derive(Clone, Debug, Deserialize, Serialize, JsonSchema, Eq, PartialEq)]
pub struct DeclarationDestination {
    pub path: String,
    pub line: u32,
    pub column: u32,
    pub proposed: bool,
    pub name: String,
    /// Select the external module's file rather than a declaration token within it.
    #[serde(default)]
    pub module_file: bool,
}

/// Evidence distinguishing invalid references from unavailable analysis.
#[derive(Clone, Debug, Deserialize, Serialize, JsonSchema, Eq, PartialEq)]
#[serde(tag = "status", rename_all = "snake_case")]
pub enum DeclarationResolution {
    Resolved { destination: DeclarationDestination },
    Intrinsic,
    Invalid { reason: String },
    Ambiguous { reason: String },
    Unverified { reason: String },
}

/// One location-bearing diagnostic returned to the model and reviewer.
#[derive(Clone, Debug, Deserialize, Serialize, JsonSchema, Eq, PartialEq)]
pub struct DeclarationDiagnostic {
    pub path: String,
    pub line: u32,
    pub column: u32,
    pub reference: String,
    pub error: bool,
    pub reason: String,
    /// Rule family that rejected the reference, selecting its tool code and correction hint.
    #[serde(default)]
    pub kind: DeclarationDiagnosticKind,
}

/// Rule families reported together at submission, each with its own correction.
#[derive(
    Clone, Copy, Debug, Default, Deserialize, Serialize, JsonSchema, Eq, PartialEq, Ord, PartialOrd,
)]
#[serde(rename_all = "snake_case")]
pub enum DeclarationDiagnosticKind {
    /// A declaration, import, or reference list entry that does not resolve as written.
    #[default]
    Reference,
    /// Algorithm text the pseudocode grammar or block structure rejects.
    AlgorithmSyntax,
    /// A callable whose behavior section kind does not match whether it is new.
    BehaviorBlock,
    /// A proposed file line whose function sections do not parse, stored as written by plan_edit.
    DeclarationStructure,
    /// A plan documentation comment that breaks a planning comment rule.
    DeclarationComment,
    /// A declaration the plan introduces without a documentation comment.
    MissingDocumentation,
    /// A plan artifact line that does not follow its artifact's grammar.
    ArtifactSyntax,
    /// Plan artifact content that is missing, empty, or duplicated.
    ArtifactContent,
    /// A `plan:checks.md` selection naming an unknown or disabled check, or omitting a prerequisite.
    PlanCheck,
    /// A Verify report line in `plan:verification.md` that cannot be submitted.
    VerificationReport,
}

impl DeclarationDiagnosticKind {
    /// Stable violation code returned to planning tools.
    pub fn code(self) -> &'static str {
        match self {
            Self::Reference => "invalid_declaration_reference",
            Self::AlgorithmSyntax => "invalid_algorithm_syntax",
            Self::BehaviorBlock => "invalid_behavior_block",
            Self::DeclarationStructure => "invalid_declaration_structure",
            Self::DeclarationComment => "invalid_declaration_comment",
            Self::MissingDocumentation => "missing_declaration_documentation",
            Self::ArtifactSyntax => "invalid_plan_artifact",
            Self::ArtifactContent => "invalid_plan_content",
            Self::PlanCheck => "invalid_plan_check",
            Self::VerificationReport => "invalid_verification_report",
        }
    }

    /// Correction the planning model applies before submitting the same version again.
    pub fn hint(self) -> &'static str {
        match self {
            Self::Reference => {
                "Patch the declaration or its import, then submit the current version again."
            }
            Self::AlgorithmSyntax => {
                "Use assignments, calls, and control flow with explanations in # comments. In Change blocks, prefix removals with `- `, additions with `+ `, and context with two spaces. Separate hunks with `...`."
            }
            Self::BehaviorBlock => {
                "Use a nonempty Algorithm for new behavior or a nonempty elided Algorithm diff under Change for modified behavior. Leave unchanged callables without a behavior block."
            }
            Self::DeclarationStructure => {
                "Patch the reported line: place the behavior block directly below its signature and give each callable at most one Algorithm or Change."
            }
            Self::DeclarationComment => {
                "Rewrite the reported comment, then submit the current version again."
            }
            Self::MissingDocumentation => {
                "Add a documentation comment directly above each reported declaration, including enum variants and fields."
            }
            Self::ArtifactSyntax => {
                "Rewrite the reported line in its artifact's grammar, which the plan_edit description lists."
            }
            Self::ArtifactContent => "Fill in, complete, or deduplicate the reported entry.",
            Self::PlanCheck => {
                "Mark only check IDs that plan:checks.md lists as configured, and also mark every prerequisite of a marked check."
            }
            Self::VerificationReport => {
                "Correct the reported line in plan:verification.md with plan_edit, then call plan_complete again."
            }
        }
    }
}

/// Generated submission evidence, never authored by the planning model.
#[derive(Clone, Debug, Default, Deserialize, Serialize, JsonSchema, Eq, PartialEq)]
pub struct DeclarationValidation {
    pub fingerprint: String,
    pub checked: usize,
    pub diagnostic: Vec<DeclarationDiagnostic>,
}

/// Keeps invalid reference locations intact across provider tool transports.
#[derive(Debug)]
pub struct DeclarationValidationError {
    pub diagnostic: Vec<DeclarationDiagnostic>,
}

impl std::fmt::Display for DeclarationValidationError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        writeln!(formatter, "Declaration validation failed:")?;
        for diagnostic in &self.diagnostic {
            writeln!(
                formatter,
                "{}:{}:{}: {}: {}",
                diagnostic.path,
                diagnostic.line,
                diagnostic.column + 1,
                diagnostic.reference,
                diagnostic.reason
            )?;
        }
        Ok(())
    }
}

impl std::error::Error for DeclarationValidationError {}

impl DeclarationValidationError {
    /// Fail with every error diagnostic in file order, or succeed when there are none.
    pub fn ensure_empty(diagnostic: Vec<DeclarationDiagnostic>) -> Result<()> {
        let diagnostic = diagnostic
            .into_iter()
            .filter(|diagnostic| diagnostic.error)
            .collect::<Vec<_>>();
        Self::ensure_no_errors(diagnostic)
    }

    fn ensure_no_errors(mut diagnostic: Vec<DeclarationDiagnostic>) -> Result<()> {
        if diagnostic.is_empty() {
            return Ok(());
        }
        diagnostic.sort_by(|left, right| {
            (&left.path, left.line, left.column).cmp(&(&right.path, right.line, right.column))
        });
        Err(Self { diagnostic }.into())
    }
}

impl DeclarationValidation {
    pub fn ensure_valid(&self) -> Result<()> {
        let errors = self
            .diagnostic
            .iter()
            .filter(|diagnostic| diagnostic.error)
            .cloned()
            .collect();
        DeclarationValidationError::ensure_no_errors(errors)
    }
    pub fn warnings(&self) -> Vec<crate::PlanViolation> {
        self.diagnostic
            .iter()
            .filter(|diagnostic| !diagnostic.error)
            .map(|diagnostic| crate::PlanViolation {
                path: format!(
                    "{}:{}:{}",
                    diagnostic.path,
                    diagnostic.line,
                    diagnostic.column + 1
                ),
                message: diagnostic.reason.clone(),
            })
            .collect()
    }
}

#[derive(Clone, Copy, Eq, PartialEq)]
enum ResolverStrategy {
    Cargo,
    SourceModule,
}

impl ResolverStrategy {
    fn for_path(path: &str) -> Self {
        match SyntaxLanguage::for_path(path) {
            Some(SyntaxLanguage::Rust) => Self::Cargo,
            _ => Self::SourceModule,
        }
    }
}

fn path_separator(path: &str) -> &'static str {
    SyntaxLanguage::for_path(path)
        .and_then(LanguageSpec::of)
        .map_or(".", |spec| spec.path_separator.as_str())
}

#[derive(Clone)]
struct IndexedFile {
    path: PathBuf,
    strategy: ResolverStrategy,
    index: Arc<DeclarationIndex>,
    positions: Arc<crate::analysis::Positions>,
    original: Option<Arc<DeclarationIndex>>,
    package: String,
    module: Vec<String>,
    proposed: bool,
}

#[derive(Clone, Default)]
struct RustPackage {
    source_manifest: Option<PathBuf>,
    dependency: HashMap<String, String>,
    incomplete: bool,
    no_implicit_prelude: bool,
}

#[derive(Clone, Copy)]
struct RustAccess<'scope> {
    package: &'scope str,
    scope: &'scope [String],
    navigation: bool,
    macro_namespace: bool,
}

/// Track exact member visits and wildcard searches on the current recursion branch.
#[derive(Default)]
struct RustLookup {
    members: HashSet<String>,
    wildcards: HashMap<(String, Vec<String>, String, bool), usize>,
}

fn accessible(
    visibility: SymbolVisibility,
    package: &str,
    scope: &[String],
    origin: RustAccess<'_>,
) -> bool {
    match visibility {
        SymbolVisibility::Public => true,
        SymbolVisibility::Crate => origin.package == package,
        SymbolVisibility::Private => origin.package == package && origin.scope.starts_with(scope),
        SymbolVisibility::Parent => {
            origin.package == package
                && origin
                    .scope
                    .starts_with(&scope[..scope.len().saturating_sub(1)])
        }
    }
}

/// Owns a snapshot's module graph and the same resolution evidence used by jumps.
#[derive(Clone)]
pub struct DeclarationResolver {
    workspace: PathBuf,
    snapshot: Arc<BTreeMap<String, String>>,
    workspace_files: HashSet<String>,
    changed: HashSet<String>,
    baseline: bool,
    file: BTreeMap<PathBuf, IndexedFile>,
    package: HashMap<String, RustPackage>,
    module: HashMap<(String, Vec<String>), PathBuf>,
    pending_module: HashMap<(String, Vec<String>), (PathBuf, bool)>,
    warning: Vec<String>,
    bytes: usize,
    /// Correlates navigation work with the currently admitted review input.
    pub trace: Option<trace::DeclarationTrace>,
    work: ResolutionWork,
    returns: HashMap<PathBuf, Arc<forge_syntax::syntax::Callables>>,
}

/// Queries mutate traversal state. Only retain the pristine graph before any query.
#[derive(Default)]
pub(crate) struct ResolutionCache {
    baseline: std::sync::Mutex<Option<Arc<DeclarationResolver>>>,
    proposed: std::sync::Mutex<Option<Arc<DeclarationResolver>>>,
}

impl ResolutionCache {
    pub fn entry_count(&self) -> usize {
        [&self.baseline, &self.proposed]
            .into_iter()
            .filter(|slot| slot.lock().expect("resolution cache poisoned").is_some())
            .count()
    }
}

#[derive(Clone, Default, Serialize)]
struct ResolutionWork {
    member_calls: usize,
    max_depth: usize,
    cycle_or_depth_stops: usize,
    glob_branches: usize,
    file_scans: usize,
    parse_cache_hits: usize,
    parse_cache_misses: usize,
    file_load_ms: f64,
    file_read_ms: f64,
    file_parse_ms: f64,
    file_extract_ms: f64,
    module_probe_ms: f64,
    module_probes: usize,
}

#[derive(serde::Serialize)]
struct ResolutionStatistics<'a> {
    #[serde(flatten)]
    work: &'a ResolutionWork,
    files: usize,
    packages: usize,
    pending_modules: usize,
    bytes: usize,
}

impl DeclarationResolver {
    /// Reuse a snapshot's parsed declaration evidence without another source read.
    pub fn index(&self, path: &str) -> Option<Arc<DeclarationIndex>> {
        self.file
            .get(&normalize(&self.workspace.join(path)))
            .map(|file| file.index.clone())
    }

    /// Inspect the role of one resolved target using its existing parsed evidence.
    pub fn role(
        &self,
        resolution: &DeclarationResolution,
    ) -> Option<forge_syntax::syntax::DeclarationRole> {
        let DeclarationResolution::Resolved { destination } = resolution else {
            return None;
        };
        self.file
            .get(Path::new(&destination.path))?
            .index
            .symbol
            .iter()
            .find(|symbol| {
                symbol.position.line == destination.line
                    && symbol.position.column == destination.column
            })
            .map(|symbol| symbol.role)
    }

    /// Resolve declarations exclusively from saved plan files without consulting workspace sources.
    pub fn planned(workspace: &Path, design: &DeclarationDesign, baseline: bool) -> Result<Self> {
        let started = std::time::Instant::now();
        let cache = crate::analysis::active();
        let slot = cache.as_ref().map(|cache| {
            if baseline {
                &cache.resolution.baseline
            } else {
                &cache.resolution.proposed
            }
        });
        let mut resolver = Self::snapshot(workspace, design, baseline)?;
        // Project discovery reads only this closed snapshot. Its complete membership
        // also accounts for negative lookups, manifest changes and re-export cycles.
        if let Some(previous) = slot.and_then(|slot| slot.lock().ok()?.clone())
            && previous.workspace == resolver.workspace
            && previous.snapshot == resolver.snapshot
            && previous.workspace_files == resolver.workspace_files
            && previous.changed == resolver.changed
        {
            if let Some(cache) = &cache {
                cache.log(
                    "resolution",
                    if baseline { "baseline" } else { "proposed" },
                    true,
                    started,
                );
            }
            return Ok((*previous).clone());
        }
        let paths = resolver
            .snapshot
            .keys()
            .filter(|path| {
                matches!(
                    Path::new(path)
                        .extension()
                        .and_then(|extension| extension.to_str()),
                    Some("ts" | "tsx" | "mts" | "cts")
                )
            })
            .cloned()
            .collect::<Vec<_>>();
        for path in paths {
            resolver.load_file(&resolver.workspace.join(path), "", &[])?;
        }
        sources::project(&mut resolver)?;
        resolver.discard_snapshot_originals();
        if let Some(slot) = slot {
            let saved = Arc::new(resolver.clone());
            if let Ok(mut slot) = slot.lock() {
                *slot = Some(saved);
            }
        }
        if let Some(cache) = &cache {
            cache.log(
                "resolution",
                if baseline { "baseline" } else { "proposed" },
                false,
                started,
            );
        }
        Ok(resolver)
    }

    /// Index the selected saved snapshot without discovering source files.
    fn snapshot(workspace: &Path, design: &DeclarationDesign, baseline: bool) -> Result<Self> {
        let workspace = normalize(workspace);
        let snapshot: BTreeMap<String, String> = if baseline {
            design
                .baseline
                .iter()
                .map(|(path, file)| (path.clone(), file.text.clone()))
                .collect()
        } else {
            design.parsed()?.proposed.clone()
        };
        let workspace_files: HashSet<String> = design
            .baseline
            .keys()
            .chain(design.proposed_source.keys())
            .chain(
                design
                    .parsed
                    .iter()
                    .flat_map(|parsed| parsed.proposed.keys()),
            )
            .cloned()
            .collect();
        let changed = design.changed_paths().into_iter().collect();
        let resolver = Self {
            workspace,
            snapshot: Arc::new(snapshot),
            workspace_files,
            changed,
            baseline,
            file: BTreeMap::new(),
            package: HashMap::new(),
            module: HashMap::new(),
            pending_module: HashMap::new(),
            warning: Vec::new(),
            bytes: 0,
            trace: None,
            work: Default::default(),
            returns: HashMap::new(),
        };
        Ok(resolver)
    }

    /// Capture graph size and aggregate traversal work without recording source text.
    pub fn statistics(&self) -> serde_json::Value {
        serde_json::to_value(self.resolution_statistics()).unwrap_or_default()
    }

    fn resolution_statistics(&self) -> ResolutionStatistics<'_> {
        ResolutionStatistics {
            work: &self.work,
            files: self.file.len(),
            packages: self.package.len(),
            pending_modules: self.pending_module.len(),
            bytes: self.bytes,
        }
    }

    fn read(&self, path: &Path) -> Option<String> {
        let path = normalize(path);
        if let Ok(relative) = path.strip_prefix(&self.workspace) {
            let key = relative.to_string_lossy().replace('\\', "/");
            // Uncaptured and removed files remain outside plan validation.
            if matches!(
                path.extension().and_then(|extension| extension.to_str()),
                Some("rs" | "ts" | "tsx" | "mts" | "cts" | "toml" | "json" | "jsonc")
            ) {
                if let Some(text) = self.snapshot.get(&key) {
                    return Some(text.clone());
                }
                if self.workspace_files.contains(&key) {
                    return None;
                }
            }
        }
        None
    }

    fn load_file(&mut self, path: &Path, package: &str, module: &[String]) -> Result<bool> {
        let path = normalize(path);
        if self.file.contains_key(&path) {
            return Ok(true);
        }
        let stage = self
            .trace
            .as_ref()
            .map(|trace| trace.stage("index_file", Some(self.baseline)));
        let started = Instant::now();
        let read_started = Instant::now();
        let Some(text) = self.read(&path) else {
            if let Some(stage) = stage {
                #[derive(serde::Serialize)]
                struct MissingFile<'a> {
                    path: &'a Path,
                    available: bool,
                }
                stage.complete(MissingFile {
                    path: &path,
                    available: false,
                });
            }
            return Ok(false);
        };
        let read_ms = read_started.elapsed().as_secs_f64() * 1000.0;
        self.bytes += text.len();
        let mut timing = DeclarationIndexTiming::default();
        let relative = path.strip_prefix(&self.workspace).unwrap_or(&path);
        let (analysis, cache_hit) = crate::analysis::indexed(
            &relative.to_string_lossy().replace('\\', "/"),
            &text,
            &mut timing,
        )?;
        if self.trace.is_some() {
            if cache_hit {
                self.work.parse_cache_hits += 1;
            } else {
                self.work.parse_cache_misses += 1;
            }
        }
        let proposed = !self.baseline
            && path.strip_prefix(&self.workspace).ok().is_some_and(|path| {
                self.changed
                    .contains(&path.to_string_lossy().replace('\\', "/"))
            });
        let strategy = ResolverStrategy::for_path(&path.to_string_lossy());
        self.file.insert(
            path.clone(),
            IndexedFile {
                strategy,
                path: path.clone(),
                index: analysis.index.clone(),
                positions: analysis.positions.clone(),
                original: None,
                package: package.into(),
                module: module.to_vec(),
                proposed,
            },
        );
        if strategy == ResolverStrategy::Cargo {
            self.module
                .insert((package.into(), module.to_vec()), path.clone());
        }
        if let Some(stage) = stage {
            let load_ms = started.elapsed().as_secs_f64() * 1000.0;
            let parse_ms = timing.parse.as_secs_f64() * 1000.0;
            let extract_ms = timing.extract.as_secs_f64() * 1000.0;
            self.work.file_load_ms += load_ms;
            self.work.file_read_ms += read_ms;
            self.work.file_parse_ms += parse_ms;
            self.work.file_extract_ms += extract_ms;
            #[derive(serde::Serialize)]
            struct FileLoad<'a> {
                path: &'a Path,
                package: &'a str,
                module: &'a [String],
                available: bool,
                bytes: usize,
                cached: bool,
                read_ms: f64,
                parse_ms: f64,
                extract_ms: f64,
                load_ms: f64,
            }
            stage.complete(FileLoad {
                path: &path,
                package,
                module,
                available: true,
                bytes: text.len(),
                cached: cache_hit,
                read_ms,
                parse_ms,
                extract_ms,
                load_ms,
            });
        }
        Ok(true)
    }

    fn load_rust(&mut self, path: &Path, package: &str, module: &[String]) -> Result<()> {
        crate::resolution_deadline::ResolutionDeadline::check()?;
        enum ModuleStep {
            Load(PathBuf, Vec<String>),
            Conditional(Vec<String>),
        }
        let mut pending = vec![ModuleStep::Load(normalize(path), module.to_vec())];
        while let Some(step) = pending.pop() {
            let (path, module) =
                match step {
                    ModuleStep::Load(path, module) => (normalize(&path), module),
                    ModuleStep::Conditional(module) => {
                        for file in self.file.values_mut().filter(|file| {
                            file.package == package && file.module.starts_with(&module)
                        }) {
                            let index = Arc::make_mut(&mut file.index);
                            for symbol in &mut index.symbol {
                                symbol.conditional = true;
                            }
                            for reference in &mut index.reference {
                                reference.conditional = true;
                            }
                            for import in &mut index.import {
                                import.conditional = true;
                            }
                        }
                        continue;
                    }
                };
            if self.file.contains_key(&path) {
                continue;
            }
            if !self.load_file(&path, package, &module)? {
                self.package.entry(package.into()).or_default().incomplete = true;
                continue;
            }
            let index = self.file[&path].index.clone();
            let state = self.package.entry(package.into()).or_default();
            state.incomplete |= index.incomplete;
            if module.is_empty() {
                state.no_implicit_prelude = index.no_implicit_prelude;
            }
            let directory = path.parent().unwrap_or(Path::new("."));
            let base = if module.is_empty() || path.file_name().is_some_and(|name| name == "mod.rs")
            {
                directory.to_path_buf()
            } else {
                directory.join(path.file_stem().unwrap_or_default())
            };
            let mut children = Vec::new();
            for declaration in &index.module {
                let mut nested = module.to_vec();
                nested.extend(declaration.scope.clone());
                nested.push(declaration.name.clone());
                if declaration.inline {
                    self.module.insert((package.into(), nested), path.clone());
                    continue;
                }
                let container = declaration
                    .scope
                    .iter()
                    .fold(base.clone(), |directory, name| directory.join(name));
                let explicit = declaration
                    .path
                    .as_ref()
                    .map(|relative| container.join(relative));
                let direct = container.join(format!("{}.rs", declaration.name));
                let target = explicit.unwrap_or_else(|| {
                    let probe_started = Instant::now();
                    let available = self.read(&direct).is_some();
                    if self.trace.is_some() {
                        self.work.module_probe_ms += probe_started.elapsed().as_secs_f64() * 1000.0;
                        self.work.module_probes += 1;
                    }
                    if available {
                        direct
                    } else {
                        container.join(&declaration.name).join("mod.rs")
                    }
                });
                if !path.starts_with(&self.workspace) {
                    self.pending_module
                        .insert((package.into(), nested), (target, declaration.conditional));
                    continue;
                }
                children.push(ModuleStep::Load(target, nested.clone()));
                if declaration.conditional {
                    children.push(ModuleStep::Conditional(nested));
                }
            }
            pending.extend(children.into_iter().rev());
        }
        Ok(())
    }

    fn register_package(
        &mut self,
        identity: String,
        manifest_path: PathBuf,
        dependency: HashMap<String, String>,
    ) {
        self.package.insert(
            identity,
            RustPackage {
                source_manifest: Some(normalize(&manifest_path)),
                dependency,
                ..Default::default()
            },
        );
    }

    fn register_root(&mut self, package: &str, root: PathBuf) -> Result<()> {
        let root = normalize(&root);
        if root.starts_with(&self.workspace) {
            self.load_rust(&root, package, &[])?;
        } else {
            self.pending_module
                .insert((package.into(), Vec::new()), (root, false));
        }
        Ok(())
    }

    /// Validate imports and signature references only in proposed changed files.
    pub fn validate(&mut self, design: &DeclarationDesign) -> Result<DeclarationValidation> {
        let changed = design.changed_paths().into_iter().collect::<HashSet<_>>();
        let files = self
            .file
            .values()
            .filter(|file| {
                file.path
                    .strip_prefix(&self.workspace)
                    .ok()
                    .is_some_and(|relative| {
                        changed.contains(&relative.to_string_lossy().replace('\\', "/"))
                    })
            })
            .cloned()
            .collect::<Vec<_>>();
        let mut report = DeclarationValidation {
            fingerprint: fingerprint(design)?,
            ..Default::default()
        };
        for warning in &self.warning {
            report.diagnostic.push(DeclarationDiagnostic {
                path: "plan".into(),
                line: 1,
                column: 0,
                reference: String::new(),
                error: false,
                reason: warning.clone(),
                kind: DeclarationDiagnosticKind::Reference,
            });
        }
        for file in files {
            for reference in &file.index.reference {
                crate::resolution_deadline::ResolutionDeadline::check()?;
                if reference.macro_namespace {
                    continue;
                }
                let result = self.resolve_reference(&file, reference, false);
                record(
                    &mut report,
                    &self.workspace,
                    &file.path,
                    reference.position,
                    &reference.path.join("::"),
                    result,
                );
            }
            for import in &file.index.import {
                crate::resolution_deadline::ResolutionDeadline::check()?;
                if import.conditional {
                    continue;
                }
                let mut path = import.path.clone();
                if import.glob || import.namespace {
                    // Namespace imports require a module, not a same-named declaration.
                    path.push("*".into());
                }
                let result = if file.strategy == ResolverStrategy::SourceModule {
                    let result =
                        self.resolve_ts_import(&file, import, &path, false, &mut HashSet::new());
                    if matches!(result, DeclarationResolution::Invalid { .. }) {
                        self.resolve_ts_import(&file, import, &path, true, &mut HashSet::new())
                    } else {
                        result
                    }
                } else {
                    let result = self.resolve_rust_path(
                        &file.package,
                        &joined(&file.module, &import.scope),
                        &path,
                        false,
                        RustAccess {
                            package: &file.package,
                            scope: &file.module,
                            navigation: false,
                            macro_namespace: false,
                        },
                        &mut RustLookup::default(),
                    );
                    if matches!(result, DeclarationResolution::Invalid { .. }) {
                        self.resolve_rust_path(
                            &file.package,
                            &joined(&file.module, &import.scope),
                            &path,
                            true,
                            RustAccess {
                                package: &file.package,
                                scope: &file.module,
                                navigation: false,
                                macro_namespace: false,
                            },
                            &mut RustLookup::default(),
                        )
                    } else {
                        result
                    }
                };
                let result = if import.export && file.strategy == ResolverStrategy::Cargo {
                    self.exported_resolution(result, import.visibility)
                } else {
                    result
                };
                record(
                    &mut report,
                    &self.workspace,
                    &file.path,
                    import.position,
                    &import.source.clone().unwrap_or_else(|| path.join("::")),
                    result,
                );
            }
        }
        let mut seen = HashSet::new();
        report.diagnostic.retain(|diagnostic| {
            seen.insert((
                diagnostic.path.clone(),
                diagnostic.line,
                diagnostic.column,
                diagnostic.reference.clone(),
                diagnostic.reason.clone(),
            ))
        });
        Ok(report)
    }

    /// Resolve the exact signature token selected in saved declaration coordinates.
    pub fn at(&mut self, path: &str, line: u32, column: u32) -> DeclarationResolution {
        let stage = self
            .trace
            .as_ref()
            .map(|trace| trace.stage("resolve", Some(self.baseline)));
        self.work = Default::default();
        let before_files = self.file.len();
        let result = (|| {
            let absolute = normalize(&self.workspace.join(path));
            let Some(file) = self.file.get(&absolute).cloned() else {
                return unverified("this file has no Rust or TypeScript declaration index");
            };
            if let Some(reference) = file
                .positions
                .references(line)
                .map(|offset| &file.index.reference[offset])
                .find(|reference| {
                    reference.position.column <= column
                        && (column as usize) < reference.position.column as usize + reference.length
                })
            {
                return self.resolve_reference(&file, reference, true);
            }
            if let Some(symbol) = file
                .positions
                .symbols(line)
                .map(|offset| &file.index.symbol[offset])
                .find(|symbol| {
                    symbol.position.column <= column
                        && column < symbol.position.column + symbol.name.len() as u32
                })
            {
                if let Some(module) = file.index.module.iter().find(|module| {
                    !module.inline && module.name == symbol.name && module.scope == symbol.scope
                }) {
                    if module.conditional {
                        return unverified("module is conditionally compiled");
                    }
                    let mut scope = joined(&file.module, &module.scope);
                    scope.push(module.name.clone());
                    let destination = self
                        .module
                        .get(&(file.package.clone(), scope))
                        .and_then(|path| self.file.get(path));
                    return match destination {
                        Some(destination) => DeclarationResolution::Resolved {
                            destination: DeclarationDestination {
                                path: destination.path.to_string_lossy().into_owned(),
                                line: 1,
                                column: 0,
                                proposed: destination.proposed,
                                name: module.name.clone(),
                                module_file: true,
                            },
                        },
                        None => unverified("module source is unavailable"),
                    };
                }
                return resolved(&file, symbol);
            }
            if let Some(import) = file
                .index
                .import
                .iter()
                .filter(|import| import.position.line == line && import.position.column <= column)
                .max_by_key(|import| import.position.column)
            {
                return if file.strategy == ResolverStrategy::SourceModule {
                    self.resolve_ts_import(&file, import, &import.path, false, &mut HashSet::new())
                } else {
                    self.resolve_rust_path(
                        &file.package,
                        &joined(&file.module, &import.scope),
                        &import.path,
                        false,
                        RustAccess {
                            package: &file.package,
                            scope: &file.module,
                            navigation: true,
                            macro_namespace: false,
                        },
                        &mut RustLookup::default(),
                    )
                };
            }
            unverified("cursor is not on a declaration type or import")
        })();
        if let Some(stage) = stage {
            #[derive(serde::Serialize)]
            struct ResolutionDetails<'a> {
                #[serde(flatten)]
                statistics: ResolutionStatistics<'a>,
                path: &'a str,
                line: u32,
                column: u32,
                loaded_files: usize,
                resolution: &'a DeclarationResolution,
            }
            stage.complete(ResolutionDetails {
                statistics: self.resolution_statistics(),
                path,
                line,
                column,
                loaded_files: self.file.len() - before_files,
                resolution: &result,
            });
        }
        result
    }
    /// Release redundant original text from indexed declaration snapshots.
    pub fn discard_snapshot_originals(&mut self) {
        for file in self.file.values_mut() {
            if file
                .path
                .strip_prefix(&self.workspace)
                .ok()
                .is_some_and(|path| {
                    self.snapshot
                        .contains_key(&path.to_string_lossy().replace('\\', "/"))
                })
            {
                file.original = None;
            }
        }
    }

    /// Resolve a qualified type prefix in its original declaration scope.
    pub fn type_target(
        &mut self,
        path: &str,
        scope: &[String],
        parts: &[String],
    ) -> DeclarationResolution {
        let absolute = normalize(&self.workspace.join(path));
        let Some(file) = self.file.get(&absolute).cloned() else {
            return unverified("reference has no declaration index");
        };
        let reference = DeclarationReference {
            path: parts.to_vec(),
            scope: scope.to_vec(),
            position: forge_syntax::syntax::DeclarationPosition { line: 1, column: 0 },
            length: 0,
            value_namespace: false,
            macro_namespace: false,
            conditional: false,
        };
        let result = self.resolve_reference(&file, &reference, true);
        if self.role(&result) == Some(forge_syntax::syntax::DeclarationRole::Module)
            && let DeclarationResolution::Resolved { destination } = &result
        {
            let target = Path::new(&destination.path)
                .strip_prefix(&self.workspace)
                .ok()
                .map(|path| path.to_string_lossy().replace('\\', "/"));
            if let Some(target) = target {
                return self.at(&target, destination.line, destination.column);
            }
        }
        result
    }

    /// Resolve a named property through its declaring type without method-name fallback.
    pub fn property(&mut self, path: &str, owner: &str, name: &str) -> DeclarationResolution {
        let separator = path_separator(path);
        let parts = name.split(separator).map(str::to_owned).collect::<Vec<_>>();
        let Some((member, container)) = parts
            .split_last()
            .filter(|(_, container)| !container.is_empty())
        else {
            return unverified("property access has no resolved declaring type");
        };
        let scope = owner
            .split(separator)
            .map(str::to_owned)
            .collect::<Vec<_>>();
        let absolute = normalize(&self.workspace.join(path));
        if let Some(file) = self.file.get(&absolute).cloned() {
            let reference = DeclarationReference {
                path: parts.clone(),
                scope: scope.clone(),
                position: forge_syntax::syntax::DeclarationPosition { line: 1, column: 0 },
                length: name.len(),
                value_namespace: true,
                macro_namespace: false,
                conditional: false,
            };
            let resolution = self.resolve_reference(&file, &reference, true);
            if let DeclarationResolution::Resolved { destination } = &resolution
                && self
                    .file
                    .get(Path::new(&destination.path))
                    .is_some_and(|file| {
                        file.index.symbol.iter().any(|symbol| {
                            (symbol.property
                                || ResolverStrategy::for_path(path) != ResolverStrategy::Cargo
                                    && symbol.value_namespace)
                                && symbol.position.line == destination.line
                                && symbol.position.column == destination.column
                        })
                    })
            {
                return resolution;
            }
        }
        let DeclarationResolution::Resolved { destination } =
            self.type_target(path, &scope, container)
        else {
            return unverified("property receiver type cannot be resolved");
        };
        self.property_member(
            &destination,
            member,
            ResolverStrategy::for_path(path) == ResolverStrategy::Cargo,
            &mut HashMap::new(),
        )
    }

    fn property_member(
        &mut self,
        destination: &DeclarationDestination,
        name: &str,
        rust: bool,
        owner_resolution: &mut HashMap<(String, u32, u32), Option<DeclarationResolution>>,
    ) -> DeclarationResolution {
        let key = (
            destination.path.clone(),
            destination.line,
            destination.column,
        );
        if let Some(resolution) = owner_resolution.get(&key) {
            return resolution
                .clone()
                .unwrap_or_else(|| unverified("cyclic member ownership"));
        }
        owner_resolution.insert(key.clone(), None);
        let result = (|| {
            let Some(file) = self.file.get(Path::new(&destination.path)).cloned() else {
                return unverified("property receiver declaration is unavailable");
            };
            let Some(declaration) = file.index.symbol.iter().find(|symbol| {
                symbol.position.line == destination.line
                    && symbol.position.column == destination.column
            }) else {
                return unverified("property receiver has no unique declaration");
            };
            let mut scope = declaration.scope.clone();
            scope.push(declaration.name.clone());
            let candidates = file
                .index
                .symbol
                .iter()
                .filter(|symbol| {
                    (symbol.property || !rust && symbol.value_namespace)
                        && symbol.scope == scope
                        && symbol.name == name
                })
                .map(|symbol| {
                    if symbol.conditional {
                        unverified("member is conditionally declared")
                    } else {
                        resolved(&file, symbol)
                    }
                })
                .collect::<Vec<_>>();
            if !candidates.is_empty() {
                return combine(candidates, || unverified("member cannot be resolved"), true);
            }
            let owners = file
                .index
                .member_owner
                .iter()
                .filter(|owner| owner.scope == scope)
                .collect::<Vec<_>>();
            if owners.iter().any(|owner| owner.incomplete) {
                return unverified("member owner has unsupported alias or inheritance syntax");
            }
            let mut results = Vec::new();
            for reference in owners.iter().flat_map(|owner| &owner.base) {
                let resolution = self.resolve_reference(&file, reference, true);
                results.push(match resolution {
                    DeclarationResolution::Resolved { destination } => {
                        self.property_member(&destination, name, rust, owner_resolution)
                    }
                    _ => resolution,
                });
            }
            combine(
                results,
                || {
                    if file.index.incomplete {
                        unverified("receiver member declarations are incomplete")
                    } else {
                        invalid("no member on the resolved receiver type matches this name")
                    }
                },
                false,
            )
        })();
        owner_resolution.insert(key, Some(result.clone()));
        result
    }

    /// Resolve a named body value in its value namespace, then its type namespace.
    pub fn value(&mut self, path: &str, owner: &str, name: &str) -> DeclarationResolution {
        let result = self.callable(path, owner, name);
        if matches!(
            result,
            DeclarationResolution::Resolved { .. } | DeclarationResolution::Ambiguous { .. }
        ) {
            return result;
        }
        let separator = path_separator(path);
        self.type_target(
            path,
            &owner
                .split(separator)
                .map(str::to_owned)
                .collect::<Vec<_>>(),
            &name.split(separator).map(str::to_owned).collect::<Vec<_>>(),
        )
    }

    /// Resolve a type or a callable whose declared return is an owned named type.
    pub fn construct(&mut self, path: &str, owner: &str, name: &str) -> DeclarationResolution {
        let target = self.value(path, owner, name);
        match self.role(&target) {
            Some(forge_syntax::syntax::DeclarationRole::Type | forge_syntax::syntax::DeclarationRole::Variant) | None => target,
            Some(forge_syntax::syntax::DeclarationRole::Callable) if self.factory(&target) => target,
            Some(_) => DeclarationResolution::Invalid {
                reason: "A construction names a type, variant, or factory returning an owned named type.".into(),
            },
        }
    }

    /// Classify factories by their captured return type, excluding borrowed and scalar results.
    pub fn factory(&mut self, target: &DeclarationResolution) -> bool {
        let DeclarationResolution::Resolved { destination } = target else {
            return false;
        };
        let path = PathBuf::from(&destination.path);
        if !self.returns.contains_key(&path) {
            let Some(source) = self.read(&path) else {
                return false;
            };
            let Ok(functions) = crate::analysis::callables(&destination.path, &source) else {
                return false;
            };
            self.returns.insert(path.clone(), functions);
        }
        let Some(function) = self.returns[&path].iter().find(|function| {
            function.line == destination.line && function.column == destination.column
        }) else {
            return false;
        };
        let Some(return_type) = &function.return_type else {
            return false;
        };
        let name = return_type
            .split('<')
            .next()
            .unwrap_or(return_type)
            .trim()
            .trim_end_matches("::");
        if name.is_empty()
            || !name
                .chars()
                .all(|character| character.is_alphanumeric() || "_:.$".contains(character))
        {
            return false;
        }
        if rust_primitive(name)
            || matches!(
                name,
                "void"
                    | "never"
                    | "unknown"
                    | "any"
                    | "string"
                    | "number"
                    | "boolean"
                    | "object"
                    | "undefined"
                    | "null"
                    | "symbol"
                    | "bigint"
            )
        {
            return false;
        }
        let owner = function.owner.clone();
        let name = name.to_owned();
        let Some(relative) = path
            .strip_prefix(&self.workspace)
            .ok()
            .map(|path| path.to_string_lossy().replace('\\', "/"))
        else {
            return false;
        };
        let separator = path_separator(&relative);
        let returned = self.type_target(
            &relative,
            &owner
                .split(separator)
                .map(str::to_owned)
                .collect::<Vec<_>>(),
            &name.split(separator).map(str::to_owned).collect::<Vec<_>>(),
        );
        self.role(&returned) == Some(forge_syntax::syntax::DeclarationRole::Type)
            || matches!(returned, DeclarationResolution::Unverified { .. })
    }

    /// Resolve a call target in its caller's lexical declaration scope.
    pub fn callable(&mut self, path: &str, owner: &str, name: &str) -> DeclarationResolution {
        let absolute = normalize(&self.workspace.join(path));
        let Some(file) = self.file.get(&absolute).cloned() else {
            return unverified("caller has no declaration index");
        };
        let separator = path_separator(path);
        let name = name.split("::<").next().unwrap_or(name);
        let reference = DeclarationReference {
            path: name
                .replace(
                    ':',
                    if file.strategy == ResolverStrategy::Cargo {
                        ":"
                    } else {
                        "."
                    },
                )
                .split(separator)
                .map(str::to_owned)
                .collect(),
            position: forge_syntax::syntax::DeclarationPosition { line: 1, column: 0 },
            length: name.len(),
            scope: owner.split(separator).map(str::to_owned).collect(),
            value_namespace: true,
            macro_namespace: false,
            conditional: false,
        };
        let result = self.resolve_reference(&file, &reference, true);
        let property = match &result {
            DeclarationResolution::Resolved { destination } => self
                .file
                .get(Path::new(&destination.path))
                .is_some_and(|file| {
                    file.index.symbol.iter().any(|symbol| {
                        symbol.property
                            && symbol.position.line == destination.line
                            && symbol.position.column == destination.column
                    })
                }),
            _ => false,
        };
        if file.strategy != ResolverStrategy::Cargo
            || matches!(result, DeclarationResolution::Ambiguous { .. })
            || matches!(result, DeclarationResolution::Resolved { .. }) && !property
            || reference.path.len() < 2
        {
            return result;
        }
        let mut container = reference;
        let member = container.path.pop().unwrap();
        container.value_namespace = false;
        let DeclarationResolution::Resolved { destination } =
            self.resolve_reference(&file, &container, true)
        else {
            return result;
        };
        let Some(target) = self.file.get(std::path::Path::new(&destination.path)) else {
            return result;
        };
        let Some(owner) = target.index.symbol.iter().find(|symbol| {
            symbol.position.line == destination.line && symbol.position.column == destination.column
        }) else {
            return result;
        };
        let mut scope = owner.scope.clone();
        scope.push(owner.name.clone());
        let candidates = target
            .index
            .symbol
            .iter()
            .filter(|symbol| {
                symbol.name == member
                    && symbol.value_namespace
                    && !symbol.conditional
                    && symbol.scope.starts_with(&scope)
                    && symbol.scope.len() == scope.len() + 1
                    && symbol
                        .scope
                        .last()
                        .is_some_and(|scope| scope.contains("impl"))
            })
            .map(|symbol| resolved(target, symbol))
            .collect::<Vec<_>>();
        combine(candidates, || result, true)
    }

    fn resolve_reference(
        &mut self,
        file: &IndexedFile,
        reference: &DeclarationReference,
        navigation: bool,
    ) -> DeclarationResolution {
        if reference.conditional {
            return unverified("reference is conditionally compiled");
        }
        if reference.path.iter().any(|part| part.contains(['<', '>'])) {
            return unverified("qualified or dependent types require semantic evidence");
        }
        if file.strategy == ResolverStrategy::SourceModule {
            return self.resolve_ts(file, reference, &mut HashSet::new());
        }
        let scope = joined(&file.module, &reference.scope);
        for depth in (0..=scope.len()).rev() {
            let result = self.rust_member(
                &file.package,
                &scope[..depth],
                &reference.path,
                reference.value_namespace,
                RustAccess {
                    package: &file.package,
                    scope: &scope,
                    navigation,
                    macro_namespace: reference.macro_namespace,
                },
                &mut RustLookup::default(),
            );
            let bound = reference.path.first().is_some_and(|name| {
                self.rust_bound(
                    &file.package,
                    &scope[..depth],
                    name,
                    reference.value_namespace,
                    reference.macro_namespace,
                )
            });
            if bound
                || matches!(
                    result,
                    DeclarationResolution::Resolved { .. }
                        | DeclarationResolution::Intrinsic
                        | DeclarationResolution::Ambiguous { .. }
                )
            {
                return result;
            }
        }
        let first = reference.path.first().map(String::as_str).unwrap_or("");
        let package = self.package.get(&file.package).cloned().unwrap_or_default();
        if first == "crate"
            || first == "self"
            || first == "super"
            || package.dependency.contains_key(first)
            || matches!(first, "std" | "core" | "alloc")
        {
            return self.resolve_rust_path(
                &file.package,
                &file.module,
                &reference.path,
                reference.value_namespace,
                RustAccess {
                    package: &file.package,
                    scope: &scope,
                    navigation,
                    macro_namespace: reference.macro_namespace,
                },
                &mut RustLookup::default(),
            );
        }
        if !reference.value_namespace && reference.path.len() == 1 && rust_primitive(first) {
            return DeclarationResolution::Intrinsic;
        }
        if !package.no_implicit_prelude && !file.index.no_implicit_prelude {
            return unverified("External and prelude references are unchecked during planning");
        }
        self.missing_rust(&file.package, &reference.path.join("::"))
    }

    fn exported_resolution(
        &self,
        result: DeclarationResolution,
        visibility: SymbolVisibility,
    ) -> DeclarationResolution {
        if visibility == SymbolVisibility::Public
            && let DeclarationResolution::Resolved { destination } = &result
            && let Some(file) = self.file.get(Path::new(&destination.path))
        {
            let index = file.original.as_deref().unwrap_or(&file.index);
            if index.symbol.iter().any(|symbol| {
                symbol.position.line == destination.line
                    && symbol.position.column == destination.column
                    && symbol.visibility != SymbolVisibility::Public
            }) {
                return invalid(
                    "public re-export refers to a declaration with restricted visibility",
                );
            }
        }
        result
    }

    fn resolve_rust_path(
        &mut self,
        package: &str,
        scope: &[String],
        path: &[String],
        value: bool,
        origin: RustAccess<'_>,
        visited: &mut RustLookup,
    ) -> DeclarationResolution {
        let Some(first) = path.first().map(String::as_str) else {
            return invalid("empty Rust import path");
        };
        match first {
            "crate" => self.rust_member(package, &[], &path[1..], value, origin, visited),
            "self" => self.rust_member(package, scope, &path[1..], value, origin, visited),
            "super" => {
                if scope.is_empty() {
                    invalid("super refers outside the crate root")
                } else {
                    self.resolve_rust_path(
                        package,
                        &scope[..scope.len() - 1],
                        &path[1..],
                        value,
                        origin,
                        visited,
                    )
                }
            }
            "std" | "core" | "alloc" => {
                unverified("External standard-library references are unchecked during planning")
            }
            _ => {
                if self.rust_bound(package, scope, first, value, origin.macro_namespace) {
                    return self.rust_member(package, scope, path, value, origin, visited);
                }
                if let Some(dependency) = self
                    .package
                    .get(package)
                    .and_then(|package| package.dependency.get(first))
                    .cloned()
                {
                    return self.rust_member(&dependency, &[], &path[1..], value, origin, visited);
                }
                self.rust_member(package, &[], path, value, origin, visited)
            }
        }
    }

    fn rust_bound(
        &self,
        package: &str,
        scope: &[String],
        name: &str,
        value: bool,
        macro_namespace: bool,
    ) -> bool {
        self.rust_scope_file(package, scope).is_some_and(|file| {
            let relative = scope.strip_prefix(file.module.as_slice()).unwrap();
            file.index.symbol.iter().any(|symbol| {
                symbol.scope == relative
                    && symbol.name == name
                    && if macro_namespace {
                        symbol.macro_namespace
                    } else if value {
                        symbol.value_namespace
                    } else {
                        symbol.type_namespace
                    }
            }) || file.index.import.iter().any(|import| {
                import.scope == relative && !import.glob && import.alias.as_deref() == Some(name)
            })
        })
    }

    fn rust_scope_file(&self, package: &str, scope: &[String]) -> Option<&IndexedFile> {
        (0..=scope.len()).rev().find_map(|depth| {
            self.module
                .get(&(package.into(), scope[..depth].to_vec()))
                .and_then(|path| self.file.get(path))
        })
    }

    fn rust_member(
        &mut self,
        package: &str,
        scope: &[String],
        path: &[String],
        value: bool,
        origin: RustAccess<'_>,
        visited: &mut RustLookup,
    ) -> DeclarationResolution {
        if crate::resolution_deadline::ResolutionDeadline::check().is_err() {
            return unverified("plan resolution expired");
        }
        if self.trace.is_some() {
            self.work.member_calls += 1;
            self.work.max_depth = self.work.max_depth.max(visited.members.len());
        }
        let key = format!("{package}:{}:{}:{value}", scope.join("::"), path.join("::"));
        if visited.members.len() > 256 || !visited.members.insert(key.clone()) {
            if self.trace.is_some() {
                self.work.cycle_or_depth_stops += 1;
            }
            return unverified("cyclic or excessively deep re-export chain");
        }
        let result = self.rust_member_inner(package, scope, path, value, origin, visited);
        visited.members.remove(&key);
        result
    }

    fn rust_member_inner(
        &mut self,
        package: &str,
        scope: &[String],
        path: &[String],
        value: bool,
        origin: RustAccess<'_>,
        visited: &mut RustLookup,
    ) -> DeclarationResolution {
        for depth in 0..=scope.len() {
            let module = &scope[..depth];
            if let Some((target, conditional)) = self
                .pending_module
                .remove(&(package.into(), module.to_vec()))
            {
                if let Err(error) = self.load_rust(&target, package, module) {
                    self.package.entry(package.into()).or_default().incomplete = true;
                    return unverified(&format!("module source cannot be indexed: {error:#}"));
                }
                if conditional {
                    return unverified("module is conditionally compiled");
                }
            }
        }
        if path.is_empty() || path == ["*"] {
            return if self.module.contains_key(&(package.into(), scope.to_vec())) {
                DeclarationResolution::Intrinsic
            } else {
                self.missing_rust(package, &scope.join("::"))
            };
        }
        let first = &path[0];
        let mut results = Vec::new();
        let files = self
            .rust_scope_file(package, scope)
            .cloned()
            .into_iter()
            .collect::<Vec<_>>();
        if self.trace.is_some() {
            self.work.file_scans += files.len();
        }
        for file in &files {
            let relative = scope.strip_prefix(file.module.as_slice());
            let Some(relative) = relative else {
                continue;
            };
            for symbol in file.index.symbol.iter().filter(|symbol| {
                symbol.scope == relative
                    && &symbol.name == first
                    && if origin.macro_namespace {
                        symbol.macro_namespace
                    } else if value {
                        symbol.value_namespace
                    } else {
                        symbol.type_namespace
                    }
            }) {
                if !accessible(symbol.visibility, package, scope, origin) {
                    return invalid("declaration is not public outside its crate");
                }
                let local_conditional_use = origin.navigation
                    && origin.package == package
                    && match symbol.role {
                        forge_syntax::syntax::DeclarationRole::Callable => {
                            origin.scope.starts_with(scope)
                        }
                        forge_syntax::syntax::DeclarationRole::Module => origin
                            .scope
                            .starts_with(&joined(scope, std::slice::from_ref(&symbol.name))),
                        _ => false,
                    };
                if symbol.conditional && !local_conditional_use {
                    results.push(unverified("declaration is conditionally compiled"));
                } else if path.len() == 1 {
                    results.push(resolved(file, symbol));
                } else if symbol.parameter {
                    results.push(unverified(
                        "associated types on generic parameters require semantic evidence",
                    ));
                } else {
                    let mut nested = scope.to_vec();
                    nested.push(first.clone());
                    results.push(self.rust_member(
                        package,
                        &nested,
                        &path[1..],
                        value,
                        origin,
                        visited,
                    ));
                }
            }
            // A qualified path enters its lexical container before considering same-named aliases.
            if path.len() > 1 && !results.is_empty() {
                return combine(
                    results,
                    || self.missing_rust(package, &joined(scope, path).join("::")),
                    origin.navigation,
                );
            }
            for import in file.index.import.iter().filter(|import| {
                import.scope == relative && !import.glob && import.alias.as_ref() == Some(first)
            }) {
                if !accessible(import.visibility, package, scope, origin) {
                    continue;
                }
                if import.conditional {
                    results.push(unverified("re-export is conditionally compiled"));
                    continue;
                }
                let mut target = import.path.clone();
                target.extend(if import.glob { path } else { &path[1..] }.iter().cloned());
                let result = self.resolve_rust_path(
                    package,
                    scope,
                    &target,
                    value,
                    RustAccess {
                        package,
                        scope,
                        ..origin
                    },
                    visited,
                );
                results.push(self.exported_resolution(result, import.visibility));
            }
        }
        // Lexical declarations and explicit imports take precedence over wildcard imports.
        if !results.is_empty() {
            return combine(
                results,
                || self.missing_rust(package, &joined(scope, path).join("::")),
                origin.navigation,
            );
        }
        // A wildcard must resolve its source module before it can supply this name.
        // Re-entering the same wildcard lookup with a growing suffix cannot locate that module.
        let wildcard = (package.to_owned(), scope.to_vec(), first.clone(), value);
        let previous = visited.wildcards.get(&wildcard).copied();
        if previous.is_some_and(|length| path.len() >= length) {
            return self.missing_rust(package, first);
        }
        visited.wildcards.insert(wildcard.clone(), path.len());
        for file in &files {
            let Some(relative) = scope.strip_prefix(file.module.as_slice()) else {
                continue;
            };
            for import in file
                .index
                .import
                .iter()
                .filter(|import| import.scope == relative && import.glob)
            {
                if !accessible(import.visibility, package, scope, origin) {
                    continue;
                }
                if import.conditional {
                    results.push(unverified("re-export is conditionally compiled"));
                    continue;
                }
                if self.trace.is_some() {
                    self.work.glob_branches += 1;
                }
                let target = joined(&import.path, path);
                let result = self.resolve_rust_path(
                    package,
                    scope,
                    &target,
                    value,
                    RustAccess {
                        package,
                        scope,
                        ..origin
                    },
                    visited,
                );
                results.push(self.exported_resolution(result, import.visibility));
            }
        }
        if let Some(length) = previous {
            visited.wildcards.insert(wildcard, length);
        } else {
            visited.wildcards.remove(&wildcard);
        }
        combine(
            results,
            || self.missing_rust(package, &joined(scope, path).join("::")),
            origin.navigation,
        )
    }

    fn missing_rust(&self, package: &str, name: &str) -> DeclarationResolution {
        match self.package.get(package) {
            None => unverified("dependency source or standard-library source is unavailable"),
            Some(package) if package.incomplete => unverified(
                "source graph contains macros, generated modules, unsupported syntax, or unavailable modules",
            ),
            _ => invalid(&format!("no accessible declaration resolves `{name}`")),
        }
    }
}

/// Identify the submitted declarations and dependency locks a validation report describes.
pub fn fingerprint(design: &DeclarationDesign) -> Result<String> {
    let parsed = design.parsed()?;
    Ok(crate::digest(&serde_json::to_vec(&(
        &parsed.proposed,
        &parsed.proposed_calls,
        &design.cargo_lock,
    ))?))
}

fn normalize(path: &Path) -> PathBuf {
    let mut result = PathBuf::new();
    for component in path.components() {
        match component {
            std::path::Component::CurDir => {}
            std::path::Component::ParentDir => {
                result.pop();
            }
            _ => result.push(component.as_os_str()),
        }
    }
    result
}

fn joined(prefix: &[String], suffix: &[String]) -> Vec<String> {
    prefix.iter().chain(suffix).cloned().collect()
}
fn invalid(reason: &str) -> DeclarationResolution {
    DeclarationResolution::Invalid {
        reason: reason.into(),
    }
}
fn unverified(reason: &str) -> DeclarationResolution {
    DeclarationResolution::Unverified {
        reason: reason.into(),
    }
}

fn resolved(file: &IndexedFile, symbol: &DeclarationSymbol) -> DeclarationResolution {
    let position = file
        .original
        .as_ref()
        .and_then(|index| {
            index
                .symbol
                .iter()
                .find(|original| original.name == symbol.name && original.scope == symbol.scope)
        })
        .map(|original| original.position)
        .unwrap_or(symbol.position);
    DeclarationResolution::Resolved {
        destination: DeclarationDestination {
            path: file.path.to_string_lossy().into_owned(),
            line: position.line,
            column: position.column,
            proposed: file.proposed,
            name: symbol.name.clone(),
            module_file: false,
        },
    }
}

fn combine(
    results: Vec<DeclarationResolution>,
    missing: impl FnOnce() -> DeclarationResolution,
    navigation: bool,
) -> DeclarationResolution {
    let mut destinations = Vec::new();
    let mut uncertain = None;
    for result in results {
        match result {
            DeclarationResolution::Resolved { destination } => {
                if !destinations.contains(&destination) {
                    destinations.push(destination);
                }
            }
            DeclarationResolution::Intrinsic => return DeclarationResolution::Intrinsic,
            DeclarationResolution::Ambiguous { .. } => return result,
            DeclarationResolution::Unverified { .. } => uncertain = Some(result),
            DeclarationResolution::Invalid { .. } => {}
        }
    }
    if destinations.len() > 1 {
        return DeclarationResolution::Ambiguous {
            reason: "multiple accessible declarations resolve this name".into(),
        };
    }
    // Navigation can use one concrete destination without claiming feature availability.
    if let Some(result) = uncertain.filter(|_| !navigation || destinations.is_empty()) {
        return result;
    }
    match destinations.pop() {
        Some(destination) => DeclarationResolution::Resolved { destination },
        None => missing(),
    }
}

fn rust_primitive(name: &str) -> bool {
    matches!(
        name,
        "bool"
            | "char"
            | "str"
            | "u8"
            | "u16"
            | "u32"
            | "u64"
            | "u128"
            | "usize"
            | "i8"
            | "i16"
            | "i32"
            | "i64"
            | "i128"
            | "isize"
            | "f16"
            | "f32"
            | "f64"
            | "f128"
    )
}

fn record(
    report: &mut DeclarationValidation,
    workspace: &Path,
    path: &Path,
    position: DeclarationPosition,
    reference: &str,
    result: DeclarationResolution,
) {
    report.checked += 1;
    if matches!(&result, DeclarationResolution::Unverified { reason } if reason.starts_with("rust-src is unavailable"))
    {
        return;
    }
    let (error, reason) = match result {
        DeclarationResolution::Resolved { .. } | DeclarationResolution::Intrinsic => return,
        DeclarationResolution::Invalid { reason } | DeclarationResolution::Ambiguous { reason } => {
            (true, reason)
        }
        DeclarationResolution::Unverified { reason } => (false, reason),
    };
    report.diagnostic.push(DeclarationDiagnostic {
        path: path
            .strip_prefix(workspace)
            .unwrap_or(path)
            .to_string_lossy()
            .replace('\\', "/"),
        line: position.line,
        column: position.column,
        reference: reference.into(),
        error,
        reason,
        kind: DeclarationDiagnosticKind::Reference,
    });
}

#[cfg(test)]
mod resolution_cache_tests {
    use super::*;

    #[test]
    fn resolver_matches_complete_view_and_isolates_queries() -> Result<()> {
        let root = tempfile::tempdir()?;
        let cache = Arc::new(crate::analysis::PlanAnalysisCache::default());
        let resolve = |sources| {
            cache.clone().run(|| {
                let design = DeclarationDesign::scratch(sources)?;
                DeclarationResolver::planned(root.path(), &design, false)
            })
        };
        let mut sources = BTreeMap::from([("lib.rs".into(), "pub mod inner;".into())]);
        let mut first = resolve(sources.clone())?;
        first.warning.push("query-local warning".into());
        let repeated = resolve(sources.clone())?;
        assert!(Arc::ptr_eq(&first.snapshot, &repeated.snapshot));
        assert!(
            !repeated
                .warning
                .iter()
                .any(|warning| warning == "query-local warning")
        );
        sources.insert("inner.rs".into(), "pub struct Item;".into());
        let expanded = resolve(sources.clone())?;
        assert!(!Arc::ptr_eq(&first.snapshot, &expanded.snapshot));
        assert!(expanded.index("inner.rs").is_some());
        sources.insert("inner.rs".into(), "pub struct Other;".into());
        let edited = resolve(sources)?;
        assert!(!Arc::ptr_eq(&expanded.snapshot, &edited.snapshot));
        assert_eq!(edited.index("inner.rs").unwrap().symbol[0].name, "Other");
        Ok(())
    }
}
