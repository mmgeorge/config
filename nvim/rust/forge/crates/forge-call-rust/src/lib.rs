//! rust-analyzer call hierarchy over captured revisions, without executing Cargo.

mod declarations;
mod workspace;

use std::collections::{HashMap, HashSet};
use std::time::Instant;

use forge_call_analysis::{
    Analysis, CallAnalyzer, Change, Comparison, Declarations, Location, Revision, SideTiming, Site,
    Sources,
};
use ra_ap_base_db::salsa::{Cancelled, Database};
use ra_ap_hir::{AsAssocItem, AssocItem, Function, Semantics};
use ra_ap_ide_db::{EditionedFileId, RootDatabase, defs::{Definition, NameRefClass}, search::SearchScope};
use ra_ap_syntax::{AstNode, ast::{self, HasName}};

use workspace::Workspace;

/// Discover edits first so non-code diffs need no semantic workspace.
pub struct RustAnalyzer;

impl CallAnalyzer for RustAnalyzer {
    fn supports(&self, path: &str) -> bool {
        path.ends_with(".rs")
    }

    fn metadata(&self, path: &str) -> bool {
        matches!(path.rsplit('/').next(), Some("Cargo.toml" | "Cargo.lock"))
    }

    fn analyze(&self, comparison: &Comparison) -> Result<Analysis, String> {
        // The host retains every tracing span for diagnostic correlation. Inference
        // emits spans for individual solver steps. Keep just the adapter's phase timings.
        tracing::dispatcher::with_default(&tracing::Dispatch::none(), || {
            Cancelled::catch(std::panic::AssertUnwindSafe(|| Self::compare(comparison)))
                .map_err(|error| error.to_string())?
        })
    }
}

impl RustAnalyzer {
    fn compare(comparison: &Comparison) -> Result<Analysis, String> {
        let mut workspace = Workspace::new(comparison)?;
        let token = workspace.host.raw_database().cancellation_token();
        comparison.on_cancel(move || token.cancel())?;
        let mut before = Snapshot::new(comparison, Revision::Before, &comparison.before);
        let mut after = Snapshot::new(comparison, Revision::After, &comparison.after);
        let declarations = Declarations::pair(
            comparison, before.discover(&mut workspace), after.discover(&mut workspace),
        );
        let old = before.incoming(&mut workspace, &declarations)?;
        let new = after.incoming(&mut workspace, &declarations)?;
        let mut analysis = declarations.finish(old, new);
        if let Some(stats) = &mut before.timing {
            stats.retained_calls = analysis.calls.iter().filter(|call| call.before.is_some()).count();
        }
        if let Some(stats) = &mut after.timing {
            stats.retained_calls = analysis.calls.iter().filter(|call| call.after.is_some()).count();
        }
        analysis.timing.extend(before.timing);
        analysis.timing.extend(after.timing);
        Ok(analysis)
    }
}

struct Snapshot<'a> {
    comparison: &'a Comparison,
    side: Revision,
    sources: &'a Sources,
    timing: Option<SideTiming>,
}

impl<'a> Snapshot<'a> {
    fn new(comparison: &'a Comparison, side: Revision, sources: &'a Sources) -> Self {
        Self { comparison, side, sources, timing: None }
    }

    fn report(&self, before: &'static str, after: &'static str, count: usize) {
        if let Some(send) = &self.comparison.progress {
            let phase = match self.side {
                Revision::Before => before,
                Revision::After => after,
            };
            send(phase, "rust", count);
        }
    }

    fn discover(&mut self, workspace: &mut Workspace<'_>) -> Vec<forge_call_analysis::Declaration> {
        let mut declarations = Vec::new();
        let mut paths = self.comparison.changed.iter().filter_map(|path| {
            if !path.ends_with(".rs") {
                return None;
            }
            Some((path.as_str(), self.sources.get(path)?.as_ref()))
        }).peekable();
        if paths.peek().is_none() {
            return declarations;
        }
        self.report("before.index", "after.index", self.comparison.changed.len());
        let started = self.comparison.timing.then(Instant::now);
        let mut candidates = 0;
        for (path, text) in paths {
            let wrappers = declarations::collect(path, text, &mut declarations, &mut candidates);
            workspace.wrappers.entry(path.to_owned()).or_default().extend(wrappers);
        }
        self.timing = started.map(|start| SideTiming {
            side: self.side,
            candidate_sites: candidates,
            indexing_us: microseconds(start),
            ..SideTiming::default()
        });
        declarations
    }

    fn incoming(
        &mut self,
        workspace: &mut Workspace<'a>,
        declarations: &Declarations,
    ) -> Result<Vec<Site>, String> {
        let mut pending = Vec::new();
        let mut locations = HashMap::new();
        for definition in &declarations.definitions {
            let location = match self.side {
                Revision::Before => &definition.before,
                Revision::After => &definition.after,
            };
            if let Some(location) = location {
                locations.insert((workspace.files[location.path.as_str()], location.offset), location);
                if definition.change != Change::Unchanged {
                    pending.push(location);
                }
            }
        }
        if pending.is_empty() {
            return Ok(Vec::new());
        }
        self.report("before.workspace", "after.workspace", self.sources.len());
        workspace.load(self.comparison, self.sources, &mut self.timing)?;
        self.report("before.resolve", "after.resolve", 0);
        let database = workspace.host.raw_database();
        let started = self.timing.as_ref().map(|_| Instant::now());
        let mut reported = started;
        let mut visited = HashSet::new();
        let mut repeated = 0;
        let mut result = Vec::new();
        let mut resolution = 0.0;
        let mut matched = 0;
        let mut resolved = 0;
        ra_ap_hir::attach_db(database, || {
            let semantics = Semantics::new(database);
            let files: HashSet<_> = locations.keys().map(|&(file, _)| file).collect();
            let files: Vec<_> = files.iter().map(|&file| {
                EditionedFileId::current_edition(database, file)
            }).collect();
            let scope = SearchScope::files(&files);
            // A contract can be reached from many implementations and from its
            // own edit. Search its callers just once for this revision.
            let mut searches = HashMap::new();
            let mut first_search = true;
            while let Some(target) = pending.pop() {
                if !visited.insert(target) {
                    repeated += 1;
                    continue;
                }
                let resolving = started.map(|_| Instant::now());
                let file = workspace.files[target.path.as_str()];
                let file = EditionedFileId::current_edition(database, file);
                if let Some(function) = function_at(&semantics, file, target) {
                    if first_search {
                        self.report("before.references", "after.references", 0);
                        first_search = false;
                    }
                    let contract = trait_method(database, function);
                    for method in std::iter::once(function).chain(contract) {
                        let hits = searches.entry(method).or_insert_with(|| {
                            let mut hits = Vec::new();
                            matched += references(&semantics, method, &scope, |file, offset, site| {
                                if let Some(&caller) = locations.get(&(file.file_id(database), offset)) {
                                    hits.push((caller, site));
                                }
                            });
                            resolved += hits.len();
                            hits
                        });
                        if hits.is_empty() {
                            continue;
                        }
                        let possible = method != function;
                        // Group possible implementations under a called trait
                        // declaration when it belongs to the displayed graph.
                        if possible
                            && let Some(key) = method_location(&semantics, method)
                            && let Some(&caller) = locations.get(&key)
                        {
                            result.push(Site {
                                caller: caller.clone(), site: caller.offset,
                                target: target.clone(), possible,
                            });
                            pending.push(caller);
                            continue;
                        }
                        for &(caller, site) in hits.iter() {
                            result.push(Site {
                                caller: caller.clone(), site, target: target.clone(), possible,
                            });
                            pending.push(caller);
                        }
                    }
                }
                if let Some(start) = resolving {
                    resolution += microseconds(start);
                    if reported.is_some_and(|last| last.elapsed().as_secs() >= 1) {
                        self.report("before.resolve", "after.resolve", visited.len());
                        reported = Some(Instant::now());
                    }
                }
            }
        });
        if let (Some(stats), Some(start)) = (self.timing.as_mut(), started) {
            stats.resolution_us = resolution;
            stats.traversal_us = microseconds(start) - resolution;
            stats.visited_definitions = visited.len();
            stats.repeated_visits = repeated;
            stats.matched_references = matched;
            stats.resolved_sites = resolved;
        }
        Ok(result)
    }
}

fn function_at(
    semantics: &Semantics<'_, RootDatabase>,
    file: EditionedFileId,
    location: &Location,
) -> Option<Function> {
    let tree = semantics.parse(file);
    let offset = u32::try_from(location.offset).ok()?.into();
    let name = tree.syntax().token_at_offset(offset).right_biased()?.parent()?;
    let function = ast::Fn::cast(name.parent()?)?;
    semantics.to_def(&function)
}

fn method_location(
    semantics: &Semantics<'_, RootDatabase>,
    method: Function,
) -> Option<(ra_ap_vfs::FileId, usize)> {
    let name = semantics.source(method)?.value.name()?;
    let range = semantics.original_range(name.syntax());
    Some((range.file_id.file_id(semantics.db), usize::from(range.range.start())))
}

/// Match an implementation to its declaration by resolved trait identity.
fn trait_method(database: &RootDatabase, function: Function) -> Option<Function> {
    let interface = function.as_assoc_item(database)?.implemented_trait(database)?;
    let name = function.name(database);
    interface.items(database).into_iter().find_map(|item| match item {
        AssocItem::Function(method) if method.name(database) == name => Some(method),
        _ => None,
    })
}

/// Native usage search verifies the actual target, including inferred method
/// receivers. An explicit import alias needs a second search under its new name.
fn references(
    semantics: &Semantics<'_, RootDatabase>,
    target: Function,
    scope: &SearchScope,
    mut emit: impl FnMut(EditionedFileId, usize, usize),
) -> usize {
    let mut matched = 0;
    let trait_declaration = target.as_assoc_item(semantics.db)
        .and_then(|item| item.container_trait(semantics.db)).is_some();
    let mut names = vec![None];
    let mut seen = HashSet::new();
    while let Some(alias) = names.pop() {
        let usages = Definition::Function(target).usages(semantics).in_scope(scope)
            .with_rename(alias.as_ref()).all();
        for (file, references) in usages {
            matched += references.len();
            for reference in references {
                let Some(name) = reference.name.as_name_ref() else { continue };
                if let Some(import) = name.syntax().ancestors().find_map(ast::UseTree::cast) {
                    if let Some(rename) = import.rename()
                        && let Some(alias) = rename.name()
                        && seen.insert(alias.text().to_string())
                    {
                        names.push(Some(rename));
                    }
                    continue;
                }
                if !direct_call(name) {
                    continue;
                }
                // Trait usage search includes concrete calls. Only group calls
                // that resolve to the declaration itself.
                if trait_declaration && !matches!(NameRefClass::classify(semantics, name),
                    Some(NameRefClass::Definition(Definition::Function(resolved), _)) if resolved == target)
                {
                    continue;
                }
                let caller = semantics.ancestors_with_macros(name.syntax().clone())
                    .find_map(ast::Fn::cast).and_then(|function| function.name());
                if let Some(caller) = caller {
                    emit(file, usize::from(caller.syntax().text_range().start()),
                        usize::from(reference.range.start()));
                }
            }
        }
    }
    matched
}

/// A reference used as a value, argument, or path qualifier isn't an invocation.
fn direct_call(name: &ast::NameRef) -> bool {
    let Some(parent) = name.syntax().parent() else { return false };
    if let Some(method) = ast::MethodCallExpr::cast(parent.clone()) {
        return method.name_ref().as_ref() == Some(name);
    }
    let Some(path) = parent.parent().and_then(ast::Path::cast) else { return false };
    let Some(mut expression) = path.syntax().parent().and_then(ast::PathExpr::cast)
        .map(ast::Expr::PathExpr) else { return false };
    while let Some(parent) = expression.syntax().parent() {
        if let Some(call) = ast::CallExpr::cast(parent.clone()) {
            return call.expr() == Some(expression);
        }
        let Some(paren) = ast::ParenExpr::cast(parent) else { return false };
        expression = ast::Expr::ParenExpr(paren);
    }
    false
}

fn microseconds(start: Instant) -> f64 {
    start.elapsed().as_secs_f64() * 1_000_000.0
}
