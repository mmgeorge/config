//! Resolve Lua calls in captured comparison sources.

use std::collections::{BTreeSet, HashMap, HashSet};
use std::sync::Arc;

use forge_call_analysis::{
    Analysis, CallAnalyzer, Change, Comparison, Declaration, Declarations, Location, Site, Sources,
};
use forge_syntax::syntax::{
    SyntaxLanguage,
    call_graph::{CallGraph, CallTarget},
};

/// Reuse the syntax worker's binding evidence independently on each side.
pub struct LuaAnalyzer {
    pub before: HashMap<String, Arc<CallGraph>>,
    pub after: HashMap<String, Arc<CallGraph>>,
}

impl CallAnalyzer for LuaAnalyzer {
    fn needs_source_text(&self) -> bool {
        false
    }

    fn supports(&self, path: &str) -> bool {
        SyntaxLanguage::for_path(path) == Some(SyntaxLanguage::Lua)
    }

    fn analyze(&self, comparison: &Comparison) -> Result<Analysis, String> {
        let changed = &comparison.changed;
        let paired = Declarations::pair(
            comparison,
            declarations(&self.before, changed),
            declarations(&self.after, changed),
        );
        let edits = paired
            .definitions
            .iter()
            .filter(|item| item.change != Change::Unchanged);
        let before = calls(
            &self.before,
            &comparison.before,
            changed,
            edits.clone().filter_map(|item| item.before.clone()).collect(),
        );
        let after = calls(
            &self.after,
            &comparison.after,
            changed,
            edits.filter_map(|item| item.after.clone()).collect(),
        );
        Ok(paired.finish(before, after))
    }
}

fn declarations(
    graphs: &HashMap<String, Arc<CallGraph>>,
    changed: &BTreeSet<String>,
) -> Vec<Declaration> {
    let mut declarations = Vec::new();
    for path in changed {
        let Some(graph) = graphs.get(path) else {
            continue;
        };
        for callable in &graph.callables {
            let Some(fingerprint) = callable.fingerprint else {
                continue;
            };
            let span = &callable.definition;
            declarations.push(Declaration {
                identity: callable.identity.clone(),
                name: callable.name.clone(),
                location: Location {
                    path: path.clone(),
                    offset: span.bytes.start,
                },
                line: span.line,
                column: span.column,
                fingerprint,
            });
        }
    }
    declarations
}

fn calls(
    graphs: &HashMap<String, Arc<CallGraph>>,
    sources: &Sources,
    changed: &BTreeSet<String>,
    mut pending: Vec<Location>,
) -> Vec<Site> {
    if pending.is_empty() {
        return Vec::new();
    }
    let mut incoming = HashMap::<Location, Vec<Site>>::new();
    for path in changed {
        let Some(graph) = graphs.get(path) else {
            continue;
        };
        for caller in &graph.callables {
            for site in &caller.calls {
                if let Some(target) = resolve(graphs, sources, changed, path, &site.target) {
                    incoming.entry(target.clone()).or_default().push(Site {
                        possible: false,
                        caller: Location {
                            path: path.clone(),
                            offset: caller.definition.bytes.start,
                        },
                        site: site.span.bytes.start,
                        target,
                    });
                }
            }
        }
    }
    let mut calls = Vec::new();
    while let Some(target) = pending.pop() {
        if let Some(parents) = incoming.remove(&target) {
            pending.extend(parents.iter().map(|edge| edge.caller.clone()));
            calls.extend(parents);
        }
    }
    calls
}

fn resolve<'a>(
    graphs: &'a HashMap<String, Arc<CallGraph>>,
    sources: &'a Sources,
    changed: &BTreeSet<String>,
    mut path: &'a str,
    mut target: &'a CallTarget,
) -> Option<Location> {
    // Returned tables can forward bindings from another module, even cyclically.
    let mut visited = HashSet::new();
    loop {
        match target {
            CallTarget::Local(index) => {
                let callable = graphs.get(path)?.callables.get(*index)?;
                return Some(Location {
                    path: path.to_owned(),
                    offset: callable.definition.bytes.start,
                });
            }
            CallTarget::Import { source, name, member } => {
                path = module_path(sources, path, source)?;
                if !changed.contains(path) || !visited.insert((path, name)) {
                    return None;
                }
                let mut exports = graphs.get(path)?.exports.iter().filter(|export| {
                    export.name == *name && export.member == *member
                });
                target = &exports.next()?.target;
                if exports.any(|export| &export.target != target) {
                    return None;
                }
            }
            CallTarget::Unknown | CallTarget::Ambiguous | CallTarget::Unsupported => return None,
        }
    }
}

/// Prefer the caller's nearest Lua root before repository-wide fallbacks.
/// Check source presence first so an unchanged module still shadows a changed one.
fn module_path<'a>(sources: &'a Sources, origin: &str, source: &str) -> Option<&'a str> {
    let module = source.replace('.', "/");
    let root = origin
        .rmatch_indices('/')
        .map(|(index, _)| &origin[..=index])
        .find(|prefix| *prefix == "lua/" || prefix.ends_with("/lua/"));
    for prefix in root.into_iter().chain(["", "lua/"]) {
        for suffix in [".lua", "/init.lua"] {
            let candidate = format!("{prefix}{module}{suffix}");
            if let Some((path, _)) = sources.get_key_value(&candidate) {
                return Some(path);
            }
        }
    }
    None
}
