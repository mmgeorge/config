use super::{
    super::{AdapterError, TestSelection},
    workspace::WorkspaceModel,
};
use std::collections::{BTreeMap, BTreeSet};

const FILTER_LIMIT: usize = 8 * 1024;

/// Keep Cargo's build inputs identical for discovery and execution.
#[derive(Debug, PartialEq, Eq)]
pub(super) enum CargoScope {
    Workspace,
    Package { name: String, library_only: bool },
}

impl CargoScope {
    /// Narrow only an explicit selection whose IDs all resolve to one workspace member.
    fn resolve(selection: &TestSelection, workspace: &WorkspaceModel) -> Self {
        if !workspace.package_scoped_nextest
            || !selection.affected.is_empty()
            || selection.ids.is_empty()
        {
            return Self::Workspace;
        }
        let package = workspace.packages.iter().find(|package| {
            selection.ids.iter().all(|id| {
                let id = id.as_str();
                if let Some(name) = id.strip_prefix("package:") {
                    return package.name == name;
                }
                let binary = id.split_once(' ').map_or(id, |(binary, _)| binary);
                package.targets.iter().any(|target| target.binary == binary)
            })
        });
        let Some(package) = package else {
            return Self::Workspace;
        };
        // Only a library binary uses the bare package name as its nextest ID.
        let library_only = selection.ids.iter().all(|id| {
            let id = id.as_str();
            id.split_once(' ').map_or(id, |(binary, _)| binary) == package.name
        });
        Self::Package {
            name: package.name.clone(),
            library_only,
        }
    }
}

/// List whole eligible binaries once so compression can see every unselected sibling.
pub(super) struct DiscoveryFilters {
    pub scope: CargoScope,
    expressions: Vec<String>,
    pub widened: Option<String>,
    cases: CaseFilter,
}

pub(super) enum CaseFilter {
    All,
    Substrings(Vec<String>),
    Names(BTreeMap<String, BTreeSet<String>>),
}

impl DiscoveryFilters {
    /// Whole-package and impact requests include every eligible case, even when mixed with IDs.
    pub fn queries(&self) -> Result<Vec<(String, &CaseFilter)>, AdapterError> {
        let mut queries: Vec<_> = self
            .expressions
            .iter()
            .map(|term| (term.clone(), &CaseFilter::All))
            .collect();
        if let CaseFilter::Names(names) = &self.cases {
            let binaries = names
                .keys()
                .map(|binary| binary_expression(binary));
            queries.extend(
                chunks(binaries)?
                    .into_iter()
                    .map(|term| (term, &self.cases)),
            );
        } else if matches!(self.cases, CaseFilter::Substrings(_)) {
            queries.push(("all()".into(), &self.cases));
        }
        Ok(queries)
    }

    /// Reject every unmatched term after all binaries have contributed eligible names.
    pub fn verify_matches(
        &self,
        selected: &BTreeMap<String, BTreeSet<String>>,
    ) -> Result<(), AdapterError> {
        let CaseFilter::Substrings(terms) = &self.cases else {
            return Ok(());
        };
        let missing: Vec<_> = terms
            .iter()
            .filter(|term| {
                !selected
                    .values()
                    .flatten()
                    .any(|name| name.contains(term.as_str()))
            })
            .map(|term| format!("no nextest cases match filter {term:?}"))
            .collect();
        if missing.is_empty() {
            return Ok(());
        }
        Err(AdapterError::Selection(missing.join("\n")))
    }
}

impl CaseFilter {
    /// Apply exact names and module boundaries only to cases nextest considers eligible.
    pub fn matches(&self, binary: &str, name: &str) -> bool {
        match self {
            CaseFilter::All => true,
            CaseFilter::Substrings(terms) => terms.iter().any(|term| name.contains(term)),
            CaseFilter::Names(names) => names.get(binary).is_some_and(|selected| {
                selected.contains(name)
                    || module_prefixes(name).any(|prefix| selected.contains(prefix))
            }),
        }
    }
}

/// Match literal text against the same eligible names used for compression.
pub(super) fn name_substrings(terms: &[String]) -> DiscoveryFilters {
    DiscoveryFilters {
        scope: CargoScope::Workspace,
        expressions: Vec::new(),
        cases: CaseFilter::Substrings(terms.to_vec()),
        widened: None,
    }
}

/// Compile opaque item selections only inside the nextest adapter.
pub(super) fn compile(
    selection: &TestSelection,
    workspace: &WorkspaceModel,
    repository: &std::path::Path,
) -> Result<DiscoveryFilters, AdapterError> {
    let repository = dunce::simplified(repository);
    let mut terms = BTreeSet::new();
    let mut names = BTreeMap::<String, BTreeSet<String>>::new();
    for id in &selection.ids {
        let id = id.as_str();
        let term = if let Some(package) = id.strip_prefix("package:") {
            format!("package(={})", escape(package))
        } else if let Some((binary, test)) = id.split_once(' ') {
            names
                .entry(binary.to_owned())
                .or_default()
                .insert(test.to_owned());
            continue;
        } else {
            binary_expression(id)
        };
        terms.insert(format!("({term})"));
    }
    let mut widened = None;
    for path in &selection.affected {
        let absolute = repository.join(path);
        let control = absolute.strip_prefix(&workspace.root).is_ok_and(|path| {
            matches!(
                path.to_str(),
                Some(
                    "Cargo.toml"
                        | "Cargo.lock"
                        | "rust-toolchain"
                        | "rust-toolchain.toml"
                        | "clippy.toml"
                        | ".clippy.toml"
                )
            ) || path.starts_with(".cargo")
                || path == std::path::Path::new(".config/nextest.toml")
        });
        let package = workspace
            .packages
            .iter()
            .filter(|package| absolute.starts_with(&package.directory))
            .max_by_key(|package| package.directory.components().count());
        if control || package.is_none() {
            widened = Some(format!("workspace-wide change: {path}"));
            break;
        }
        if let Some(package) = package {
            terms.insert(format!("rdeps(={})", escape(&package.name)));
        }
    }
    let all = selection.is_all() || widened.is_some();
    let expressions = if all {
        vec!["all()".into()]
    } else {
        chunks(terms)?
    };
    Ok(DiscoveryFilters {
        scope: CargoScope::resolve(selection, workspace),
        expressions,
        cases: if all || names.is_empty() {
            CaseFilter::All
        } else {
            CaseFilter::Names(names)
        },
        widened,
    })
}

/// Select a test executable by its exact nextest identity.
pub(super) fn binary_expression(binary: &str) -> String {
    format!("binary_id(={})", escape(binary))
}

/// Replace complete binary selections with a parent predicate using the runtime inventory.
pub(super) fn compress(
    binary: &str,
    selected: &BTreeSet<String>,
    available: &BTreeSet<String>,
) -> Result<String, AdapterError> {
    if !selected.is_subset(available) {
        return Err(AdapterError::Selection(format!(
            "nextest cases changed while resolving binary {binary}"
        )));
    }
    if selected == available {
        return Ok(binary_expression(binary));
    }
    // A module is complete exactly when no unselected case has that prefix.
    // Sorted names keep its descendants contiguous, so emit the prefix once.
    let incomplete: std::collections::HashSet<_> = available
        .difference(selected)
        .flat_map(|name| module_prefixes(name))
        .collect();
    let mut covered = None;
    let mut terms = Vec::new();
    for name in selected {
        if covered.is_some_and(|prefix: &str| name.starts_with(prefix)) {
            continue;
        }
        covered = module_prefixes(name).find(|prefix| !incomplete.contains(prefix));
        terms.push(match covered {
            Some(prefix) => format!("test(/^{}/)", regex::escape(prefix).replace('/', "\\/")),
            None => format!("test(={})", escape(name)),
        });
    }
    let cases = terms.join(" | ");
    Ok(format!("{} & ({cases})", binary_expression(binary)))
}

fn module_prefixes(name: &str) -> impl Iterator<Item = &str> {
    name.match_indices("::")
        .map(|(index, _)| &name[..index + 2])
}

/// Enforce the execution bound after exact-case compression, never by broadening the selection.
pub(super) fn combine<'a>(
    expressions: impl IntoIterator<Item = &'a str>,
) -> Result<String, AdapterError> {
    let expression = expressions
        .into_iter()
        .map(|expression| format!("({expression})"))
        .collect::<Vec<_>>()
        .join(" | ");
    if expression.len() > FILTER_LIMIT {
        return Err(AdapterError::Protocol(
            "nextest resolved selection exceeds the 8 KiB filter limit; select fewer cases or complete parent items".into(),
        ));
    }
    Ok(expression)
}

/// Partition discovery work so an oversized authored selection can still prove it is a whole binary.
fn chunks(terms: impl IntoIterator<Item = String>) -> Result<Vec<String>, AdapterError> {
    let mut expressions = Vec::new();
    let mut current = String::new();
    for term in terms {
        if term.len() > FILTER_LIMIT {
            return Err(AdapterError::Protocol(
                "nextest item exceeds the 8 KiB filter limit".into(),
            ));
        }
        if !current.is_empty() && current.len() + 3 + term.len() > FILTER_LIMIT {
            expressions.push(std::mem::take(&mut current));
        }
        if !current.is_empty() {
            current.push_str(" | ");
        }
        current.push_str(&term);
    }
    if !current.is_empty() {
        expressions.push(current);
    }
    Ok(expressions)
}

/// Escape exact matchers independently of shell quoting.
fn escape(value: &str) -> String {
    value
        .replace('\\', "\\\\")
        .replace(')', "\\)")
        .replace(',', "\\,")
        .replace('/', "\\/")
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Overlapping terms must each count as hits in one discovery pass. Public
    /// execution requires a nextest process and only reports the final case set.
    #[test]
    fn overlapping_filters_select_each_name_once_and_require_every_term() {
        let filters = name_substrings(&["auth::".into(), "login".into(), "a.b".into()]);
        let queries = filters.queries().unwrap();
        assert_eq!(queries.len(), 1);
        let cases = queries[0].1;
        let names = ["auth::login", "auth::logout", "axb", "LOGIN"]
            .into_iter()
            .filter(|name| cases.matches("unit", name))
            .collect::<Vec<_>>();
        assert_eq!(names, ["auth::login", "auth::logout"]);
        let mut selected = BTreeMap::from([(
            "unit".into(),
            names.into_iter().map(String::from).collect(),
        )]);
        let error = filters.verify_matches(&selected).unwrap_err();
        assert!(matches!(
            error,
            AdapterError::Selection(message) if message == "no nextest cases match filter \"a.b\""
        ));
        assert!(cases.matches("integration", "a.b"));
        selected.insert("integration".into(), BTreeSet::from(["a.b".into()]));
        filters.verify_matches(&selected).unwrap();
    }

    /// Root package ownership must not narrow workspace controls or sibling dependencies.
    #[test]
    fn workspace_controls_widen_before_package_ownership() {
        let workspace = WorkspaceModel {
            root: "/repo".into(),
            package_scoped_nextest: true,
            packages: vec![super::super::workspace::Package {
                id: "root".into(),
                name: "root".into(),
                directory: "/repo".into(),
                targets: vec![],
            }],
        };
        for path in [
            "Cargo.toml",
            "Cargo.lock",
            "rust-toolchain",
            "rust-toolchain.toml",
            ".cargo/config.toml",
            ".config/nextest.toml",
            "clippy.toml",
        ] {
            let result = compile(
                &TestSelection {
                    ids: vec![],
                    affected: vec![path.into()],
                },
                &workspace,
                std::path::Path::new("/repo"),
            )
            .unwrap();
            assert_eq!(result.expressions, ["all()"]);
            assert!(result.widened.unwrap().contains(path));
        }
        let result = compile(
            &TestSelection {
                ids: vec![],
                affected: vec!["fixtures/input.txt".into()],
            },
            &workspace,
            std::path::Path::new("/repo"),
        )
        .unwrap();
        assert_eq!(result.expressions, ["rdeps(=root)"]);
    }

    #[test]
    fn compression_keeps_partial_siblings_exact() {
        let selected = BTreeSet::from([
            "checks::owner::first".into(),
            "checks::owner::second".into(),
            "checks::other::one".into(),
        ]);
        let mut available = selected.clone();
        available.insert("checks::other::two".into());
        assert_eq!(
            compress("unit", &selected, &available).unwrap(),
            "binary_id(=unit) & (test(=checks::other::one) | test(/^checks::owner::/))"
        );
    }

    /// Large complete selections compress while partial selections retain the execution limit.
    #[test]
    fn compression_uses_runtime_inventory_without_widening_partial_cases() {
        let available: BTreeSet<_> = (0..1000)
            .map(|index| format!("module::case_{index}"))
            .collect();
        let full = compress("package", &available, &available).unwrap();
        assert_eq!(full, "binary_id(=package)");
        assert!(combine([full.as_str()]).is_ok());
        let partial: BTreeSet<_> = available.iter().take(999).cloned().collect();
        let partial = compress("package", &partial, &available).unwrap();
        assert!(combine([partial.as_str()]).is_err());
        let requests = chunks(
            available
                .iter()
                .map(|name| format!("test(={})", escape(name))),
        )
        .unwrap();
        assert!(requests.len() > 1);
        assert!(requests.iter().all(|request| request.len() <= 8192));
        let stale = BTreeSet::from(["missing".into()]);
        assert!(compress("package", &stale, &available).is_err());
        assert!(combine(["x".repeat(FILTER_LIMIT - 2).as_str()]).is_ok());
        assert!(combine(["x".repeat(FILTER_LIMIT - 1).as_str()]).is_err());
        assert!(chunks(["x".repeat(FILTER_LIMIT + 1)]).is_err());
        assert!(chunks(Vec::new()).unwrap().is_empty());
    }
}
