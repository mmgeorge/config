use anyhow::Result;
use forge_diff::syntax::{ConfigurationFormat, DeclarationContract};

/// Compare required declarations without imposing implementation bodies or layout.
pub(crate) fn compare(path: &str, expected: &str, source: &str) -> Result<Vec<String>> {
    if let Some(format) = ConfigurationFormat::for_path(path) {
        format
            .validate(path, source)
            .map_err(|error| anyhow::anyhow!("{error:?}"))?;
        let equal = match format {
            ConfigurationFormat::Json | ConfigurationFormat::Jsonc => {
                ConfigurationFormat::json_value(expected)
                    .map_err(|error| anyhow::anyhow!("{error:?}"))?
                    == ConfigurationFormat::json_value(source)
                        .map_err(|error| anyhow::anyhow!("{error:?}"))?
            }
            ConfigurationFormat::Toml => {
                toml::from_str::<toml::Value>(expected)? == toml::from_str::<toml::Value>(source)?
            }
            _ => expected.replace("\r\n", "\n").trim() == source.replace("\r\n", "\n").trim(),
        };
        return Ok(if equal {
            Vec::new()
        } else {
            vec![
                "configuration differs from the accepted plan revision (the diff shows the \
                 accepted values against the workspace). The change may come from this \
                 implementation, the user, another session, or a saved approval. Restore the \
                 accepted values, or capture the current file in an amendment if the change \
                 should stay"
                    .into(),
            ]
        });
    }
    let overview =
        super::analysis::overview(path, source)?;
    let expected =
        super::analysis::contract(path, expected)?;
    let actual = super::analysis::contract(path, &overview)?;
    Ok(expected.differences(&actual))
}

/// A file's visible contract also depends on manifests, module roots and missing candidates.
pub(super) struct Exposure {
    workspace: std::path::PathBuf,
    dependencies: std::collections::BTreeMap<String, Option<String>>,
    pub(super) contract: DeclarationContract,
}

pub(super) fn contract_from(
    workspace: &std::path::Path,
    path: &str,
    overview: &str,
    source_at: &impl Fn(&str) -> Result<Option<String>>,
) -> Result<std::sync::Arc<Exposure>> {
    super::analysis::exposure(path, overview, |previous| {
        if previous.workspace != workspace {
            return Ok(false);
        }
        for (dependency, expected) in &previous.dependencies {
            if source_at(dependency)? != *expected {
                return Ok(false);
            }
        }
        Ok(true)
    }, || {
        let mut contract = (*super::analysis::contract(path, overview)?).clone();
        let design = super::DeclarationDesign::scratch(std::collections::BTreeMap::from([(
            path.to_owned(), overview.to_owned(),
        )]))?;
        let dependencies = std::cell::RefCell::new(std::collections::BTreeMap::new());
        let exposed = crate::declaration::exposure::snapshot_symbols(workspace, &design, &|path| {
            let source = source_at(path)?;
            dependencies.borrow_mut().insert(path.to_owned(), source.clone());
            Ok(source)
        })?;
        let positions = exposed.into_iter()
            .filter(|(file, _, _)| file == path)
            .map(|(_, line, column)| (line, column))
            .collect();
        contract.retain_exposed(&positions);
        Ok(Exposure {
            workspace: workspace.into(),
            dependencies: dependencies.into_inner(),
            contract,
        })
    })
}

/// Compute the contract delta once. Both progress and review consume the same changes.
pub(super) struct ContractDelta {
    pub changes: Vec<forge_diff::syntax::ContractDifference>,
    pub internal: Vec<String>,
}

pub(super) fn delta(
    workspace: &std::path::Path,
    path: &str,
    expected: &str,
    overview: &str,
    source_at: &impl Fn(&str) -> Result<Option<String>>,
) -> Result<ContractDelta> {
    let planned = super::analysis::contract(path, expected)?;
    let exposure = contract_from(workspace, path, overview, source_at)?;
    let actual = &exposure.contract;
    let changes = planned.changes(actual);
    let internal = actual.declaration.iter()
        .filter(|(identity, declarations)| {
            declarations.iter().all(|item| !item.exposed)
                && planned.declaration.get(*identity).is_none_or(|items| items.len() < declarations.len())
        })
        .map(|(identity, _)| identity.clone())
        .collect();
    Ok(ContractDelta { changes, internal })
}

pub(crate) fn declaration_mismatch(
    path: &str,
    name: &str,
    expected: &str,
    observed: &str,
    finding: &str,
) -> Result<super::execution::DeclarationMismatch> {
    let mut patch = Vec::new();
    super::revision::write_file(path, path, Some(expected), Some(observed), &mut patch)?;
    Ok(super::execution::DeclarationMismatch {
        path: path.into(),
        name: name.into(),
        diff: String::from_utf8(patch)?,
        finding: format!("{path}: {finding}"),
    })
}
