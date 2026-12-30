//! Review and publish changes to the workspace check definitions.

use {
  super::{CHECK_CONFIG_PATH, ConfigSnapshot, ConfigureChecks},
  crate::error::{Context, Result, ensure},
  forge_checks::config::SavedChecks,
  std::{io::Write, path::Path, sync::atomic::{AtomicBool, Ordering}},
};

#[derive(Clone, Debug, serde::Serialize)]
struct CatalogDefinition {
  #[serde(flatten)]
  definition: super::Definition,
  ignore: bool,
}

#[derive(Clone, Debug, serde::Serialize)]
pub(crate) struct Catalog {
  pub(crate) configured: bool,
  pub(crate) revision: String,
  history: Vec<super::CheckRun>,
  active_run: Option<String>,
  task_id: Option<String>,
  #[serde(flatten)]
  configuration: CatalogConfiguration,
}

#[derive(Clone, Debug, serde::Serialize)]
#[serde(untagged)]
enum CatalogConfiguration {
  Ready {
    snapshot: ConfigSnapshot,
    definitions: Vec<CatalogDefinition>,
    error: (),
  },
  Invalid {
    snapshot: (),
    error: String,
  },
}

/// Combine saved configuration, task controls, and check history.
pub(super) fn catalog(
  workspace: &Path,
  ignored: &std::collections::BTreeSet<String>,
  history: Vec<super::CheckRun>,
  active_run: Option<String>,
  document: super::config::CheckDocument,
  task_id: Option<&str>,
) -> Catalog {
  let revision = document.source_revision.clone();
  let snapshot = super::explicit::definitions(&document).and_then(|definitions| {
    let mut snapshot = ConfigSnapshot::from_definitions(workspace, &definitions)?;
    snapshot.exclude_checks(ignored);
    let definitions = definitions
      .into_iter()
      .map(|definition| CatalogDefinition {
        ignore: ignored.contains(definition.name()),
        definition,
      })
      .collect();
    Ok((snapshot, definitions))
  });
  let configured = !document.checks.missing();
  let configuration = match snapshot {
    Ok((snapshot, definitions)) => CatalogConfiguration::Ready {
      snapshot,
      definitions,
      error: (),
    },
    Err(error) => CatalogConfiguration::Invalid {
      snapshot: (),
      error: format!("{error:#}"),
    },
  };
  Catalog {
    configured,
    revision,
    history,
    active_run,
    task_id: task_id.map(str::to_owned),
    configuration,
  }
}

pub(super) fn review(
  request: &ConfigureChecks,
  workspace: &Path,
  directory: &Path,
  ignored: &std::collections::BTreeSet<String>,
) -> Result<String> {
  let document = super::config::read_document_at(directory)?;
  ensure!(
    document.source_revision == request.expected_revision,
    "{CHECK_CONFIG_PATH} configuration changed since setup began"
  );
  let definitions = replacement(request, &document.checks, ignored)?;
  let before = read_toml_source(directory)?;
  let after = render_toml(&before, &document.checks, &definitions)?;
  let mut detail = String::from(
    "Approve these project check changes and managed helper updates. No checks will run.\n\n",
  );
  if directory != workspace.join(".forge") {
    detail.push_str(&format!("Shared configuration directory: `{}`\n", directory.display()));
  }
  detail.push_str("\n### Raw configuration diff\n");
  detail.push_str(&super::review::fenced(
    "raw-diff",
    &similar::TextDiff::from_lines(&before, &after)
      .unified_diff()
      .header(
        &format!("{CHECK_CONFIG_PATH} (current)"),
        &format!("{CHECK_CONFIG_PATH} (proposed)"),
      )
      .to_string(),
  ));
  if before == after {
    detail.push_str("Check definitions are unchanged.\n");
  }
  for helper in &request.helpers {
    let destination = super::config::helper_destination(directory, &helper.path)?;
    let previous = match std::fs::read(&destination) {
      Ok(source) => Some(source),
      Err(error) if error.kind() == std::io::ErrorKind::NotFound => None,
      Err(error) => return Err(error.into()),
    };
    ensure!(
      previous.as_ref().map(|source| crate::plan::digest(source)) == helper.expected_digest,
      "helper changed since setup began: {}",
      helper.path
    );
    let before = previous
      .as_deref()
      .map(std::str::from_utf8)
      .transpose()?
      .unwrap_or("");
    detail.push_str(&format!("\n### Helper: {:?}\n", helper.path));
    detail.push_str(&super::review::fenced(
      "diff",
      &similar::TextDiff::from_lines(before, &helper.source)
        .unified_diff()
        .header(&format!("{} (current)", helper.path), &format!("{} (proposed)", helper.path))
        .to_string(),
    ));
  }
  Ok(detail)
}

/// Preserve user-ignored entries when a model replaces the visible
/// definitions.
pub(super) fn replacement(
  request: &ConfigureChecks,
  original: &SavedChecks,
  ignored: &std::collections::BTreeSet<String>,
) -> Result<Vec<super::Definition>> {
  ensure!(
    request
      .config
      .iter()
      .all(|definition| !ignored.contains(definition.name())),
    "check name is reserved by an ignored definition"
  );
  let mut replacement = request.config.clone();
  for (index, entry) in original.entries()?.iter().enumerate() {
    if ignored.contains(entry.name()) {
      replacement.insert(index.min(replacement.len()), entry.clone());
    }
  }
  super::explicit::validate_definitions(&replacement)?;
  Ok(replacement)
}

/// Publish changed definitions and helpers together, and get the new definition
/// count.
pub(super) fn write_definitions(
  workspace: &Path,
  directory: &Path,
  expected_revision: &str,
  editing: Option<&AtomicBool>,
  task: Option<&crate::session::tasks::TaskCallbackPermit>,
  change: impl FnOnce(
    &SavedChecks,
  ) -> Result<(Vec<super::Definition>, Vec<forge_checks::request::CheckHelper>)>,
) -> Result<usize> {
  let validate_directory = || -> Result<()> {
    ensure!(
      super::config::checks_directory(workspace)? == directory,
      "check configuration directory changed or is not local to this editor"
    );
    Ok(())
  };
  validate_directory()?;
  let _config_lock = crate::workspace_lock::lock_check_config(directory)?;
  validate_directory()?;
  let destination = directory.join("checks.toml");
  let original = super::config::read_document_at(directory)?;
  ensure!(
    original.source_revision == expected_revision,
    "{CHECK_CONFIG_PATH} configuration changed since it was loaded"
  );
  let (definitions, captured_helpers) = change(&original.checks)?;
  let mut helpers = Vec::new();
  let mut helper_path = std::collections::BTreeSet::new();
  for helper in captured_helpers {
    let destination = super::config::helper_destination(directory, &helper.path)?;
    ensure!(
      helper_path.insert(destination.clone()),
      "duplicate helper path: {}",
      helper.path
    );
    let previous = match std::fs::read(&destination) {
      Ok(source) => Some(source),
      Err(error) if error.kind() == std::io::ErrorKind::NotFound => None,
      Err(error) => return Err(error.into()),
    };
    ensure!(
      previous.as_ref().map(|source| crate::plan::digest(source)) == helper.expected_digest,
      "helper changed since setup began: {}",
      helper.path
    );
    helpers.push((destination, previous, helper.source.into_bytes()));
  }
  let replacement =
    render_toml(&read_toml_source(directory)?, &original.checks, &definitions)?.into_bytes();
  ensure!(
    super::config::read_document_at(directory)? == original,
    "{CHECK_CONFIG_PATH} configuration changed during validation"
  );
  for (path, previous, _) in &helpers {
    super::config::reject_links(directory, path)?;
    ensure!(
      std::fs::read(path).ok().as_ref() == previous.as_ref(),
      "helper changed during validation"
    );
  }
  ensure!(
    editing.is_none_or(|permission| permission.load(Ordering::Acquire)),
    "Check editing was disabled before configuration publication"
  );
  let write_configuration = |written_helpers: &mut usize| {
    validate_directory()?;
    ensure!(
      editing.is_none_or(|permission| permission.load(Ordering::Acquire)),
      "Check editing was disabled before configuration publication"
    );
    ensure!(
      super::config::read_document_at(directory)? == original,
      "{CHECK_CONFIG_PATH} configuration changed before setup publication"
    );
    for (path, previous, _) in &helpers {
      super::config::reject_links(directory, path)?;
      ensure!(
        std::fs::read(path).ok().as_ref() == previous.as_ref(),
        "helper changed before setup publication"
      );
    }
    std::fs::create_dir_all(directory)?;
    let mut temporary = tempfile::NamedTempFile::new_in(directory)?;
    temporary.write_all(&replacement)?;
    for (path, _, source) in &helpers {
      validate_directory()?;
      super::config::reject_links(directory, path)?;
      std::fs::create_dir_all(path.parent().unwrap())?;
      std::fs::write(path, source)?;
      *written_helpers += 1;
    }
    validate_directory()?;
    ensure!(
      super::config::read_document_at(directory)? == original,
      "{CHECK_CONFIG_PATH} configuration changed before setup publication"
    );
    temporary
      .persist(&destination)
      .map_err(|error| error.error)?;
    Ok::<_, crate::error::HarnessError>(())
  };
  let save_configuration = || {
    let mut written_helpers = 0;
    let result = write_configuration(&mut written_helpers);
    if result.is_err() {
      for (path, previous, source) in &helpers[..written_helpers] {
        super::config::reject_links(directory, path)?;
        if std::fs::read(path).ok().as_ref() == Some(source) {
          if let Some(previous) = previous {
            std::fs::write(path, previous)?;
          }
          else {
            std::fs::remove_file(path)?;
          }
        }
      }
    }
    result
  };
  match task {
    Some(task) => task.while_current(save_configuration)?,
    None => save_configuration()?,
  }
  Ok(definitions.len())
}

fn read_toml_source(directory: &Path) -> Result<String> {
  let path = directory.join("checks.toml");
  super::config::reject_links(directory, &path)?;
  match std::fs::read_to_string(&path) {
    Ok(source) => Ok(source),
    Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(String::new()),
    Err(error) => Err(error).context(format!("read {}", path.display())),
  }
}

fn render_toml(
  source: &str,
  saved: &SavedChecks,
  definitions: &[super::Definition],
) -> Result<String> {
  use toml_edit::{Array, DocumentMut, Item, Value};
  if !source.is_empty() && matches!(saved, SavedChecks::List(entries) if entries == definitions) {
    return Ok(source.to_owned());
  }
  let mut document: DocumentMut = source
    .parse()
    .map_err(|error: toml_edit::TomlError| crate::HarnessError::Rejected(error.to_string()))?;
  let existing = document
    .remove("checks")
    .and_then(|item| item.into_array_of_tables().ok());
  document["checks"] = if definitions.is_empty() {
    Item::Value(Value::Array(Array::new()))
  }
  else {
    Item::ArrayOfTables(render_definitions(existing, saved.entries()?, definitions)?)
  };
  Ok(document.to_string())
}

fn render_definitions(
  existing: Option<toml_edit::ArrayOfTables>,
  saved: &[super::Definition],
  definitions: &[super::Definition],
) -> Result<toml_edit::ArrayOfTables> {
  use toml_edit::{ArrayOfTables, Item, visit_mut::VisitMut};
  let mut previous = existing.unwrap_or_default();
  let position = previous
    .get(0)
    .and_then(toml_edit::Table::position)
    .unwrap_or(isize::MAX);
  let mut replacement = ArrayOfTables::new();
  for definition in definitions {
    let index = previous
      .iter()
      .position(|entry| entry.get("name").and_then(Item::as_str) == Some(definition.name()));
    let mut entry = if let Some(index) = index {
      let mut table = previous.remove(index);
      if !saved.contains(definition) {
        let next = definition_table(definition)?;
        forge_history::config_file::reconcile(&mut table, &next);
      }
      table
    }
    else {
      definition_table(definition)?
    };
    DefinitionPosition(position).visit_table_mut(&mut entry);
    replacement.push(entry);
  }
  Ok(replacement)
}

fn definition_table(definition: &super::Definition) -> Result<toml_edit::Table> {
  toml_edit::ser::to_document(definition)
    .map(toml_edit::DocumentMut::into_table)
    .map_err(|error| crate::HarnessError::Rejected(error.to_string()))
}

struct DefinitionPosition(isize);

impl toml_edit::visit_mut::VisitMut for DefinitionPosition {
  fn visit_table_mut(&mut self, table: &mut toml_edit::Table) {
    table.set_position(self.0);
    toml_edit::visit_mut::visit_table_mut(self, table);
  }
}
