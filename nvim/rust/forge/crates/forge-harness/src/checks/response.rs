use super::{CheckRun, CheckState, CommandCheck};
use crate::session::ShellCommand;
use anyhow::{Context, Result, ensure};
use forge_checks::OutputStream;
use forge_checks::request::{DetailCursor, DetailRequest, ResultCollection, ResultPageCursor};
use serde_json::{Value, json};

/// Resolve a cursor against the retained adapter result.
trait ResultPages: Sized + 'static {
    fn collections(result: &super::adapter::AdapterResult) -> &'static [Self];
    fn count(self, result: &super::adapter::AdapterResult) -> Result<usize>;
    fn page(
        self,
        result: &super::adapter::AdapterResult,
        start: usize,
        end: usize,
    ) -> Result<Value>;
    fn field(self) -> &'static str;
}

impl ResultPages for ResultCollection {
    /// Get the ordered collections belonging to this command's category contract.
    fn collections(result: &super::adapter::AdapterResult) -> &'static [Self] {
        match result {
            super::adapter::AdapterResult::Tests(_) => &[Self::Cases, Self::NotFound],
            super::adapter::AdapterResult::Diagnostics(_) => {
                &[Self::Diagnostics, Self::Targets, Self::Artifacts]
            }
            super::adapter::AdapterResult::Format(_) => &[Self::Files],
        }
    }

    /// Get a collection's length, rejecting a cursor from another result contract.
    fn count(self, result: &super::adapter::AdapterResult) -> Result<usize> {
        use super::adapter::AdapterResult;
        match (self, result) {
            (Self::Cases, AdapterResult::Tests(result)) => Ok(result.cases.len()),
            (Self::NotFound, AdapterResult::Tests(result)) => Ok(result.not_found.len()),
            (Self::Diagnostics, AdapterResult::Diagnostics(result)) => Ok(result.diagnostics.len()),
            (Self::Targets, AdapterResult::Diagnostics(result)) => Ok(result.targets.len()),
            (Self::Artifacts, AdapterResult::Diagnostics(result)) => Ok(result.artifacts.len()),
            (Self::Files, AdapterResult::Format(result)) => Ok(result.files.len()),
            (
                Self::Cases | Self::NotFound,
                AdapterResult::Diagnostics(_) | AdapterResult::Format(_),
            )
            | (
                Self::Diagnostics | Self::Targets | Self::Artifacts,
                AdapterResult::Tests(_) | AdapterResult::Format(_),
            )
            | (Self::Files, AdapterResult::Tests(_) | AdapterResult::Diagnostics(_)) => {
                anyhow::bail!("result cursor collection does not belong to this command")
            }
        }
    }

    /// Serialize only the selected page instead of copying every retained result.
    fn page(
        self,
        result: &super::adapter::AdapterResult,
        start: usize,
        end: usize,
    ) -> Result<Value> {
        use super::adapter::AdapterResult;
        match (self, result) {
            (Self::Cases, AdapterResult::Tests(result)) => {
                Ok(serde_json::to_value(&result.cases[start..end])?)
            }
            (Self::NotFound, AdapterResult::Tests(result)) => {
                Ok(serde_json::to_value(&result.not_found[start..end])?)
            }
            (Self::Diagnostics, AdapterResult::Diagnostics(result)) => {
                Ok(serde_json::to_value(&result.diagnostics[start..end])?)
            }
            (Self::Targets, AdapterResult::Diagnostics(result)) => {
                Ok(serde_json::to_value(&result.targets[start..end])?)
            }
            (Self::Artifacts, AdapterResult::Diagnostics(result)) => {
                Ok(serde_json::to_value(&result.artifacts[start..end])?)
            }
            (Self::Files, AdapterResult::Format(result)) => {
                Ok(serde_json::to_value(&result.files[start..end])?)
            }
            (
                Self::Cases | Self::NotFound,
                AdapterResult::Diagnostics(_) | AdapterResult::Format(_),
            )
            | (
                Self::Diagnostics | Self::Targets | Self::Artifacts,
                AdapterResult::Tests(_) | AdapterResult::Format(_),
            )
            | (Self::Files, AdapterResult::Tests(_) | AdapterResult::Diagnostics(_)) => {
                anyhow::bail!("result cursor collection does not belong to this command")
            }
        }
    }

    /// Get the response field used for entries in this collection.
    fn field(self) -> &'static str {
        match self {
            Self::Cases | Self::Diagnostics | Self::Files => "results",
            Self::NotFound => "not_found",
            Self::Targets => "targets",
            Self::Artifacts => "artifacts",
        }
    }
}

pub(super) fn summary(run: &CheckRun) -> Value {
    let selected: Vec<_> = run
        .commands
        .iter()
        .filter(|command| command.selected)
        .collect();
    let mut definition = std::collections::BTreeMap::new();
    for command in &selected {
        let id = command
            .context
            .as_ref()
            .map_or(command.id.as_str(), |context| &context.definition_id);
        let terminal = !matches!(command.state, CheckState::Pending | CheckState::Running);
        definition
            .entry(id)
            .and_modify(|complete| *complete &= terminal)
            .or_insert(terminal);
    }
    let latest = selected
        .iter()
        .rev()
        .filter(|command| {
            (command.started_at_ms.is_some() || command.reused_from.is_some())
                && !command.preview.trim().is_empty()
        })
        .max_by_key(|command| {
            (
                command.state == CheckState::Running,
                command.completed_at_ms.or(command.started_at_ms),
            )
        });
    let latest_output = latest.and_then(|command| super::output::latest_line(&command.preview));
    let error = selected
        .iter()
        .filter(|command| !matches!(command.state, CheckState::Passed | CheckState::Skipped))
        .find_map(|command| command.error.as_deref())
        .or_else(|| {
            run.lifecycle
                .iter()
                .rev()
                .find(|event| matches!(event.kind, super::CheckEventKind::ExecutionError))
                .map(|event| event.text.as_str())
        })
        .map(str::to_owned);
    let elapsed_ms = if run.state == CheckState::Pending {
        0
    } else {
        run.completed_at_ms
            .unwrap_or_else(super::supervisor::now_ms)
            .saturating_sub(run.execution_started_at_ms())
            .max(0)
    };
    json!({
        "run_id":run.id,
        "state":run.state,
        "completed":definition.values().filter(|complete| **complete).count(),
        "total":definition.len(),
        "elapsed_ms":elapsed_ms,
        "exit_code":if selected.len() == 1 { selected[0].exit_code } else { None },
        "latest_output":latest_output,
        "progress":selected.iter().find(|command| command.state == CheckState::Running).or_else(|| (selected.len() == 1).then(|| &selected[0])).and_then(|command| command.adapter_progress.as_ref()),
        "error":error,
        "executed":selected.iter().filter(|command| command.started_at_ms.is_some() && command.reused_from.is_none()).count(),
        "reused":selected.iter().filter(|command| command.reused_from.is_some()).count()
    })
}

fn invocation(run: &CheckRun, command: &CommandCheck) -> Result<Value> {
    let context = command.context.as_ref();
    if let Some(id) = context.map(|context| &context.definition_id)
        && let Some(definition) = run.context.as_ref().and_then(|context| {
            context
                .snapshot
                .config
                .definitions
                .iter()
                .find(|definition| &definition.id == id)
        })
        && let super::CheckRunner::Adapter(super::adapter::AdapterConfig::Script(options)) =
            &definition.runner
    {
        return Ok(json!({"program":options.command[0],"args":options.command[1..]}));
    }
    let operation = context.and_then(|context| context.operation.as_ref());
    if let Some(invocation) = context.and_then(|context| context.invocation.as_ref())
        && operation.is_some_and(|operation| operation.args.is_some())
    {
        return Ok(json!({"program":invocation.program,"args":invocation.args}));
    }
    let Some(executable) = run.executable.as_ref() else {
        return Ok(Value::Null);
    };
    let process = run.shell.command(executable, &command.command, false)?;
    let process = process.as_std();
    Ok(json!({
        "program":process.get_program().to_string_lossy(),
        "args":process.get_args().map(|argument| argument.to_string_lossy()).collect::<Vec<_>>()
    }))
}

pub(super) fn detail(run: &CheckRun, request: &DetailRequest) -> Result<Value> {
    ensure!(
        request.run_id == run.id,
        "detail request does not match this run"
    );
    ensure!(
        !(request.results && request.case.is_some()),
        "choose results or case output, not both"
    );
    ensure!(
        request.results || request.cursor.result.is_none(),
        "result cursor requires results:true"
    );
    if request.results && matches!(run.state, CheckState::Pending | CheckState::Running) {
        return Ok(json!({
            "run_id":run.id,"state":run.state,
            "message":"Still running. Use check_status to wait."
        }));
    }
    let selected: Vec<_> = run
        .commands
        .iter()
        .filter(|command| command.selected)
        .collect();
    if selected.is_empty() {
        ensure!(
            request.cursor.command_index == 0
                && request.cursor.offset == 0
                && request.cursor.result.is_none(),
            "invalid detail cursor"
        );
        return Ok(json!({"run_id":run.id,"state":run.state,"command":null,"next_cursor":null}));
    }
    if request.results {
        return result_detail(run, &selected, &request.cursor);
    }
    let command = selected
        .get(request.cursor.command_index)
        .context("invalid detail command index")?;
    let case_output = request
        .case
        .as_ref()
        .map(|id| {
            command
                .result
                .as_ref()
                .and_then(super::adapter::AdapterResult::tests)
                .and_then(|results| results.cases.iter().find(|case| &case.id == id))
                .context("unknown test case")
        })
        .transpose()?;
    let read_page = |bytes: &[u8]| -> Result<(String, u64, bool)> {
        let start = usize::try_from(request.cursor.offset)?;
        ensure!(start <= bytes.len(), "detail cursor exceeds log length");
        let mut end = start.saturating_add(16_384).min(bytes.len());
        while end < bytes.len() && bytes[end] & 0b1100_0000 == 0b1000_0000 && end - start < 16_387 {
            end += 1;
        }
        let text = String::from_utf8_lossy(&bytes[start..end]).into_owned();
        Ok((text, end as u64, end < bytes.len()))
    };
    let page = match case_output {
        Some(case) => case.output().map(|output| read_page(output.as_bytes())),
        None => command.live_output.read(request.stream, read_page),
    };
    let unavailable = page.is_none();
    let (text, offset, more) = match page {
        Some(page) => page?,
        None => {
            ensure!(request.cursor.offset == 0, "log output is unavailable");
            (String::new(), 0, false)
        }
    };
    let next = if more {
        Some(DetailCursor {
            command_index: request.cursor.command_index,
            offset,
            result: None,
        })
    } else if request.case.is_none() && request.cursor.command_index + 1 < selected.len() {
        Some(DetailCursor {
            command_index: request.cursor.command_index + 1,
            offset: 0,
            result: None,
        })
    } else {
        None
    };
    let context = command.context.as_ref();
    // Bare empty text reads as output Harness lost, so a command whose requested log is empty
    // says it printed nothing, beside the exit status in `command`.
    let silent = !unavailable
        && request.case.is_none()
        && request.cursor.offset == 0
        && text.is_empty()
        && !more
        && (command.started_at_ms.is_some() || command.reused_from.is_some());
    let note = if unavailable
        && !command.live_output.available()
        && (command.started_at_ms.is_some() || command.reused_from.is_some())
    {
        Some("Raw output is available only from the live run.".to_owned())
    } else {
        silent.then(|| {
            super::model::printed_nothing(match request.stream {
                OutputStream::Stdout => "standard output",
                OutputStream::Stderr => "standard error",
                OutputStream::Combined => "standard output or standard error",
            })
        })
    };
    let mut page = json!({
        "run_id":run.id,"state":run.state,
        "command":{
            "command_id":command.id,
            "check_id":context.map(|context| &context.definition_id),
            "invocation":invocation(run, command)?,
            "directory":std::path::Path::new(&run.workspace).join(context.map_or(".", |context| context.directory.as_str())),
            "inputs":context.and_then(|context| context.invocation.as_ref()).map(|invocation| &invocation.inputs),
            "state":command.state,"exit_code":command.exit_code,"error":command.error,
            "elapsed_ms":command.elapsed_ms(super::supervisor::now_ms()),
            "reused_from":command.reused_from
        },
        "stream":request.stream,"offset":request.cursor.offset,"text":text,"next_cursor":next
    });
    if let Some(super::CheckSelection::Explicit { invocation }) =
        context.map(|context| &context.selection)
    {
        page["command"]["operation"] = json!(invocation.operation);
        page["command"]["select"] = json!(invocation.select);
    }
    if let Some(outcome) = context.and_then(|context| context.outcome.as_ref()) {
        page["command"]["outcome"] = json!(outcome);
    }
    if let Some(note) = note {
        page["note"] = Value::String(note);
    }
    Ok(page)
}

/// Page one contract collection and bind continuation to its immutable run and command.
fn result_detail(
    run: &CheckRun,
    selected: &[&CommandCheck],
    cursor: &DetailCursor,
) -> Result<Value> {
    let (command_index, collection) = if let Some(identity) = &cursor.result {
        ensure!(
            identity.run_id == run.id,
            "result cursor belongs to another run"
        );
        let command = selected
            .get(cursor.command_index)
            .context("invalid detail command index")?;
        ensure!(
            identity.command_id == command.id,
            "result cursor belongs to another command"
        );
        (cursor.command_index, identity.collection)
    } else {
        ensure!(
            cursor.command_index == 0 && cursor.offset == 0,
            "result continuation requires the returned cursor"
        );
        let Some(index) = selected.iter().position(|command| command.result.is_some()) else {
            return Ok(
                json!({"run_id":run.id,"state":run.state,"results":[],"counts":{},"next_cursor":null}),
            );
        };
        let result = selected[index]
            .result
            .as_ref()
            .expect("selected structured result exists");
        (index, ResultCollection::collections(result)[0])
    };
    let command = selected[command_index];
    let result = command
        .result
        .as_ref()
        .context("this command has no structured adapter results")?;
    let count = collection.count(result)?;
    let start = usize::try_from(cursor.offset).context("result cursor is too large")?;
    ensure!(start <= count, "result cursor exceeds result count");
    let end = start.saturating_add(100).min(count);

    // Advance across collections and commands without duplicating metadata collections.
    let continuation = if end < count {
        Some((command_index, collection, end))
    } else {
        let collections = ResultCollection::collections(result);
        let index = collections
            .iter()
            .position(|candidate| *candidate == collection)
            .expect("validated collection belongs to result");
        let next_collection = collections[index + 1..]
            .iter()
            .copied()
            .find(|candidate| candidate.count(result).is_ok_and(|count| count > 0));
        next_collection
            .map(|collection| (command_index, collection, 0))
            .or_else(|| {
                selected
                    .iter()
                    .enumerate()
                    .skip(command_index + 1)
                    .find_map(|(index, command)| {
                        command
                            .result
                            .as_ref()
                            .map(|result| (index, ResultCollection::collections(result)[0], 0))
                    })
            })
    };
    let next = continuation.map(|(index, collection, offset)| DetailCursor {
        command_index: index,
        offset: u64::try_from(offset).expect("result offset fits u64"),
        result: Some(ResultPageCursor {
            run_id: run.id.clone(),
            command_id: selected[index].id.clone(),
            collection,
        }),
    });
    let mut details = match result {
        super::adapter::AdapterResult::Tests(result) => json!({
            "category":"tests","widened":result.widened,"error":result.error,"protocol_error":result.protocol_error,
            "output_truncated_bytes":result.output_truncated_bytes,
            "counts":{"cases":result.cases.len(),"not_found":result.not_found.len()}
        }),
        super::adapter::AdapterResult::Diagnostics(result) => json!({
            "category":"diagnostics","widened":result.widened,"error":result.error,"protocol_error":result.protocol_error,
            "truncated":result.truncated,"truncated_bytes":result.truncated_bytes,
            "counts":{"diagnostics":result.diagnostics.len() + result.truncated.values().sum::<usize>(),"retained_diagnostics":result.diagnostics.len(),"targets":result.targets.len(),"artifacts":result.artifacts.len()}
        }),
        super::adapter::AdapterResult::Format(result) => json!({
            "category":"format","operation":result.operation,"widened":result.widened,"error":result.error,"protocol_error":result.protocol_error,
            "truncated_bytes":result.truncated_bytes,"counts":{"files":result.files.len()}
        }),
    };
    details[collection.field()] = collection.page(result, start, end)?;
    details["collection"] = json!(collection);
    details["run_id"] = json!(run.id);
    details["state"] = json!(run.state);
    details["command_state"] = json!(command.state);
    details["command_id"] = json!(command.id);
    details["offset"] = json!(start);
    details["next_cursor"] = json!(next);

    // Limit human text at the response boundary without altering retained results or identity.
    let mut preview = TextPreview {
        remaining: 64 * 1024,
        omitted: 0,
    };
    preview.bound(&mut details);
    details["preview_omitted_bytes"] = json!(preview.omitted);
    Ok(details)
}

/// Bound free-form result text while keeping identifiers and pagination coordinates intact.
struct TextPreview {
    remaining: usize,
    omitted: usize,
}

impl TextPreview {
    /// Trim text fields at UTF-8 boundaries and count bytes omitted from this response only.
    fn bound(&mut self, value: &mut Value) {
        match value {
            Value::Object(fields) => {
                for (key, value) in fields {
                    if matches!(
                        key.as_str(),
                        "message"
                            | "rendered"
                            | "diff"
                            | "replacement"
                            | "widened"
                            | "error"
                            | "protocol_error"
                            | "label"
                            | "name"
                            | "code"
                            | "source"
                    ) && let Value::String(text) = value
                    {
                        self.text(text);
                    } else if key == "artifacts"
                        && let Value::Array(artifacts) = value
                    {
                        for artifact in artifacts {
                            if let Some(Value::String(kind)) = artifact.get_mut(1) {
                                self.text(kind);
                            }
                        }
                    } else {
                        self.bound(value);
                    }
                }
            }
            Value::Array(values) => {
                for value in values {
                    self.bound(value);
                }
            }
            Value::String(_) | Value::Number(_) | Value::Bool(_) | Value::Null => {}
        }
    }

    /// Preserve UTF-8 and account for omitted bytes independently of stored truncation.
    fn text(&mut self, text: &mut String) {
        let mut end = text.len().min(self.remaining);
        while !text.is_char_boundary(end) {
            end -= 1;
        }
        self.omitted += text.len() - end;
        self.remaining -= end;
        text.truncate(end);
    }
}
