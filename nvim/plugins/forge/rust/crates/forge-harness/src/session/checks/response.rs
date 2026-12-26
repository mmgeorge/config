use super::{CheckRun, CheckState, CommandCheck};
use crate::error::{Context, Result, ensure};
use forge_checks::OutputStream;
use forge_checks::adapter::TestItemId;
use forge_checks::request::{DetailCursor, DetailRequest, ResultCollection, ResultPageCursor};
use forge_checks::results::{CaseResult, Diagnostic, FormatFileResult, FormatOperation, Severity};
use forge_protocol::checks::{Operation, ProcessOutcome, Selector};
use serde::Serialize;

/// Report progress for every active run.
#[derive(Serialize)]
pub(super) struct ActiveRuns {
    pub(super) runs: Vec<Summary>,
}

/// Report progress and execution counts for one run.
#[derive(Serialize)]
pub(super) struct Summary {
    run_id: String,
    state: CheckState,
    completed: usize,
    total: usize,
    elapsed_ms: i64,
    exit_code: Option<i32>,
    latest_output: Option<String>,
    progress: Option<forge_checks::adapter_result::AdapterProgress>,
    error: Option<String>,
    executed: usize,
}

/// Describe one page of retained evidence or live output.
#[derive(Serialize)]
pub(super) struct Detail {
    run_id: String,
    state: CheckState,
    workspace: String,
    #[serde(flatten)]
    page: DetailPage,
}

#[derive(Serialize)]
#[serde(untagged)]
enum DetailPage {
    Running {
        message: &'static str,
    },
    Empty {
        command: (),
        next_cursor: (),
    },
    NoResults {
        results: [(); 0],
        counts: EmptyCounts,
        next_cursor: (),
    },
    Output {
        command: Box<CommandDetail>,
        stream: OutputStream,
        offset: u64,
        text: String,
        next_cursor: Option<DetailCursor>,
        #[serde(skip_serializing_if = "Option::is_none")]
        note: Option<String>,
    },
    Results(Box<ResultPage>),
}

#[derive(Serialize)]
struct EmptyCounts {}

#[derive(Serialize)]
struct CommandDetail {
    command_id: String,
    check_id: String,
    invocation: Option<Invocation>,
    directory: std::path::PathBuf,
    state: CheckState,
    exit_code: Option<i32>,
    error: Option<String>,
    elapsed_ms: Option<u64>,
    operation: Operation,
    select: Selector,
    #[serde(skip_serializing_if = "Option::is_none")]
    outcome: Option<ProcessOutcome>,
}

#[derive(Serialize)]
struct Invocation {
    program: String,
    args: Vec<String>,
}

#[derive(Serialize)]
struct ResultPage {
    command_id: String,
    command_state: CheckState,
    offset: usize,
    next_cursor: Option<DetailCursor>,
    preview_omitted_bytes: usize,
    error: Option<String>,
    protocol_error: Option<String>,
    #[serde(flatten)]
    category: Category,
    #[serde(flatten)]
    entries: Entries,
}

#[derive(Serialize)]
#[serde(tag = "category", rename_all = "snake_case")]
enum Category {
    Tests {
        truncated: std::collections::BTreeMap<Severity, usize>,
        output_truncated_bytes: u64,
        counts: TestCounts,
    },
    Diagnostics {
        truncated: std::collections::BTreeMap<Severity, usize>,
        truncated_bytes: u64,
        counts: BuildCounts,
    },
    Format {
        operation: FormatOperation,
        counts: FormatCounts,
    },
}

#[derive(Serialize)]
struct TestCounts {
    #[serde(flatten)]
    diagnostics: DiagnosticCounts,
    cases: usize,
    not_found: usize,
}

#[derive(Serialize)]
struct DiagnosticCounts {
    diagnostics: usize,
    retained_diagnostics: usize,
}

#[derive(Serialize)]
struct BuildCounts {
    #[serde(flatten)]
    diagnostics: DiagnosticCounts,
    artifacts: usize,
}

#[derive(Serialize)]
struct FormatCounts {
    files: usize,
}

#[derive(Serialize)]
#[serde(tag = "collection", rename_all = "snake_case")]
enum Entries {
    Cases {
        results: Vec<CaseResult>,
    },
    NotFound {
        not_found: Vec<TestItemId>,
    },
    Diagnostics {
        results: Vec<Diagnostic>,
    },
    Artifacts {
        artifacts: Vec<(String, Option<String>)>,
    },
    Files {
        results: Vec<FormatFileResult>,
    },
}

/// Resolve a cursor against the retained adapter result.
trait ResultPages: Sized + 'static {
    fn collections(result: &super::adapter::AdapterResult) -> &'static [Self];
    fn first(result: &super::adapter::AdapterResult) -> Self;
    fn count(self, result: &super::adapter::AdapterResult) -> Result<usize>;
    fn page(
        self,
        result: &super::adapter::AdapterResult,
        start: usize,
        end: usize,
    ) -> Result<Entries>;
}

impl ResultPages for ResultCollection {
    /// Get the ordered collections belonging to this command's category contract.
    fn collections(result: &super::adapter::AdapterResult) -> &'static [Self] {
        match result {
            super::adapter::AdapterResult::Tests(_) => {
                &[Self::Cases, Self::NotFound, Self::Diagnostics]
            }
            super::adapter::AdapterResult::Diagnostics(_) => &[Self::Diagnostics, Self::Artifacts],
            super::adapter::AdapterResult::Format(_) => &[Self::Files],
        }
    }

    /// Surface compiler failures directly when no tests or files were reported.
    fn first(result: &super::adapter::AdapterResult) -> Self {
        let collections = Self::collections(result);
        collections
            .iter()
            .copied()
            .find(|candidate| candidate.count(result).is_ok_and(|count| count > 0))
            .unwrap_or(collections[0])
    }

    /// Get a collection's length, rejecting a cursor from another result contract.
    fn count(self, result: &super::adapter::AdapterResult) -> Result<usize> {
        use super::adapter::AdapterResult;
        match (self, result) {
            (Self::Cases, AdapterResult::Tests(result)) => Ok(result.cases.len()),
            (Self::NotFound, AdapterResult::Tests(result)) => Ok(result.not_found.len()),
            (Self::Diagnostics, result) => Ok(result.diagnostics().len()),
            (Self::Artifacts, AdapterResult::Diagnostics(result)) => Ok(result.artifacts.len()),
            (Self::Files, AdapterResult::Format(result)) => Ok(result.files.len()),
            (
                Self::Cases | Self::NotFound,
                AdapterResult::Diagnostics(_) | AdapterResult::Format(_),
            )
            | (Self::Artifacts, AdapterResult::Tests(_) | AdapterResult::Format(_))
            | (Self::Files, AdapterResult::Tests(_) | AdapterResult::Diagnostics(_)) => {
                crate::error::bail!("result cursor collection does not belong to this command")
            }
        }
    }

    /// Serialize only the selected page instead of copying every retained result.
    fn page(
        self,
        result: &super::adapter::AdapterResult,
        start: usize,
        end: usize,
    ) -> Result<Entries> {
        use super::adapter::AdapterResult;
        match (self, result) {
            (Self::Cases, AdapterResult::Tests(result)) => Ok(Entries::Cases {
                results: result.cases[start..end].to_vec(),
            }),
            (Self::NotFound, AdapterResult::Tests(result)) => Ok(Entries::NotFound {
                not_found: result.not_found[start..end].to_vec(),
            }),
            (Self::Diagnostics, result) => Ok(Entries::Diagnostics {
                results: result.diagnostics()[start..end].to_vec(),
            }),
            (Self::Artifacts, AdapterResult::Diagnostics(result)) => Ok(Entries::Artifacts {
                artifacts: result.artifacts[start..end].to_vec(),
            }),
            (Self::Files, AdapterResult::Format(result)) => Ok(Entries::Files {
                results: result.files[start..end].to_vec(),
            }),
            (
                Self::Cases | Self::NotFound,
                AdapterResult::Diagnostics(_) | AdapterResult::Format(_),
            )
            | (Self::Artifacts, AdapterResult::Tests(_) | AdapterResult::Format(_))
            | (Self::Files, AdapterResult::Tests(_) | AdapterResult::Diagnostics(_)) => {
                crate::error::bail!("result cursor collection does not belong to this command")
            }
        }
    }
}

/// Summarize progress without retaining live command handles.
pub(super) fn summary(run: &CheckRun) -> Summary {
    let commands = &run.commands;
    let mut definition = std::collections::BTreeMap::new();
    for command in commands {
        let id = command.context.definition_id.as_str();
        let terminal = !matches!(command.state, CheckState::Pending | CheckState::Running);
        definition
            .entry(id)
            .and_modify(|complete| *complete &= terminal)
            .or_insert(terminal);
    }
    let latest = commands
        .iter()
        .rev()
        .filter(|command| command.started_at_ms.is_some() && !command.preview.trim().is_empty())
        .max_by_key(|command| {
            (
                command.state == CheckState::Running,
                command.completed_at_ms.or(command.started_at_ms),
            )
        });
    let latest_output = latest.and_then(|command| super::output::latest_line(&command.preview));
    let error = commands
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
            .unwrap_or_else(forge_exchange::checks::now_ms)
            .saturating_sub(run.execution_started_at_ms())
            .max(0)
    };
    Summary {
        run_id: run.id.clone(),
        state: run.state,
        completed: definition.values().filter(|complete| **complete).count(),
        total: definition.len(),
        elapsed_ms,
        exit_code: if commands.len() == 1 {
            commands[0].exit_code
        } else {
            None
        },
        latest_output,
        progress: commands
            .iter()
            .find(|command| command.state == CheckState::Running)
            .or_else(|| (commands.len() == 1).then(|| &commands[0]))
            .and_then(|command| command.adapter_progress.clone()),
        error,
        executed: commands
            .iter()
            .filter(|command| command.started_at_ms.is_some())
            .count(),
    }
}

/// Get the program and arguments of a command that runs without a shell.
fn invocation(command: &CommandCheck) -> Option<Invocation> {
    let invocation = command.context.invocation.as_ref()?;
    Some(Invocation {
        program: invocation.program.clone(),
        args: invocation.args.clone(),
    })
}

/// Read a page from the requested live log or retained adapter result.
pub(super) fn detail(run: &CheckRun, request: &DetailRequest) -> Result<Detail> {
    Ok(Detail {
        run_id: run.id.clone(),
        state: run.state,
        workspace: run.workspace.clone(),
        page: detail_page(run, request)?,
    })
}

/// Validate the request against the addressed command and cursor.
fn detail_page(run: &CheckRun, request: &DetailRequest) -> Result<DetailPage> {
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
        return Ok(DetailPage::Running {
            message: "Still running. Use check_status to wait.",
        });
    }
    let commands = &run.commands;
    if commands.is_empty() {
        ensure!(
            request.cursor.command_index == 0
                && request.cursor.offset == 0
                && request.cursor.result.is_none(),
            "invalid detail cursor"
        );
        return Ok(DetailPage::Empty {
            command: (),
            next_cursor: (),
        });
    }
    if request.results {
        return result_detail(run, &request.cursor);
    }
    let command = commands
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
    } else if request.case.is_none() && request.cursor.command_index + 1 < commands.len() {
        Some(DetailCursor {
            command_index: request.cursor.command_index + 1,
            offset: 0,
            result: None,
        })
    } else {
        None
    };
    let context = &command.context;
    // Bare empty text reads as output Harness lost, so a command whose requested log is empty
    // says it printed nothing, beside the exit status in `command`.
    let silent = !unavailable
        && request.case.is_none()
        && request.cursor.offset == 0
        && text.is_empty()
        && !more
        && command.started_at_ms.is_some();
    let note = if unavailable && !command.live_output.available() && command.started_at_ms.is_some()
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
    Ok(DetailPage::Output {
        command: Box::new(CommandDetail {
            command_id: command.id.clone(),
            check_id: context.definition_id.clone(),
            invocation: invocation(command),
            directory: std::path::Path::new(&run.workspace).join(&context.directory),
            state: command.state,
            exit_code: command.exit_code,
            error: command.error.clone(),
            elapsed_ms: command.elapsed_ms(forge_exchange::checks::now_ms()),
            operation: context.selection.operation,
            select: context.selection.select.clone(),
            outcome: context.outcome.clone(),
        }),
        stream: request.stream,
        offset: request.cursor.offset,
        text,
        next_cursor: next,
        note,
    })
}

/// Page one contract collection and bind continuation to its immutable run and command.
fn result_detail(run: &CheckRun, cursor: &DetailCursor) -> Result<DetailPage> {
    let commands = &run.commands;
    let (command_index, collection) = if let Some(identity) = &cursor.result {
        ensure!(
            identity.run_id == run.id,
            "result cursor belongs to another run"
        );
        let command = commands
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
        let Some(index) = commands.iter().position(|command| command.result.is_some()) else {
            return Ok(DetailPage::NoResults {
                results: [],
                counts: EmptyCounts {},
                next_cursor: (),
            });
        };
        let result = commands[index]
            .result
            .as_ref()
            .expect("selected structured result exists");
        (index, ResultCollection::first(result))
    };
    let command = &commands[command_index];
    let result = command
        .result
        .as_ref()
        .context("this command has no structured adapter results")?;
    let count = collection.count(result)?;
    let start = usize::try_from(cursor.offset).context("result cursor is too large")?;
    ensure!(start <= count, "result cursor exceeds result count");
    let end = start.saturating_add(100).min(count);

    // Advance across collections and commands without duplicating metadata collections.
    let next_page = if end < count {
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
                commands
                    .iter()
                    .enumerate()
                    .skip(command_index + 1)
                    .find_map(|(index, command)| {
                        command
                            .result
                            .as_ref()
                            .map(|result| (index, ResultCollection::first(result), 0))
                    })
            })
    };
    let next = next_page.map(|(index, collection, offset)| DetailCursor {
        command_index: index,
        offset: u64::try_from(offset).expect("result offset fits u64"),
        result: Some(ResultPageCursor {
            run_id: run.id.clone(),
            command_id: commands[index].id.clone(),
            collection,
        }),
    });
    let retained_diagnostics = result.diagnostics().len();
    let diagnostics = DiagnosticCounts {
        diagnostics: retained_diagnostics
            + result
                .truncated_diagnostics()
                .map(|(_, count)| count)
                .sum::<usize>(),
        retained_diagnostics,
    };
    let (category, mut error, mut protocol_error) = match result {
        super::adapter::AdapterResult::Tests(result) => (
            Category::Tests {
                truncated: result.truncated.clone(),
                output_truncated_bytes: result.output_truncated_bytes,
                counts: TestCounts {
                    diagnostics,
                    cases: result.cases.len(),
                    not_found: result.not_found.len(),
                },
            },
            result.error.clone(),
            result.protocol_error.clone(),
        ),
        super::adapter::AdapterResult::Diagnostics(result) => (
            Category::Diagnostics {
                truncated: result.truncated.clone(),
                truncated_bytes: result.truncated_bytes,
                counts: BuildCounts {
                    diagnostics,
                    artifacts: result.artifacts.len(),
                },
            },
            result.error.clone(),
            result.protocol_error.clone(),
        ),
        super::adapter::AdapterResult::Format(result) => (
            Category::Format {
                operation: result.operation,
                counts: FormatCounts {
                    files: result.files.len(),
                },
            },
            result.error.clone(),
            result.protocol_error.clone(),
        ),
    };
    let mut entries = collection.page(result, start, end)?;
    let mut preview = TextPreview {
        remaining: 64 * 1024,
        omitted: 0,
    };
    // Preserve the previous field order when several values compete for the preview budget.
    if let Entries::Artifacts { artifacts } = &mut entries {
        for (_, kind) in artifacts {
            preview.optional(kind);
        }
    }
    preview.optional(&mut error);
    preview.optional(&mut protocol_error);
    preview.bound(&mut entries);
    Ok(DetailPage::Results(Box::new(ResultPage {
        category,
        entries,
        error,
        protocol_error,
        command_id: command.id.clone(),
        command_state: command.state,
        offset: start,
        next_cursor: next,
        preview_omitted_bytes: preview.omitted,
    })))
}

/// Bound free-form result text while keeping identifiers and pagination coordinates intact.
struct TextPreview {
    remaining: usize,
    omitted: usize,
}

impl TextPreview {
    /// Trim text fields at UTF-8 boundaries and count bytes omitted from this response only.
    fn bound(&mut self, entries: &mut Entries) {
        match entries {
            Entries::Cases { results } => {
                for case in results {
                    for failure in &mut case.failures {
                        self.text(&mut failure.message);
                    }
                    if let Some(item) = &mut case.item {
                        self.text(&mut item.label);
                        self.optional(&mut item.name);
                    }
                }
            }
            Entries::Diagnostics { results } => {
                for diagnostic in results {
                    self.optional(&mut diagnostic.code);
                    self.omitted += forge_checks::results::SuggestedFix::retain_complete(
                        &mut diagnostic.fixes,
                        &mut self.remaining,
                    );
                    self.text(&mut diagnostic.message);
                    self.optional(&mut diagnostic.rendered);
                    self.optional(&mut diagnostic.source);
                    for related in &mut diagnostic.related {
                        self.text(&mut related.message);
                    }
                }
            }
            Entries::Files { .. } | Entries::NotFound { .. } | Entries::Artifacts { .. } => {}
        }
    }

    /// Charge optional text only when the adapter supplied it.
    fn optional(&mut self, text: &mut Option<String>) {
        if let Some(text) = text {
            self.text(text);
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
