use crate::session::planning::{
    PlanDocument, PlanMutationError, PlanValidationError, PlanViolation,
};
use crate::session::tools::ToolError;
use forge_tools::Expectation;
use forge_tools::{ControlToolArgumentError, ControlToolViolation};
use std::error::Error;
use std::fmt::Write as _;

/// Names the stage that rejected a control call, which selects the failure's opening line.
#[derive(Clone, Copy, Debug)]
enum ControlToolFailurePhase {
    ArgumentValidation,
    SemanticExecution,
    SubmissionValidation,
}

/// Render a failed control call as compiler-style text: one `location: error[code]: message`
/// line per problem, each shared correction once, and the retry instruction.
///
/// Only the model reads this text, so it carries no envelope fields the model already knows,
/// such as the tool name it called or the plan ID it supplied.
pub(crate) fn control_tool_failure_text(
    tool: &str,
    error: &(dyn Error + 'static),
    document: Option<&PlanDocument>,
    filesystem_authoring: bool,
) -> String {
    if let Some(timeout) =
        find_error::<crate::session::planning::resolution_deadline::ResolutionTimeout>(error)
    {
        return format!("plan_submit: error[harness_plan_resolution_timeout]: {timeout}");
    }
    let mut mutation_expectation = None;
    let (phase, mut violation) = if let Some(argument_error) =
        find_error::<ControlToolArgumentError>(error)
    {
        (
            ControlToolFailurePhase::ArgumentValidation,
            argument_error.violation.clone(),
        )
    } else if let Some(mutation_error) = find_error::<PlanMutationError>(error) {
        mutation_expectation = Some(&mutation_error.expected_shape);
        (
            failure_phase(tool),
            vec![ControlToolViolation {
                path: mutation_error.path.clone(),
                code: mutation_error.code.clone(),
                message: mutation_error.message.clone(),
                expected_shape: None,
                hint: Some(mutation_error.hint.clone()),
            }],
        )
    } else if let Some(validation_error) = find_error::<PlanValidationError>(error) {
        (
            failure_phase(tool),
            validation_error
                .violation
                .iter()
                .map(plan_violation)
                .collect(),
        )
    } else if let Some(validation_error) =
        find_error::<crate::declaration::DeclarationValidationError>(error)
    {
        (
            failure_phase(tool),
            validation_error
                .diagnostic
                .iter()
                .map(|diagnostic| ControlToolViolation {
                    path: format!(
                        "{}:{}:{}",
                        diagnostic.path,
                        diagnostic.line,
                        diagnostic.column + 1
                    ),
                    code: diagnostic.kind.code().into(),
                    message: if diagnostic.reference.is_empty() {
                        diagnostic.reason.clone()
                    } else {
                        format!("`{}`: {}", diagnostic.reference, diagnostic.reason)
                    },
                    expected_shape: None,
                    hint: Some(diagnostic.kind.hint().into()),
                })
                .collect(),
        )
    } else if let Some(question_error) = find_error::<crate::session::QuestionEventError>(error) {
        (
            failure_phase(tool),
            vec![ControlToolViolation {
                path: "<question>".into(),
                code: question_error.code().into(),
                message: question_error.to_string(),
                expected_shape: None,
                hint: None,
            }],
        )
    } else if let Some(wait_error) =
        find_error::<crate::session::questions::QuestionWaitError>(error)
    {
        (
            failure_phase(tool),
            vec![ControlToolViolation {
                path: "<question_wait>".into(),
                code: wait_error.code().into(),
                message: wait_error.to_string(),
                expected_shape: None,
                hint: None,
            }],
        )
    } else if let Some((requested, active)) = plan_id_mismatch(error) {
        (
            failure_phase(tool),
            vec![ControlToolViolation {
                path: "plan_id".into(),
                code: "plan_id_mismatch".into(),
                message: format!("requested plan {requested} does not match active plan {active}"),
                expected_shape: None,
                hint: Some(format!("Use plan_id {active}, which plan_status reports.")),
            }],
        )
    } else {
        let message = error_message(error);
        (
            failure_phase(tool),
            vec![ControlToolViolation {
                path: "request".to_owned(),
                code: semantic_violation_code(&message).to_owned(),
                message,
                expected_shape: None,
                hint: None,
            }],
        )
    };
    let filesystem_planning = tool == "plan_submit" && filesystem_authoring;
    if filesystem_planning {
        for item in &mut violation {
            if let Some(Expectation::AllowedFields(fields)) = &mut item.expected_shape {
                fields.retain(|field| {
                    !matches!(
                        field.as_str(),
                        "expected_version"
                            | "authoring_snapshot"
                            | "resolution_remaining"
                            | "reason"
                    )
                });
            }
            if let Some(artifact) = item.path.strip_prefix("plan:") {
                item.path = format!("docs/{artifact}");
            } else if let Some(design) = document.and_then(|plan| plan.design.as_ref())
                && design
                    .proposed_source
                    .keys()
                    .any(|path| item.path == *path || item.path.starts_with(&format!("{path}:")))
            {
                item.path = format!("files/{}", item.path);
            }
        }
    }
    let active_version = if filesystem_planning {
        None
    } else {
        document.map(|plan| plan.version)
    };
    let code_hint = hoist_code_hints(&mut violation);
    let errors = match violation.len() {
        1 => "1 error".to_owned(),
        count => format!("{count} errors"),
    };
    let mut text = match (phase, active_version) {
        (ControlToolFailurePhase::ArgumentValidation, _) => {
            format!("{tool} rejected its arguments with {errors}:\n")
        }
        (ControlToolFailurePhase::SubmissionValidation, Some(version)) => {
            format!("{tool} rejected version {version} with {errors}:\n")
        }
        _ => format!("{tool} failed with {errors}:\n"),
    };
    for item in &violation {
        let _ = writeln!(
            text,
            "{}: error[{}]: {}",
            item.path, item.code, item.message
        );
        if let Some(hint) = &item.hint {
            let _ = writeln!(text, "  hint: {hint}");
        }
        let expected = item
            .expected_shape
            .as_ref()
            .map(crate::codec::to_string)
            .or_else(|| mutation_expectation.map(crate::codec::to_string));
        if let Some(Ok(shape)) = expected {
            let _ = writeln!(text, "  expected: {shape}");
        }
    }
    if !code_hint.is_empty() {
        text.push('\n');
        for (code, hint) in &code_hint {
            let _ = writeln!(text, "{code}: {hint}");
        }
    }
    let retry = match tool {
        // A patch is atomic, so saying so keeps the agent from patching text that a failed chunk
        // never wrote.
        "plan_edit" | "harness_plan_edit" => active_version.map(|version| {
            format!("No changes were applied. Fix them and retry with expected_version {version}.")
        }),
        "plan_submit" if filesystem_planning => Some("Fix the reported files in the planning directory, then call plan_submit with the plan ID. No expected version is required.".into()),
        "plan_submit" => Some("Fix them and call plan_submit again.".into()),
        _ => None,
    };
    if let Some(retry) = retry {
        text.push('\n');
        text.push_str(&retry);
        text.push('\n');
    }
    text
}

/// Move hints shared by every violation of a code to one entry per code, so a rejection with many
/// violations of one kind does not repeat the same correction text for each of them.
fn hoist_code_hints(
    violation: &mut [ControlToolViolation],
) -> std::collections::BTreeMap<String, String> {
    let mut code_hint = std::collections::BTreeMap::<String, Option<String>>::new();
    for item in violation.iter() {
        let Some(hint) = &item.hint else { continue };
        code_hint
            .entry(item.code.clone())
            .and_modify(|shared| {
                if shared.as_ref() != Some(hint) {
                    *shared = None;
                }
            })
            .or_insert_with(|| Some(hint.clone()));
    }
    let code_hint = code_hint
        .into_iter()
        .filter_map(|(code, hint)| hint.map(|hint| (code, hint)))
        .collect::<std::collections::BTreeMap<_, _>>();
    for item in violation.iter_mut() {
        if code_hint.contains_key(&item.code) {
            item.hint = None;
        }
    }
    code_hint
}

/// Locate a typed cause through tool and domain context wrappers.
fn find_error<'a, T: Error + 'static>(mut error: &'a (dyn Error + 'static)) -> Option<&'a T> {
    loop {
        if let Some(found) = error.downcast_ref::<T>() {
            return Some(found);
        }
        error = error.source()?;
    }
}

/// Locate an identity rejection even when an operation adds context.
fn plan_id_mismatch<'a>(mut error: &'a (dyn Error + 'static)) -> Option<(&'a str, &'a str)> {
    loop {
        if let Some(ToolError::PlanIdMismatch { requested, active }) =
            error.downcast_ref::<ToolError>()
        {
            return Some((requested, active));
        }
        error = error.source()?;
    }
}

/// Render all diagnostic context without discarding the underlying error.
fn error_message(mut error: &(dyn Error + 'static)) -> String {
    let mut messages = Vec::new();
    loop {
        let message = error.to_string();
        if messages.last() != Some(&message) {
            messages.push(message);
        }
        let Some(source) = error.source() else {
            break;
        };
        error = source;
    }
    messages.join(": ")
}

fn failure_phase(tool: &str) -> ControlToolFailurePhase {
    if tool == "plan_submit" {
        ControlToolFailurePhase::SubmissionValidation
    } else {
        ControlToolFailurePhase::SemanticExecution
    }
}

fn plan_violation(violation: &PlanViolation) -> ControlToolViolation {
    ControlToolViolation {
        path: violation.path.clone(),
        code: plan_violation_code(&violation.message).to_owned(),
        message: violation.message.clone(),
        expected_shape: None,
        hint: None,
    }
}

fn plan_violation_code(message: &str) -> &'static str {
    if message.contains("callable") && message.contains("does not exist") {
        "unknown_rust_callable"
    } else if message.contains("only returns a value and does not describe work") {
        "return_only_expansion"
    } else if message.contains("must contain at least one edge or branch") {
        "incomplete_flow_edge"
    } else if message.contains("does not exist") || message.contains("not found") {
        "unknown_reference"
    } else {
        "plan_invariant_violation"
    }
}

fn semantic_code(message: &str) -> &'static str {
    if message.contains("version conflict")
        || (message.contains("version") && message.contains("active version"))
    {
        "stale_version"
    } else if message.contains("plan id") && message.contains("active") {
        "wrong_plan_id"
    } else if message.contains("multiple operations") {
        "duplicate_target"
    } else if message.contains("already exists") {
        "target_conflict"
    } else if message.contains("not found") {
        "missing_target"
    } else {
        "semantic_execution_failed"
    }
}

fn semantic_violation_code(message: &str) -> &'static str {
    match semantic_code(message) {
        "stale_version" => "expected_version_mismatch",
        "wrong_plan_id" => "plan_id_mismatch",
        "duplicate_target" => "duplicate_target",
        "target_conflict" => "target_already_exists",
        "missing_target" => "missing_target",
        _ => "execution_error",
    }
}
