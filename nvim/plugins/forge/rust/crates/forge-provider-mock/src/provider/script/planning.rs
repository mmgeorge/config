use super::*;

/// Draft and submit one plan through the host plan tools when an unscripted Plan turn carries a
/// declaration design.
///
/// Harness renders the canonical design as a JSON block in the planning instructions or, on a
/// continuation, in the turn input. The overview replacement names that document's version so
/// every revision changes content; the mock then adds one declaration file and submits the
/// version those edits produce. Turns without plan tools or a readable design keep the plain
/// response.
pub(super) fn planning_steps(request: &PromptRequest, prompt: &str) -> Vec<TestPromptStep> {
    if request
        .tools
        .iter()
        .any(|tool| tool.name == "plan_capture_file")
    {
        return directory_planning_steps(request, prompt);
    }
    let has_plan_tools = ["plan_edit", "plan_submit"]
        .iter()
        .all(|name| request.tools.iter().any(|tool| tool.name == *name));
    if request.execution != ExecutionMode::Planning || !has_plan_tools {
        return Vec::new();
    }
    // A revision keeps the original design in its instructions and renders the current design in
    // its input, so the newer version names the document the edits must revise.
    let instructions = request.user_message_block();
    let Some(declaration) = [
        declaration_identity(&instructions),
        declaration_identity(prompt),
    ]
    .into_iter()
    .flatten()
    .max_by_key(|identity| identity.version) else {
        return Vec::new();
    };
    let objective = declaration.request.trim();
    let objective = if objective.is_empty() {
        "Implement the requested change."
    } else {
        objective
    };
    let overview = format!(
        "# Implement the requested change\n\n## Objective\n{objective}\n\n## Background\n\
         The mock provider drafted this overview from declaration version {}.\n\n## Design\n\
         Apply the requested behavior at its owning boundary.\n\n## Verification\n\
         - Confirm the requested interface behaves as designed.\n",
        declaration.version
    );
    let overview_patch = format!(
        "*** Begin Patch\n*** Add File: plan:overview.md\n{}\n*** End Patch",
        overview
            .lines()
            .map(|line| format!("+{line}"))
            .collect::<Vec<_>>()
            .join("\n")
    );
    let mut steps = vec![
        TestPromptStep::tool(
            "plan_edit",
            PlanEdit {
                plan_id: &declaration.plan_id,
                expected_version: declaration.version,
                patch: &overview_patch,
            },
        )
        .expect("plan edit serializes"),
    ];
    let mut submitted_version = declaration.version + 1;
    // A revision already declares the mock file, and adding it again would reject the edit.
    if !declaration.declares_mock_file {
        steps.push(
            TestPromptStep::tool(
                "plan_edit",
                PlanEdit {
                    plan_id: &declaration.plan_id,
                    expected_version: submitted_version,
                    patch: MOCK_DECLARATION_PATCH,
                },
            )
            .expect("plan edit serializes"),
        );
        submitted_version += 1;
    }
    steps.push(
        TestPromptStep::tool(
            "plan_submit",
            PlanSubmission {
                plan_id: &declaration.plan_id,
                expected_version: Some(submitted_version),
            },
        )
        .expect("plan submission serializes"),
    );
    steps
}

/// Draft through normal files using the directory and plan identity supplied by the host.
fn directory_planning_steps(request: &PromptRequest, prompt: &str) -> Vec<TestPromptStep> {
    let Some(directory) = request
        .configuration
        .access
        .effective_write_roots
        .as_ref()
        .and_then(|roots| roots.first())
    else {
        return Vec::new();
    };
    // The typed task names the plan when it changed this turn; otherwise the planning
    // directory, whose last component is the plan ID, identifies it.
    let plan_id = request
        .context
        .task
        .as_ref()
        .and_then(forge_provider_api::forge::Task::plan_id)
        .map(str::to_owned)
        .or_else(|| {
            std::path::Path::new(directory)
                .file_name()
                .map(|name| name.to_string_lossy().into_owned())
        });
    let _ = prompt;
    let Some(plan_id) = plan_id else {
        return Vec::new();
    };
    let plan_id = plan_id.as_str();
    let overview = format!(
        "# Implement the requested change\n\n## Objective\nImplement the requested behavior.\n\n## Background\nThe mock provider prepared this design for submission {}.\n\n## Design\nApply the behavior at its owning boundary.\n\n## Manual checks\n- Confirm the requested interface behaves as designed.\n",
        request.submission_id.as_str(),
    );
    vec![
        TestPromptStep::FileWrite {
            path: std::path::Path::new(directory).join("docs/overview.md").to_string_lossy().into_owned(),
            text: overview,
        },
        TestPromptStep::FileWrite {
            path: std::path::Path::new(directory).join(format!("files/{MOCK_DECLARATION_PATH}")).to_string_lossy().into_owned(),
            text: "/// Apply the requested behavior.\npub fn requested_change();\nAlgorithm\n  return none\n".into(),
        },
        TestPromptStep::tool("plan_submit", PlanSubmission {plan_id,expected_version:None}).expect("plan submission serializes"),
    ]
}

/// Workspace-relative declaration file that the mock planner adds.
const MOCK_DECLARATION_PATH: &str = "src/change.rs";

/// Declaration file the mock planner proposes: one new public callable with the Algorithm that
/// Harness requires of every added callable.
const MOCK_DECLARATION_PATCH: &str = "*** Begin Patch\n*** Add File: src/change.rs\n\
    +/// Apply the requested behavior.\n+pub fn requested_change();\n+Algorithm\n+  return none\n\
    *** End Patch";

#[derive(serde::Serialize)]
struct PlanEdit<'a> {
    plan_id: &'a str,
    expected_version: u64,
    patch: &'a str,
}

#[derive(serde::Serialize)]
struct PlanSubmission<'a> {
    plan_id: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    expected_version: Option<u64>,
}

#[derive(serde::Deserialize)]
struct Declaration {
    plan_id: String,
    version: u64,
    request: Option<String>,
    declaration_files: Option<DeclarationFiles>,
}

#[derive(serde::Deserialize)]
struct DeclarationFiles {
    #[serde(default)]
    paths: Vec<String>,
}

/// Identity of the declaration design a planning turn must revise.
struct DeclarationIdentity {
    plan_id: String,
    version: u64,
    request: String,
    /// The design already declares [`MOCK_DECLARATION_PATH`].
    declares_mock_file: bool,
}

/// Read the first fenced JSON block that names a plan and its version.
fn declaration_identity(text: &str) -> Option<DeclarationIdentity> {
    let mut remaining = text;
    while let Some(offset) = remaining.find("```json\n") {
        let json_start = offset + "```json\n".len();
        let json_end = json_start + remaining[json_start..].find("\n```")?;
        if let Ok(document) = serde_json::from_str::<Declaration>(&remaining[json_start..json_end])
        {
            return Some(DeclarationIdentity {
                plan_id: document.plan_id,
                version: document.version,
                request: document.request.unwrap_or_default(),
                declares_mock_file: document.declaration_files.is_some_and(|files| {
                    files.paths.iter().any(|path| path == MOCK_DECLARATION_PATH)
                }),
            });
        }
        remaining = &remaining[json_end + "\n```".len()..];
    }
    None
}
