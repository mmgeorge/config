use crate::ControlToolDefinition;
use crate::schema::{integer, strict_object_input_schema, string_schema};

pub const CANCEL: &str = "check_cancel";
pub const DEFINITION_DETAILS: &str = "check_definition_details";
pub const DEFINITION_EDIT: &str = "check_definition_edit";
pub const DEFINITION_LIST: &str = "check_definition_list";
pub const DETAIL: &str = "check_detail";
pub const LIST: &str = "check_list";
pub const RUN: &str = "check_run";
pub const STATUS: &str = "check_status";

/// List the checks tools in presentation order.
pub(crate) fn definitions() -> Vec<ControlToolDefinition> {
    vec![
        definition_list(),
        definition_details(),
        definition_edit(),
        run(),
        status(),
        list(),
        detail(),
        cancel(),
    ]
}

/// Identify a tool owned by the checks family.
pub fn is_tool(name: &str) -> bool {
    [
        DEFINITION_LIST,
        DEFINITION_DETAILS,
        DEFINITION_EDIT,
        RUN,
        STATUS,
        LIST,
        DETAIL,
        CANCEL,
    ]
    .contains(&name)
}

/// Describe the check_cancel tool and its accepted inputs.
fn cancel() -> ControlToolDefinition {
    ControlToolDefinition {
        name: CANCEL,
        description: "Cancel a queued or running check identified by check_run or check_list. Supply run_id, for example \
                {run_id:\"run-123\"}. Get cancellation_requested:true, which acknowledges the request rather than \
                completed process cleanup. Preserves recorded output and does not disable the check definition. \
                Use check_status to wait for the terminal state and check_detail afterward for logs. Unknown or \
                inactive run IDs report errors.",
        input_schema: strict_object_input_schema(vec![("run_id", string_schema())], &["run_id"])
            .into_schema(),
    }
}

/// Describe the check_definition_details tool and its accepted inputs.
fn definition_details() -> ControlToolDefinition {
    ControlToolDefinition {
        name: DEFINITION_DETAILS,
        description: "Inspect one named check's argv templates or builtin identity, working directory, \
                supported operations, selector fields, and what its filter string matches without launching it. \
                Pass workspace to inspect another workspace's definition.",
        input_schema: schemars::schema_for!(forge_checks::request::DefinitionDetails),
    }
}

/// Describe the check_definition_edit tool and its accepted inputs.
fn definition_edit() -> ControlToolDefinition {
    ControlToolDefinition {
        name: DEFINITION_EDIT,
        description: "Publish saved check definitions and managed helper changes when check editing is enabled. Read \
                check_definition_list for expected_revision and check_definition_details for definitions to \
                preserve, then supply the complete config list and optional captured helpers. Each definition \
                declares exactly one command or builtin. Get the new revision, changed check/helper names, and \
                checks_executed:false. Ask requires review, Allow skips it, and Deny blocks publication. Does not run commands or \
                validate helper syntax. Use check_run separately for execution.",
        input_schema: schemars::schema_for!(forge_checks::request::ConfigureChecks),
    }
}

/// Describe the check_definition_list tool and its accepted inputs.
fn definition_list() -> ControlToolDefinition {
    ControlToolDefinition {
        name: DEFINITION_LIST,
        description: "List saved checks, their categories, and the operations and selectors each supports. \
                Does not run commands or list test cases. Use check_definition_details with a listed check name \
                for argv templates and directory, or check_run to execute an invocation. Pass workspace to \
                list another workspace's checks.",
        input_schema: schemars::schema_for!(forge_checks::request::DefinitionList),
    }
}

/// Describe the check_detail tool and its accepted inputs.
fn detail() -> ControlToolDefinition {
    ControlToolDefinition {
        name: DETAIL,
        description: "Inspect a check's structured results and captured output. Supply run_id from check_run, \
                optional stream (combined by default, stdout, or stderr), and optional cursor, for example \
                {run_id:\"run-123\",stream:\"stderr\"}. Get exact executable/argv, working directory, resolved \
                inputs, exit status, timing, reuse provenance, and a log page. Use results:true for paged test \
                cases, diagnostics, targets, artifacts, or format files, or case:\"item ID\" for one test case's output. \
                Result pages name their collection, include whole-result counts, and bound free-form text to 64 KiB \
                with preview_omitted_bytes. Follow next_cursor unchanged with the same run_id, results, case, and stream \
                until null. Result cursors are bound to their run and command. Structured results become available after the check finishes. Reopened runs retain structured \
                results. Unknown IDs and invalid cursors report errors. Use check_definition_details with check_id instead for saved \
                configuration.",
        input_schema: schemars::schema_for!(forge_checks::request::DetailRequest),
    }
}

/// Describe the check_list tool and its accepted inputs.
fn list() -> ControlToolDefinition {
    ControlToolDefinition {
        name: LIST,
        description: "Find queued and running check jobs in this session. Call with no arguments. Get runs containing \
                the same compact summaries as check_status, including each run_id and latest nonempty output \
                line. An empty runs array means the session has no queued or running checks. Omits completed \
                history and saved definitions, and never starts or waits for work. Use check_status with a \
                returned run_id to wait, check_cancel to stop it, or check_definition_list to discover saved \
                checks.",
        input_schema: strict_object_input_schema(vec![], &[]).into_schema(),
    }
}

/// Describe the check_run tool and its accepted inputs.
fn run() -> ControlToolDefinition {
    ControlToolDefinition {
        name: RUN,
        description: "Start one saved check with one operation and one selector. Discover supported \
                combinations with check_definition_list. When advertised, batch names with \
                select:{type:\"filter\",filters:[\"first\",\"second\"]} or files with \
                select:{type:\"file\",paths:[\"a.rs\",\"b.rs\"]}. Use one field per selector. Before filtering, \
                consult check_definition_list or check_definition_details for this check's filter description. \
                What a filter matches varies by check. Never assume it matches names, paths, or regex. \
                Use select:{type:\"case\",ids:[...]} for one or more exact IDs when advertised. For example, \
                {check:\"rust-format\",operation:\"check\",select:{type:\"file\",path:\"src/lib.rs\"}}. \
                Selector paths are relative to the selected workspace. Pass workspace to target another \
                workspace in ordinary chat. Cross-workspace execution requires write authorization and is \
                reviewed in Ask mode. Forge rejects unsupported scopes without widening. \
                Repeating the same workspace, check, operation and selector in this session cancels \
                the queued or running original. Returns run_id and, on replacement, superseded_run_id. \
                Harness sends check_result after the check finishes and its processes are collected. Reserved for the main agent. \
                Children must not call check_run because child check execution is unsupported.",
        input_schema: schemars::schema_for!(forge_checks::request::RunToolRequest),
    }
}

/// Describe the check_status tool and its accepted inputs.
fn status() -> ControlToolDefinition {
    ControlToolDefinition {
        name: STATUS,
        description: "Inspect or wait for a run identified by check_run or check_list when status is explicitly needed, \
                recovering a missing result, or confirming cancellation. Harness sends check_result when the check finishes. \
                Do not poll routinely. Supply run_id and optional wait_ms \
                from 0 to 60000, default 0, for example {run_id:\"run-123\",wait_ms:60000}. Waiting ends when the check finishes or the requested wait expires without cancelling execution. Get compact state, exit code, \
                progress, elapsed time, latest nonempty output line, failure reason, and executed/reused counts, \
                without logs or configuration snapshots. Use check_detail after the check finishes for exact invocation \
                and full paginated logs, or check_cancel to request cancellation.",
        input_schema: strict_object_input_schema(
            vec![
                ("run_id", string_schema()),
                ("wait_ms", integer(Some(0), Some(60000), None)),
            ],
            &["run_id"],
        )
        .into_schema(),
    }
}
