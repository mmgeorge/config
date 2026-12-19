---Commands and observations for a running session.
local bind = require("forge.rpc.bind")
local M = {}

---@alias ForgeActiveEmpty {}
---@alias ForgeActiveId {id:string}
---@alias ForgeActiveOperation {operation_id?:string}
---@class ForgeActiveModel
---@field model? string
---@field effort? string
---@field context_window? string
---@field service_tier? ForgeSessionRpcTier
---@alias ForgeActiveDraft {text:string, attachments:ForgeAttachmentSelection[]}
---@alias ForgeActiveAgentSource "root"|"model"|"user"
---@alias ForgeActiveAgentMessage {id:string, ordinal:integer, message:string, delivery:string, task_id?:string, outcome:string, attached_task_id?:string, created_at_ms:integer}

---@class ForgeActiveAgent
---@field id string
---@field session_id string
---@field provider_thread_id? string
---@field definition string
---@field nickname? string
---@field task_name string
---@field task_path string
---@field source ForgeActiveAgentSource
---@field selection? {profile:string, instructions:string, builtin?:string, provider:string, forked?:boolean, model:string, reasoning_effort:string, context_window?:string, service_tier:ForgeSessionRpcTier, access:ForgeSessionRpcAccess}
---@field inbox ForgeActiveAgentMessage[]
---@field state "starting"|"ready"|"closing"|"closed"
---@field created_at_ms integer
---@field updated_at_ms integer

---@class ForgeActiveAgentTask
---@field id string
---@field session_id string
---@field agent_id string
---@field operation_id string
---@field ordinal integer
---@field source ForgeActiveAgentSource
---@field parent_exchange_id? string
---@field message string
---@field state string
---@field final_response? string
---@field error? string
---@field parent_reported boolean
---@field created_at_ms integer
---@field last_activity_at_ms? integer
---@field completed_at_ms? integer
---@field cancelled_by? string

---@alias ForgeActiveAdmission {agent:ForgeActiveAgent, task:ForgeActiveAgentTask}
---@alias ForgeActiveFollowup {operation_id?:string, target:string, message:string, selection?:ForgeActiveModel, attachments?:ForgeAttachmentSelection[]}
---@alias ForgeActiveStart {operation_id?:string, text:string, profile?:string, access?:"read"|"write", selection?:ForgeActiveModel, attachments?:ForgeAttachmentSelection[]}
---@alias ForgeActiveMessage {operation_id?:string, target:string, message:string, attachments?:ForgeAttachmentSelection[]}
---@alias ForgeActiveInterrupt {operation_id?:string, target:string, task_id?:string}
---@alias ForgeActiveInterruption {target:{agent_id:string, task_id?:string}, result:{Ok?:nil, Err?:string}}
---@alias ForgeActiveInterrupted {interrupted:boolean, targets:ForgeActiveInterruption[]}
---@alias ForgeActiveProvider {provider:string}
---@alias ForgeActiveApproval {approval_id:string, answer_list:ForgeApprovalAnswer[]}
---@alias ForgeActiveResolved {resolved:boolean, approval:ForgeApprovalRequest}

---@alias ForgeActiveQuestionTarget {owner:"interaction"|"plan"|"plan_review", id:string, set_id:string, revision:integer}
---@alias ForgeActiveAnswer {kind:"selected", option_id:string, feedback?:string}|{kind:"other", text:string}
---@alias ForgeActiveQuestionContent {revision:integer, header:string, question:string, options:ForgeQuestionReplyOption[]}
---@alias ForgeActiveDiscussion {id:string, kind:"clarification"|"reply"|"answer"|"correction", text:string, reply_to?:string}

---@class ForgeActiveQuestion
---@field id string
---@field exchange_id string
---@field task_id? string
---@field phase? string
---@field requirement "optional"|"required"
---@field delivery "message"|"tool_result"
---@field content ForgeActiveQuestionContent
---@field previous ForgeActiveQuestionContent[]
---@field resolution {kind:"pending"|"answered"|"dismissed"|"withdrawn"|"retired", answer?:ForgeActiveAnswer, message_id?:string, reason?:string}
---@field discussion ForgeActiveDiscussion[]

---@class ForgeQuestionSnapshot
---@field revision integer
---@field questions ForgeActiveQuestion[]

---@alias ForgeActiveQuestionAction
---| {kind:"answer", answer:ForgeActiveAnswer}
---| {kind:"dismiss"|"withdraw", reason?:string}
---| {kind:"clarify"|"reply"|"correct", text:string, message_id?:string}
---| {kind:"revise", draft:{header:string, question:string, requirement?:"optional"|"required", options?:ForgeQuestionReplyOption[]}}
---@alias ForgeActiveQuestionCommand {operation_id:string, question_id:string, revision:integer, action:ForgeActiveQuestionAction, attachments?:ForgeAttachmentSelection[]}
---@alias ForgeActivePlanAnswer {kind:"selected"|"other"|"skipped", option?:string, feedback?:string, text?:string}
---@alias ForgeActiveQuestionRequest
---| {command:ForgeActiveQuestionCommand}
---| {operation_id:string, target:ForgeActiveQuestionTarget, question_id:string, response?:ForgeActivePlanAnswer, answer_order?:[string, integer], attachments?:ForgeAttachmentSelection[]}
---@alias ForgeActiveAnswerBatch {operation_id:string, answers:{question_id:string, revision:integer, action:{kind:"answer"|"dismiss", answer?:ForgeActiveAnswer}, attachments?:ForgeAttachmentSelection[]}[]}
---@alias ForgeActiveContinue {operation_id?:string, target?:ForgeActiveQuestionTarget, message?:string, completed_turn?:integer}
---@alias ForgeActiveElicitation {owner:string, plan_id?:string, exchange_id?:string, elicitation:{id:string, revision:integer, questions:ForgeActiveQuestionContent[]}}
---@alias ForgeActiveQuestionResult ForgeQuestionSnapshot|{operation_id:string, active_elicitation:ForgeActiveElicitation}

---@alias ForgeActivePurpose
---| {kind:"user"|"compact"|"workflow_continuation"|"question_continuation"|"task_entry"|"task_continuation"}
---| {kind:"check_result", exchange_id:string, run_id:string}
---| {kind:"child_results", exchange_id:string}
---| {kind:"clarification", target:ForgeActiveQuestionTarget}
---| {kind:"question", reply:ForgeQuestionReply, content_revision?:integer, question_id:string, task_id?:string, message_kind:string, additional_replies?:ForgeQuestionReply[]}

---@class ForgeActiveInputMessage
---@field id string
---@field revision integer
---@field text string
---@field attachments ForgeAttachmentSelection[]
---@field config? ForgeActiveModel
---@field intent "auto"|"queue"
---@field authored? ForgeActiveDraft
---@field delivery "queued"|"delivering"|"accepted"|"failed"
---@field route? "turn"|"steering"
---@field reservation? string
---@field submission_id? string
---@field error? string
---@field purpose ForgeActivePurpose

---@class ForgeInputSnapshot
---@field revision integer
---@field messages ForgeActiveInputMessage[]
---@field suspended boolean
---@field control_revision integer
---@field control_operation_id? string

---@class ForgeInputUpdate
---@field snapshot? ForgeInputSnapshot
---@field operation_id? string
---@field revision integer
---@field upsert ForgeActiveInputMessage[]
---@field removed string[]
---@field suspended boolean
---@field control_revision integer
---@field error? string
---@field error_code? string
---@field prepend boolean
---@field retracted? string

---@alias ForgeActiveTimeoutChange {operation_id?:string, approval_timeout?:ForgeInputTimeout, tool_timeout?:ForgeInputTimeout}
---@alias ForgeActiveTimeouts {approval_timeout:ForgeInputTimeout, tool_timeout:ForgeInputTimeout}
---@alias ForgeActiveRecorded {recorded:boolean}
---@alias ForgeActiveSubmitted {input_id:string, accepted:boolean}

---@alias ForgeStatusChangeSource {workspace:string, base:string, checkout?:string, path:string, fingerprint:string, discussion_session_id?:string, snapshot?:ForgeStatusAnchorSnapshot}
---@alias ForgeActiveStatusDiff {location:string, excerpt:string[], quote?:string, thread:{request:string, replies:string[]}[], source?:ForgeStatusChangeSource}
---@alias ForgeActiveSubmissionTarget
---| {owner:"conversation"}
---| {owner:"status_diff", action:"request_changes", context:ForgeActiveStatusDiff}
---| {owner:"question", question_id:string, revision:integer}
---| {owner:"interaction"|"plan"|"plan_review"|"plan_acceptance", id:string, set_id:string, revision:integer, question_id:string}

---@class ForgeActivePrompt: ForgeActiveModel
---@field text string
---@field attachments? ForgeAttachmentSelection[]
---@field queued? boolean
---@field intent? "auto"|"queue"
---@field input_id? string
---@field operation_id? string
---@field config? ForgeActiveModel
---@field submission? {document?:string, token:integer}
---@field target? ForgeActiveSubmissionTarget

---@alias ForgeActiveCheckDelete {check_id:string, expected_revision:string}
---@alias ForgeActiveCheckIgnore {check_id:string, expected_revision:string, ignore:boolean}
---@alias ForgeActiveCheckEditing {operation_id?:string, enabled:boolean}
---@alias ForgeActiveEditing {check_editing:boolean}
---@alias ForgeActiveCheckOverrides {operation_id?:string, enabled:table<string,boolean>, auto?:table<string,boolean>, scopes:table<string,"all"|"paths"|"tests">}
---@alias ForgeActiveCheckSnapshot {digest:string, config:{version:integer, definitions:ForgeCheckDefinition[]}, helper_digest:table<string,string>, explicit?:ForgeCheckDefinition[]}
---@alias ForgeActiveConfiguredChecks {configured:boolean, revision:string, snapshot:ForgeActiveCheckSnapshot, overrides:ForgeActiveCheckOverrides, task_id?:string}
---@alias ForgeActiveCheckStatus {run_id:string, wait_ms?:integer, wait_for_completion?:boolean}
---@alias ForgeActiveCheckCommand {id:string, command:string, state:string, selected:boolean, started_at_ms?:integer, completed_at_ms?:integer, error?:string, exit_code?:integer, output_bytes:integer}
---@alias ForgeActiveCheckRun {id:string, revision:integer, state:string, started_at_ms:integer, completed_at_ms?:integer, workspace:string, shell:string, environment_digest:string, commands:ForgeActiveCheckCommand[]}
---@alias ForgeActiveTiming "after_queue"|"between_work"
---@alias ForgeActiveApprovalMode "ask"|"deny"|"allow"
---@alias ForgeActivePermissionChange {kind:"toggle_read_scope"|"toggle_write_enabled"|"enable_workspace_writes"|"toggle_write_scope"|"toggle_yolo"}|{kind:"set_approval", mode:ForgeActiveApprovalMode}
---@alias ForgeActivePermission {operation_id?:string, action?:"permission", change:ForgeActivePermissionChange}

---@class ForgeActiveConfiguration: ForgeActiveModel
---@field operation_id? string
---@field access? ForgeSessionRpcAccess
---@field approval_mode? ForgeActiveApprovalMode
---@field shell? "system"|"nushell"
---@field auto_compaction? boolean
---@field check_timing? ForgeActiveTiming
---@field automatic_checks? boolean
---@field approval_timeout? ForgeInputTimeout
---@field tool_timeout? ForgeInputTimeout
---@field subagent_tools? boolean
---@field subagent_limit? integer
---@field lsp_tools? boolean
---@field session_tools? boolean
---@field status_thoughts? boolean
---@field show_token_usage? boolean
---@field show_context_growth? boolean
---@field show_transcript_guides? boolean
---@field show_exchange_timestamps? boolean
---@field show_sticky_prompt? boolean
---@field plan_executor_enabled? boolean
---@field plan_executor_model? string
---@field plan_executor_effort? string
---@field plan_compact? boolean
---@field settings_revision? integer
---@field ask_model? ForgeAskModel
---@field setting_fields? string[]

---@class ForgeActiveSnapshot: ForgeSessionRpcSnapshot
---@field activity ForgeHarnessActivity
---@field questions ForgeQuestionSnapshot
---@field check_timing ForgeActiveTiming
---@field active_elicitation? ForgeActiveElicitation
---@field approval ForgeApprovalRequest[]
---@field retired_task_notices? string[]
---@field status string

---@alias ForgeActiveAnnotation {start_line:integer, end_line:integer, body:string, attachments?:ForgeAttachmentSelection[], thread_context?:string}
---@alias ForgeActiveAccept {operation_id?:string, plan_id?:string, digest?:string, saved_source_digest?:string, approval_mode?:ForgeActiveApprovalMode, plan_executor?:ForgeActiveModel, plan_compact?:boolean, comment?:string, attachments?:ForgeAttachmentSelection[], annotations?:ForgeActiveAnnotation[]}
---@alias ForgeActiveCancelPlan {operation_id?:string, plan_id:string, digest?:string}
---@alias ForgeActiveChanges {operation_id:string, review:ForgeDocumentInput, draft_source_digest:string, draft_annotation:ForgeActiveAnnotation[]}
---@alias ForgeActiveCheckInvocation {check:string, operation:"check"|"fix"|"run", select:{type:"all"|"file"|"case"|"package"|"filter", path?:string, ids?:string[], name?:string, filter?:string, package?:string}}
---@alias ForgeActiveUpdateChecks {operation_id?:string, plan_id:string, digest?:string, expected_version:integer, invocations:ForgeActiveCheckInvocation[]}
---@alias ForgeActiveRenameEntity {operation_id?:string, plan_id:string, digest?:string, expected_version:integer, symbol:string, name:string}
---@alias ForgeActiveDeleteTests {operation_id?:string, plan_id:string, digest?:string, expected_version:integer, tests:{file:string, name:string}[]}
---@alias ForgeActiveEdited {plan:ForgeSessionRpcPlan, review_reload_required:boolean}
---@alias ForgeActiveFreshness {plan_id:string, digest:string}
---@alias ForgeActivePaths {paths:string[]}
---@alias ForgeActiveGoal {operation_id?:string, text:string}
---@alias ForgeActiveLookup {operation_id:string}
---@alias ForgeActiveCommandState "queued"|"active"|"completed"|"failed"|"outcome_unknown"
---@alias ForgeActiveCancellation {disposition:"no_work"|"stopped"|"cancelled"|"retracted", exchange?:string}
---@alias ForgeActiveInputRevision {id:string, revision:integer}
---@alias ForgeActiveInputChange
---| {change:"submitted"|"retry_eligible", input:ForgeActiveInputRevision}
---| {change:"delivery_reconciled"|"removed", input:string}
---| {change:"delivery_resumed"}
---| {change:"edit_begun", input:ForgeActiveInputRevision, edit:string}
---| {change:"edited", inputs:({result:"updated", input:ForgeActiveInputRevision}|{result:"removed", input:string})[]}
---| {change:"edit_cancelled", edit:string}
---@alias ForgeActiveDisposition {disposition:"committed", resume_failed?:boolean}
---@alias ForgeActiveConfigurationOutcome
---| {configuration:"settings"|"execution_policy", disposition:ForgeActiveDisposition, ask_model?:ForgeAskModel}
---| {configuration:"check_editing"|"tui_test", enabled:boolean}
---| {configuration:"check_preferences", check_timing:ForgeActiveTiming, automatic_checks:boolean, checks_deferred:boolean}
---| {configuration:"check_overrides", overrides:ForgeActiveCheckOverrides, check_configuration:ForgeActiveCheckSnapshot, scope:{scope:"conversation"|"task", task?:{id:string, revision:string}}}
---| {configuration:"input_timeouts", approval_timeout:ForgeInputTimeout, tool_timeout:ForgeInputTimeout}
---@alias ForgeActiveAgentOutcome
---| {outcome:"admitted", result:ForgeActiveAdmission}
---| {outcome:"message", result:{agent_id:string, message:ForgeActiveAgentMessage}}
---| {outcome:"interrupted", result:{targets:ForgeActiveInterruption[]}}
---@alias ForgeActiveTaskDisposition "plan_edited"|"plan_changes_requested"|"resumed"|"plan_cancelled"|"continuation_reserved"|"workflow_awaiting_input"|"continued"|"execution_updated"|"awaiting_input"|"attached"|"started"|"scheduled"|"paused"|"cleared"|"unchanged"
---@alias ForgeActiveTaskOutcome {disposition:ForgeActiveTaskDisposition, task?:string|{id:string, revision:string}, input?:string, plan?:string|ForgeSessionRpcPlan, source?:{id:string, session_id:string, document_version:integer, model_revision:integer, user_revision:integer, state:ForgeSessionRpcPlanState}}
---@alias ForgeActiveOutcome
---| {outcome:"cancelled", result:ForgeActiveCancellation}
---| {outcome:"input", result:{queue_revision:integer, change:ForgeActiveInputChange}}
---| {outcome:"configured", result:ForgeActiveConfigurationOutcome}
---| {outcome:"compacted", result:{compaction:string, disposition:ForgeActiveDisposition}}
---| {outcome:"agent", result:ForgeActiveAgentOutcome}
---| {outcome:"task", result:ForgeActiveTaskOutcome}
---| {outcome:"rollback", result:{disposition:"prepared"|"restored", files?:integer, warnings?:string[]}}

---@class ForgeActiveReceipt
---@field id string
---@field state ForgeActiveCommandState
---@field action? "compact"|"configure"|"permission"
---@field sequence? integer
---@field revision? integer
---@field outcome? ForgeActiveOutcome
---@field ask_model? ForgeAskModel
---@field error? string
---@field error_code? string

---@class ForgeActiveCommand: ForgeActiveConfiguration
---@field action "goal"|"plan"|"plan_accept"|"execute"|"attach_plan"|"fork"|"replan"|"pause"|"resume"|"clear"|"continue"|"request_changes"|"cancel_plan"|"configure"|"permission"|"compact"|"undo"
---@field _command_response? "receipt"|"snapshot"
---@field display_text? string
---@field text? string
---@field message? string
---@field enabled? boolean
---@field plan_id? string
---@field revision? integer
---@field completed_turn? integer
---@field comment? string
---@field digest? string
---@field change? ForgeActivePermissionChange
---@field rollback? ForgeActivePreviewId

---@class ForgeActiveOperationStatus: ForgeActiveReceipt
---@field progress {state:string, revision:integer}

---@alias ForgeActiveConfigured ForgeActiveReceipt|{check_timing:ForgeActiveTiming, automatic_checks:boolean, checks_deferred:boolean}
---@alias ForgeActiveTaskResult ForgeActiveReceipt|ForgeActiveSnapshot
---@alias ForgeActiveCommandResult ForgeActiveTaskResult|ForgeActiveRestored
---@alias ForgeActiveStatus {state:"running"|"outcome_unknown"|"not_admitted"|"completed", response?:{id:integer, result?:ForgeActiveCommandResult, error?:ForgeRpcError}}
---@alias ForgeActiveRecovery {action?:"continue"|"undo", preview_id?:string}
---@alias ForgeActivePreviewId {preview_id:string}
---@alias ForgeActivePrepare {exchange_id:string, latest_exchange_id?:string}
---@alias ForgeActivePreviewPage {preview_id:string, offset:integer}
---@alias ForgeActivePreview {preview_id?:string, files:integer, warning_count:integer, warnings:string[], next_offset?:integer}
---@alias ForgeActiveRestored {restored:boolean}
---@alias ForgeActiveRecoveryResult ForgeActiveRestored|ForgeActivePreview|{pending:boolean, applying:boolean, applied:integer, files:integer}

---@alias ForgeActiveDocument
---| {operation:"diff_input"|"plan_action"|"input", input:ForgeDocumentInput, selected_blocks?:string[]}
---| {operation:"status_action", document:string, status:string, revision:integer, view:string, sequence:integer, target:string}
---| {operation:"node", document:string, view:string, sequence:integer, node:string, generation:integer, action:"set_expansion"|"load_more"|"retry_loading", expanded?:boolean, rows:integer, width:ForgeSessionRpcWidth}
---| {operation:"background_terminals"}
---| {operation:"recap", model:string}
---| {operation:"session_name", generation:ForgeTextGenerationConfig, opening_exchange_id?:string}
---| {operation:"terminate_terminal", id:string}
---| {operation:"highlight"|"plan_close"|"snapshot"|"close"|"tool_export", document:string}
---| {operation:"suggestion_refresh", document:string, path:string, source?:string, applied?:string}
---| {operation:"plan_open", document:string, view:string, width:ForgeSessionRpcWidth, plan_id:string, digest:string, revision?:integer, saved_source_digest?:string, focused_annotation?:string, expanded_files?:string[]}
---| {operation:"plan_body", document:string, saved_source_digest:string, file:string}
---| {operation:"plan_definition", input:ForgeDocumentInput, source:{path:string, digest:string, line:integer, column:integer}, target:{path:string, line:integer, column:integer, modified?:boolean}}
---| {operation:"plan_save_annotations", document:string, saved_source_digest:string, annotation:ForgeActiveAnnotation[]}
---| {operation:"plan_view", document:string, view:string, width?:ForgeSessionRpcWidth}
---| {operation:"open"|"resize"|"open_view", document:string, view:string, width:ForgeSessionRpcWidth}
---| {operation:"sync"|"tool_demand", document:string, revision:integer}
---| {operation:"navigate_prompt", input:ForgeDocumentInput, previous:boolean}
---| {operation:"select_agent", document:string, sequence:integer, run_id?:string, exchange_id?:string}
---| {operation:"close_view", document:string, view:string}
---| {operation:"tool_open", input:ForgeDocumentInput, document:string}
---@alias ForgeActiveDocumentSnapshot {document:string, revision:integer, block:ForgeSessionRpcBlock[]}
---@alias ForgeActiveDocumentResult
---| ForgeActiveDocumentSnapshot
---| {snapshot:ForgeActiveDocumentSnapshot, more?:boolean, title?:string}
---| {closed:boolean}
---| {updated:boolean}
---| {kind:string, document?:string, target?:string, text?:string}
---| {terminals:{id:string, command:string}[]}
---| {name:string}
---| ForgeHarnessRecap

---@alias ForgeActiveAnalyze {id:string, path:string, source:string, source_offset?:integer, source_total?:integer}
---@alias ForgeActiveDeclaration {name:string, kind:string, signature:string, visibility:string, line:integer, column:integer, start_line:integer, end_line:integer, parent?:string, depth:integer, range_start_line:integer, range_start_column:integer, range_end_line:integer, range_end_column:integer}
---@alias ForgeActiveAnalysis {pending:boolean}|{declarations:ForgeActiveDeclaration[], complete:boolean}
---@alias ForgeActiveAuthorize {id:string, paths:string[]}
---@alias ForgeActiveAuthorized table<string,boolean>
---@alias ForgeActiveLspRow {path:string, line:integer, column:integer, text:string, modified?:boolean, indent?:integer, excerpt?:{line:integer, text:string, hit:boolean}[], excerpt_path?:string, offset?:integer, section?:string}
---@alias ForgeActiveLspReply {rows:ForgeActiveLspRow[], source:string, next_offset?:integer, next_line?:integer, warnings?:string[], hover?:string, freshness?:string, message?:string, coverage?:{name:string, root:string, state:string, message?:string}[], omitted_visibility?:ForgeActiveLspRow[], omitted_visibility_count?:integer}
---@alias ForgeActiveRespond {id:string, result?:ForgeActiveLspReply, failure?:string}
---@alias ForgeActiveAccepted {accepted:boolean}

---@alias ForgeActiveCapability {id:string, group:string, label:string, required:boolean, implementation:string, support:string, application:string, reason:string}
---@alias ForgeActiveCapabilities {provider:string, label:string, revision:string, effective_revision:string, provider_version?:string, notice:string[], capability:ForgeActiveCapability[]}
---@alias ForgeActiveCatalog {binding:string, resource_revision:integer}
---@alias ForgeActiveContextRequest {kind:"snapshot"}|{kind:"mcp_server", target:ForgeActiveCatalog, name:string}
---@alias ForgeActiveContextUsage {used:integer, size:integer, reserved:integer, estimated:boolean}
---@alias ForgeActiveContextEntry {source:string, label:string, path?:string, tokens?:integer, presence:string}
---@alias ForgeActiveContextCategory {section:string, label:string, kind:string, tokens:integer, entries:ForgeActiveContextEntry[]}

---@class ForgeActiveContext
---@field session_id string
---@field catalog? ForgeActiveCatalog
---@field breakdown? {usage:ForgeActiveContextUsage, categories:ForgeActiveContextCategory[]}
---@field last_usage? ForgeActiveContextUsage
---@field inspected_at_ms integer
---@field notices string[]
---@field reads {kind:string, label:string, path:string, exchange_ordinal:integer}[]
---@field resources {kind:"skill"|"mcp_server", label:string, path?:string, presence:"selected"|"available", status?:string, can_list_tools:boolean}[]

---@alias ForgeActiveContextResult ForgeActiveContext|{name:string, tools:string[], estimated_schema_tokens?:integer, notice?:string}
---@alias ForgeActiveExclude {id:string, excluded:boolean}
---@alias ForgeActiveMcpList {details?:string}
---@alias ForgeActiveMcp {resource_id?:string, scope?:ForgeResourceScope, source_path?:string, name:string, transport:string, enabled:boolean, status:string, status_detail?:string, token_count?:integer, token_estimated:boolean, tools:{name:string, description?:string}[], tool_error?:string}
---@alias ForgeActiveSkill {resource_id?:string, scope?:ForgeResourceScope, name:string, description:string, enabled:boolean, user_invocable:boolean, path?:string, source?:string, argument_hint?:string}
---@alias ForgeActiveMockContent "commentary"|"response"|{reasoning:"full"|"summary"}
---@alias ForgeActiveMockStep
---| {kind:"barrier"|"collection_barrier"|"compaction_started", id:string}
---| {kind:"message", content:ForgeActiveMockContent, text:string}
---| {kind:"unclassified_message_start"|"message_delta", item:string, text:string}
---| {kind:"message_completion", item:string, content:ForgeActiveMockContent}
---| {kind:"tool_call", name:string, arguments:table<string,string|number|boolean|string[]>}
---| {kind:"tool_event", id:string, event:{kind:"announced"|"execution_started"|"output_delta"|"completed", text?:string}}
---| {kind:"file_write", path:string, text:string}
---| {kind:"file_read", path:string}
---| {kind:"todos", todos:{text:string, status:string}[]}
---| {kind:"usage", report:{input_tokens?:integer, output_tokens?:integer}}
---| {kind:"context_usage", report:ForgeActiveContextUsage}
---| {kind:"native_subagent", name:string, text:string, finishes_after_cancel?:boolean}
---@alias ForgeActiveMockTerminal "completed"|"cancelled"|"acknowledgement_disconnected"|{failed:string}|{failed_with_message:{kind:string, message:string}}|{observation_lost:string}|{rejected_before_dispatch:string}
---@alias ForgeActiveMock
---| {operation:"hold", mode?:string, any_session?:boolean}
---| {operation:"wait"|"release"|"cancel", id:string}
---| {operation:"script", script:{acceptance?:"before_response"|"after_response", steps:ForgeActiveMockStep[], terminal:ForgeActiveMockTerminal}}
---| {operation:"require_binding_model_catalog"|"history"|"fail_close"|"hold_interrupt"|"hold_steer"|"hold_rewind"|"expire_approval"}
---| {operation:"decline_compaction", explanation:string}
---@alias ForgeActiveMockResult
---| {id:string, session_id:string, mode:string, prompt:string}
---| {id:string, released:boolean, cancelled:boolean}
---| {id:string}
---| {cancelled:boolean}
---| {scripted:boolean}
---| {configured:boolean}
---| {checkpoints:string[]}
---@alias ForgeActiveRename {session_id:string, name:string, expected_name?:string, opening_exchange_id?:string}
---@alias ForgeActiveHealth {session_id:string, responsive:boolean}
---@alias ForgeActiveStopped {stopped:string, runtime_epoch:string}
---@alias ForgeActiveTerminated ForgeActiveStopped
---@alias ForgeActiveTuiTest {tui_test:boolean}
---@alias ForgeActiveCancel {operation_id?:string, restore_prompt_if_no_output?:boolean}
---@alias ForgeActiveInterruptResult {outcome:ForgeActiveOutcome}
---@alias ForgeActiveSteer {text:string, attachments?:ForgeAttachmentSelection[], input_id?:string, target?:ForgeActiveSubmissionTarget}
---@alias ForgeActiveSteered {id:string, sequence:integer, revision:integer, outcome:ForgeActiveOutcome}
---@alias ForgeActiveBilling {view:"overview"|"model"|"profile"|"token_type"}

---@class ForgeActiveCancelled
---@field cancel_requested boolean
---@field command_id string
---@field sequence integer
---@field revision integer
---@field outcome ForgeActiveOutcome
---@field input_control_revision integer
---@field input_control_operation_id? string
---@field input_suspended boolean
---@field input ForgeInputSnapshot
---@field restored_drafts? ForgeActiveDraft[]
---@field restored_draft_ids? {id:string, revision:integer}[]

---@type fun(session_id: string, params: ForgeActiveFollowup, callback: fun(result: ForgeActiveAdmission?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.agent_followup = bind("session.active.agent.followup")

---@type fun(session_id: string, params: ForgeActiveInterrupt, callback: fun(result: ForgeActiveInterrupted?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.agent_interrupt = bind("session.active.agent.interrupt")

---@type fun(session_id: string, params: ForgeActiveOperation, callback: fun(result: ForgeActiveInterrupted?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.agent_interrupt_all = bind("session.active.agent.interrupt_all")

---@type fun(session_id: string, params: ForgeActiveMessage, callback: fun(result: ForgeActiveAgentMessage?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.agent_message_send = bind("session.active.agent.message.send")

---@type fun(session_id: string, params: ForgeActiveProvider, callback: fun(result: ForgeHarnessModel[]?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.agent_model_list = bind("session.active.agent.model.list")

---@type fun(session_id: string, params: ForgeActiveStart, callback: fun(result: ForgeActiveAdmission?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.agent_start = bind("session.active.agent.start")

---@type fun(session_id: string, params: ForgeActiveApproval, callback: fun(result: ForgeActiveResolved?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.approval_resolve = bind("session.active.approval.resolve")

---@type fun(session_id: string, params: ForgeActiveEmpty, callback: fun(result: ForgeActiveSnapshot?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.check_complete = bind("session.active.check.complete")

---@type fun(session_id: string, params: ForgeActiveCheckDelete, callback: fun(result: ForgeCheckCatalog?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.check_delete = bind("session.active.check.delete")

---@type fun(session_id: string, params: ForgeActiveCheckEditing, callback: fun(result: ForgeActiveEditing?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.check_editing_set = bind("session.active.check.editing.set")

---@type fun(session_id: string, params: ForgeActiveCheckIgnore, callback: fun(result: ForgeCheckCatalog?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.check_ignore_set = bind("session.active.check.ignore.set")

---@type fun(session_id: string, params: ForgeActiveEmpty, callback: fun(result: ForgeCheckCatalog?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.check_list = bind("session.active.check.list")

---@type fun(session_id: string, params: ForgeActiveCheckOverrides, callback: fun(result: ForgeActiveConfiguredChecks?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.check_override = bind("session.active.check.override")

---@type fun(session_id: string, params: ForgeActiveCheckStatus, callback: fun(result: ForgeActiveCheckRun?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.check_status = bind("session.active.check.status")

---@type fun(session_id: string, params: ForgeActiveCommand, callback: fun(result: ForgeActiveCommandResult?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.command_apply = bind("session.active.command.apply")

---@type fun(session_id: string, params: ForgeActiveLookup, callback: fun(result: ForgeActiveOperationStatus?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.command_operation_get = bind("session.active.command.operation.get")

---@type fun(session_id: string, params: ForgeActiveId, callback: fun(result: ForgeActiveStatus?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.command_status_get = bind("session.active.command.status.get")

---@type fun(session_id: string, params: ForgeActiveOperation, callback: fun(result: ForgeActiveReceipt?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.compact = bind("session.active.compact")

---@type fun(session_id: string, params: ForgeActiveConfiguration, callback: fun(result: ForgeActiveConfigured?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.configure = bind("session.active.configure")

---@type fun(session_id: string, params: ForgeActiveDocument, callback: fun(result: ForgeActiveDocumentResult?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.document = bind("session.active.document")

---@type fun(session_id: string, params: ForgeActiveRecovery, callback: fun(result: ForgeActiveRecoveryResult?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.exchange_recovery = bind("session.active.exchange.recovery")

---@type fun(session_id: string, params: ForgeActivePreviewId, callback: fun(result: ForgeActiveRestored?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.exchange_rollback_apply = bind("session.active.exchange.rollback.apply")

---@type fun(session_id: string, params: ForgeActivePrepare, callback: fun(result: ForgeActivePreview?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.exchange_rollback_prepare = bind("session.active.exchange.rollback.prepare")

---@type fun(session_id: string, params: ForgeActivePreviewPage, callback: fun(result: ForgeActivePreview?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.exchange_rollback_preview = bind("session.active.exchange.rollback.preview")

---@type fun(session_id: string, params: ForgeActiveOperation, callback: fun(result: ForgeActiveTaskResult?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.goal_clear = bind("session.active.goal.clear")

---@type fun(session_id: string, params: ForgeActiveOperation, callback: fun(result: ForgeActiveTaskResult?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.goal_pause = bind("session.active.goal.pause")

---@type fun(session_id: string, params: ForgeActiveOperation, callback: fun(result: ForgeActiveTaskResult?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.goal_resume = bind("session.active.goal.resume")

---@type fun(session_id: string, params: ForgeActiveGoal, callback: fun(result: ForgeActiveTaskResult?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.goal_set = bind("session.active.goal.set")

---@type fun(session_id: string, params: ForgeActiveEmpty, callback: fun(result: ForgeActiveHealth?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.health_get = bind("session.active.health.get")

---@type fun(session_id: string, params: ForgeInputOperation, callback: fun(result: ForgeInputUpdate?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.input_apply = bind("session.active.input.apply")

---@type fun(session_id: string, params: ForgeActiveEmpty, callback: fun(result: ForgeInputSnapshot?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.input_get = bind("session.active.input.get")

---@type fun(session_id: string, params: ForgeActiveId, callback: fun(result: ForgeInputUpdate?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.input_operation_get = bind("session.active.input.operation.get")

---@type fun(session_id: string, params: ForgeActiveTimeoutChange, callback: fun(result: ForgeActiveTimeouts?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.input_timeout_configure = bind("session.active.input.timeout.configure")

---@type fun(session_id: string, params: ForgeActiveAnalyze, callback: fun(result: ForgeActiveAnalysis?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.lsp_analyze = bind("session.active.lsp.analyze")

---@type fun(session_id: string, params: ForgeActiveAuthorize, callback: fun(result: ForgeActiveAuthorized?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.lsp_authorize = bind("session.active.lsp.authorize")

---@type fun(session_id: string, params: ForgeActiveRespond, callback: fun(result: ForgeActiveAccepted?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.lsp_respond = bind("session.active.lsp.respond")

---@type fun(session_id: string, params: ForgeActivePermission, callback: fun(result: ForgeActiveReceipt?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.permission_set = bind("session.active.permission.set")

---@type fun(session_id: string, params: ForgeActiveAccept, callback: fun(result: ForgeActiveReceipt?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.plan_accept = bind("session.active.plan.accept")

---@type fun(session_id: string, params: ForgeActiveCancelPlan, callback: fun(result: ForgeActiveReceipt?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.plan_cancel = bind("session.active.plan.cancel")

---@type fun(session_id: string, params: ForgeActiveChanges, callback: fun(result: ForgeActiveReceipt?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.plan_changes_request = bind("session.active.plan.changes.request")

---@type fun(session_id: string, params: ForgeActiveUpdateChecks, callback: fun(result: ForgeActiveEdited?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.plan_check_update = bind("session.active.plan.check.update")

---@type fun(session_id: string, params: ForgeActiveRenameEntity, callback: fun(result: ForgeActiveEdited?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.plan_entity_rename = bind("session.active.plan.entity.rename")

---@type fun(session_id: string, params: ForgeActiveFreshness, callback: fun(result: ForgeActivePaths?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.plan_freshness = bind("session.active.plan.freshness")

---@type fun(session_id: string, params: ForgeActiveDeleteTests, callback: fun(result: ForgeActiveEdited?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.plan_test_delete = bind("session.active.plan.test.delete")

---@type fun(session_id: string, params: ForgeActiveDraft, callback: fun(result: ForgeActiveRecorded?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.prompt_history_record = bind("session.active.prompt.history.record")

---@type fun(session_id: string, params: ForgeActivePrompt, callback: fun(result: ForgeActiveSubmitted?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.prompt_submit = bind("session.active.prompt.submit")

---@type fun(session_id: string, params: ForgeActiveEmpty, callback: fun(result: ForgeActiveCapabilities?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.provider_capabilities_get = bind("session.active.provider.capabilities.get")

---@type fun(session_id: string, params: ForgeActiveContextRequest, callback: fun(result: ForgeActiveContextResult?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.provider_context_get = bind("session.active.provider.context.get")

---@type fun(session_id: string, params: ForgeActiveEmpty, callback: fun(result: ForgeInstructionSource[]?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.provider_instructions_list = bind("session.active.provider.instructions.list")

---@type fun(session_id: string, params: ForgeActiveExclude, callback: fun(result: ForgeInstructionSource[]?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.provider_instructions_set = bind("session.active.provider.instructions.set")

---@type fun(session_id: string, params: ForgeActiveMcpList, callback: fun(result: ForgeActiveMcp[]?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.provider_mcp_list = bind("session.active.provider.mcp.list")

---@type fun(session_id: string, params: ForgeActiveMock, callback: fun(result: ForgeActiveMockResult?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.provider_mock_response = bind("session.active.provider.mock_response")

---@type fun(session_id: string, params: ForgeActiveEmpty, callback: fun(result: ForgeHarnessModel[]?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.provider_model_list = bind("session.active.provider.model.list")

---@type fun(session_id: string, params: ForgeActiveEmpty, callback: fun(result: ForgeActiveSkill[]?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.provider_skill_list = bind("session.active.provider.skill.list")

---@type fun(session_id: string, params: ForgeActiveEmpty, callback: fun(result: ForgeProviderUsage?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.provider_usage_get = bind("session.active.provider.usage.get")

---@type fun(session_id: string, params: ForgeActiveQuestionRequest, callback: fun(result: ForgeActiveQuestionResult?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.question_answer = bind("session.active.question.answer")

---@type fun(session_id: string, params: ForgeActiveAnswerBatch, callback: fun(result: ForgeQuestionSnapshot?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.question_answer_batch = bind("session.active.question.answer_batch")

---@type fun(session_id: string, params: ForgeActiveContinue, callback: fun(result: ForgeActiveReceipt?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.question_continue = bind("session.active.question.continue")

---@type fun(session_id: string, params: ForgeActiveQuestionRequest, callback: fun(result: ForgeActiveQuestionResult?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.question_skip = bind("session.active.question.skip")

---@type fun(session_id: string, params: ForgeActiveRename, callback: fun(result: ForgeSessionRpcRecord?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.rename = bind("session.active.rename")

---@type fun(session_id: string, params: ForgeActiveEmpty, callback: fun(result: ForgeActiveSnapshot?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.state_get = bind("session.active.state.get")

---@type fun(session_id: string, params: ForgeActiveEmpty, callback: fun(result: ForgeActiveStopped?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.stop = bind("session.active.stop")

---@type fun(session_id: string, params: ForgeActiveEmpty, callback: fun(result: ForgeActiveTerminated?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.terminate = bind("session.active.terminate")

---@type fun(session_id: string, params: ForgeActiveEmpty, callback: fun(result: ForgeHarnessActiveTask?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.task_get = bind("session.active.task.get")

---@type fun(session_id: string, params: ForgeActiveOperation, callback: fun(result: ForgeActiveTuiTest?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.tui_test_toggle = bind("session.active.tui_test.toggle")

---@type fun(session_id: string, params: ForgeActiveCancel, callback: fun(result: ForgeActiveCancelled?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.turn_cancel = bind("session.active.turn.cancel")

---@type fun(session_id: string, params: ForgeActiveEmpty, callback: fun(result: ForgeActiveInterruptResult?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.turn_interrupt = bind("session.active.turn.interrupt")

---@type fun(session_id: string, params: ForgeActiveSteer, callback: fun(result: ForgeActiveSteered?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.turn_steer = bind("session.active.turn.steer")

---@type fun(session_id: string, params: ForgeActiveBilling, callback: fun(result: ForgeUsageBreakdown?, failure: string?, detail: ForgeRpcError?), progress?: function)
M.usage_billing_get = bind("session.active.usage.billing.get")

return M
