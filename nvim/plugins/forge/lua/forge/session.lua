--- Track Harness views, selection, and editor destinations.
---@class ForgeSession
local M = {}
local harness_selection = 0

---@class ForgeHarnessActivity
---@field revision integer
---@field phase 'idle'|'working'|'unavailable'
---@field foreground_id? string Foreground currently eligible to stop.
---@field last_foreground_id? string Latest foreground, retained between turns.
---@field unavailable_reason? string Failure that prevents the owner from running.

---@alias ForgeClarificationDraft {owner_id?:string, question_set_id:string, question_id:string, option_label?:string, text:string, authored?:ForgePromptDraft}

---@class ForgeHarnessPresentationState
---@field turn_status? string Provider status text for the current turn.
---@field runtime_epoch? string Host session owner that produced the current view.
---@field publication_cursor? integer Last received publication page durably confirmed by the owner.
---@field presentation? HarnessPresentation
---@field startup_attachment? table
---@field input_baseline? ForgeInputSnapshot
---@field startup_publication? {epoch: string, sequence: integer}
---@field attachment_request_id? string
---@field new_session_attempt? ForgeHarnessStartupTrace
---@field execution_ready? boolean
---@field on_execution_settled? fun(ready: boolean, failure?: string)
---@field startup_failure? string
---@field unsubscribe? fun()
---@field switching_provider? boolean
---@field provider_usage_panel? ForgeProviderUsagePanel
---@field switch_notice? string Status text while a provider switch or reconnect replaces this view's host.
---@field pending_switch? table A switch of this view's panes to another session, prepared out of sight.
---@field pending_rebuild? ForgeHarnessPresentationRebuild The new host's presentation of this view's own
---  session, rendering out of sight while the previous host's presentation stays on screen.
---@field state_sync_pending? table Identity of the one active snapshot read.
---@field aborting_plan? boolean
---@field session table?
---@field access_preference? ForgeDirectoryPolicy Saved choices before provider capability limits.
---@field sandbox_override? boolean
---@field permission_state? table<ForgePermissionName, ForgePermissionState>
---@field questions? ForgeQuestionView
---@field question_answer_state? ForgeQuestionAnswerState
---@field question_drafts? table<string, table<string, string>>
---@field question_view_by_session? table<string, table>
---@field question_picker_resume? ForgePickerResumeState
---@field question_show_history? boolean
---@field question_saving? table<string, string>
---@field question_failure? string
---@field capability table
---@field ask_model? ForgeAskModelSelection
---@field model_list table[]?
---@field model_provider string?
---@field model_list_provisional? boolean `model_list` is the provider's latest catalog from another session, held until this session's own arrives.
---@field model_catalog_bound? boolean The current runtime has reported an open provider binding.
---@field model_catalog_revision? integer Invalidate catalog results after a binding or model change.
---@field queue (string|ForgeQueuedPrompt)[]
---@field queue_edit? ForgeQueueEdit
---@field input? ForgeInputViewState
---@field activity? ForgeHarnessActivity
---@field stop_request_id? string Active Stop request awaiting acknowledgement.
---@field pending_permission? { session_id: string, generation: integer, runtime_epoch?: string, by_id: table<string, boolean> } Outstanding permission commands for this owner.
---@field status_thoughts? boolean
---@field show_token_usage? boolean
---@field show_context_growth? boolean
---@field show_transcript_guides? boolean
---@field show_exchange_timestamps? boolean
---@field show_sticky_prompt? boolean
---@field auto_scroll_timeline? boolean
---@field check_editing? boolean
---@field tui_test? boolean
---@field tui_test_pending? boolean
---@field check_settings_request? integer
---@field checks_deferred? boolean
---@field initial_snapshot_pending? boolean Suppresses stale session presentation until startup synchronization.
---@field startup_trace? ForgeHarnessStartupTrace
---@field restore_applying? { scope: "conversation"|"workspace"|"files" } Restore operation whose completion this view still owns.
---@field configuration_revision? integer
---@field configuration_error? string
---@field effort_preview? ForgeEffortPreview
---@field pending_steer table[]
---@field pending_handoff table[] Shown follow-ups the owner claimed for a turn the transcript does not hold yet.
---@field pending_submit table[] Unclaimed prompts that have not demonstrably waited, which no view stages.
---@field dismissed_approval_id? string
---@field question_clarification? ForgeClarificationDraft Pending submission for the active question.
---@field question_draft? ForgeClarificationDraft Rejected clarification retained for retry.
---@field transcript_buf integer?
---@field transcript_win integer?
---@field composer_buf integer?
---@field composer_win integer?
---@field timeline_tab integer?
---@field active_plan table?
---@field active_elicitation table?
---@field active_wait table?
---@field approval table[]
---@field approval_open boolean
---@field approval_instance? ForgeApprovalSession
---@field held_popups? {kind: "approval"|"plan_question"|"questions", present: fun(), origin: ForgePopupOrigin}[]
---@field questions_auto_pending? boolean
---@field artifact table[]
---@field timeline table[]
---@field timeline_revision integer
---@field status_revision? integer
---@field status table
---@field no_checkpoint boolean
---@field plan_review table?
---@field command_set ForgeViewCommandSet?
---@field goal table?
---@field pending_fork_rename? string Inherited name eligible for replacement on this view's first turn.
---@field rename_request? {opening_exchange_id?: string} Last rename owns replies and suppresses duplicate first-turn requests.
---@field rename_status string?
---@field mode_restart {accepted: boolean, finished: boolean, applying: boolean, cancelled?: boolean, stopping?: boolean}?
---@field host_error string?
---@field connection_error string?
---@field sync_error string?
---@field start_failure? string Reason the session could not start.
---@field execution_notice string?
---@field plan_question_open boolean?
---@field presented_question_key string?
---@field prompt_history (string|ForgePromptDraft)[]
---@field prompt_history_index integer
---@field prompt_history_draft ForgePromptDraft?
---@field prompt_recall boolean? The host serves composer history by cursor.
---@field prompt_recall_browse ForgePromptRecallBrowse?
---@field prompt_recall_writes {count: integer}?
---@field agent table
---@field selected_agent_run_id string?
---@field selected_agent_exchange_id string?

--- Create the editor state for a Harness session.
---@return ForgeHarnessPresentationState
function M.new_harness_state()
  return {
    capability = {},
    queue = {},
    pending_steer = {},
    pending_handoff = {},
    pending_submit = {},
    approval = {},
    approval_open = false,
    artifact = {},
    timeline = {},
    timeline_revision = 0,
    status = { kind = "idle" },
    no_checkpoint = false,
    plan_question_open = false,
    prompt_history = {},
    prompt_history_index = 0,
    agent = { definition = {}, run = {}, exchange = {} },
  }
end

--- Presentation state indexed by durable Harness session id.
---@type table<string, ForgeHarnessPresentationState>
M.harness_by_id = {}

--- Saved transcript views indexed by tabpage.
---@type table<integer, ForgeSavedTranscriptView>
M.saved_harness_by_tab = {}

--- Active presentation: the selected one, or the one a callback or render temporarily acts on.
---@type ForgeHarnessPresentationState
M.harness = M.new_harness_state()

---@class ForgeActiveHarnessSession
---@field id string
---@field model_status string

---@type ForgeActiveHarnessSession?
local active_session

---The Harness session explicitly selected as the destination for editor actions.
---@return string?
function M.active_session_id() return active_session and active_session.id end

---@return ForgeActiveHarnessSession?
function M.active_session_status() return active_session end

---@param session_id string
---@param model_status string
function M.activate_session(session_id, model_status)
  local changed = M.active_session_id() ~= session_id
  active_session = { id = session_id, model_status = model_status }
  if changed then vim.api.nvim_exec_autocmds("User", { pattern = "ForgeActiveSessionChanged" }) end
end

---@param session_id? string Clear only this session when supplied.
function M.deactivate_session(session_id)
  if session_id and session_id ~= M.active_session_id() then return end
  if not active_session then return end
  active_session = nil
  vim.api.nvim_exec_autocmds("User", { pattern = "ForgeActiveSessionChanged" })
end

---Select the Harness view for editor actions.
---@param state ForgeHarnessPresentationState
function M.select_harness(state)
  local previous = M.harness
  M.harness = state
  harness_selection = harness_selection + 1
  if previous ~= state and previous.provider_usage_panel then
    previous.provider_usage_panel.close()
  end
end

---Get the selected Harness view.
---@return ForgeHarnessPresentationState
function M.selected_harness() return M.harness end

--- Get the generation of the last intentional session selection.
---@return integer
function M.harness_selection() return harness_selection end

--- Registers a Harness presentation state record keyed by durable session ID.
---@param session_id string Unique session identifier.
---@param state ForgeHarnessPresentationState Presentation state record.
function M.register_harness(session_id, state)
  M.harness_by_id[session_id] = state
end

return M
