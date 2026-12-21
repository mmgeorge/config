--- Owns the mutable state of an active review session: the active status state, the
--- per-buffer status registry, the borrowed preview window, and the preview-suspend
--- flag the commit flow toggles.
---
--- Holds the state that views, render, git, and actions all read and write across a
--- session, so they coordinate through one explicit owner instead of through the init
--- facade. Each status-like buffer registers in `states`, and `status` always points at
--- the buffer the autocmd state machine (views/status/state.lua) last made current.
---@class ForgeSession
local M = {}
local harness_selection = 0

--- The active status state — the buffer the current render, navigation, and action code
--- operate on. Swapped on BufEnter by the status state machine.
---@type table?
M.status = nil

--- The primary `:ForgeStatus` buffer's state, kept distinct from `status` so transient
--- PR/review/diff buffers never displace the main view.
---@type table?
M.main_status = nil

--- Per-buffer status state registry, keyed by buffer handle.
---@type table<integer, table>
M.states = {}

--- The window the status views borrow for diff previews, restored exactly on teardown.
---@type integer?
M.main_win = nil

--- When true, suppresses preview rendering while the commit flow borrows the window.
---@type boolean?
M.suspend_preview = nil

-- Per-session diff caches shared across the git layer, the render engine, and the
-- views. The git layer produces file_diffs/file_hunk_staged/untracked on each
-- refresh; the render engine and diff buffer read them and the per-buffer render
-- artifacts below.

--- Per-file diff text (filename -> unified diff or false), produced by the git layer
--- and consumed by the diff buffer. Reset on each status refresh.
---@type table<string, string|false>
M.file_diffs = {}

--- Per-file staged-hunk flags (filename -> boolean[]), produced alongside file_diffs.
---@type table<string, boolean[]>
M.file_hunk_staged = {}

--- Untracked file map (absolute path -> repo-relative path).
---@type table<string, string>
M.untracked = {}

--- Last-rendered diff text per buffer, used to skip redundant re-renders.
---@type table<integer, string>
M.buf_last_rendered = {}

--- Real (pre-gutter-padding) content length per buffer row, for cursor alignment.
---@type table<integer, table<integer, integer>>
M.diff_line_content_lengths = {}

--- Rows that rendered as an empty diff, per buffer.
---@type table<integer, table>
M.empty_diff_rows = {}

---@class ForgeHarnessActivity
---@field revision integer
---@field phase 'idle'|'working'|'unavailable'
---@field foreground_id? string Foreground currently eligible to stop.
---@field last_foreground_id? string Latest foreground, retained between turns.
---@field unavailable_reason? string Failure that prevents the owner from running.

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
---@field client table?
---@field ready boolean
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
---@field questions? ForgeQuestionView
---@field question_answer_state? ForgeQuestionAnswerState
---@field question_drafts? table<string, table<string, string>>
---@field question_view_by_session? table<string, table>
---@field question_picker_resume? ForgePickerResumeState
---@field question_show_history? boolean
---@field question_saving? table<string, string>
---@field question_failure? string
---@field input_timeout_configuration? ForgeTimeoutConfiguration
---@field capability table
---@field ask_model? ForgeAskModelSelection
---@field model_list table[]?
---@field model_provider string?
---@field model_list_provisional? boolean `model_list` is the provider's latest catalog from another session, held until this session's own arrives.
---@field model_catalog_bound? boolean The current runtime has reported an open provider binding.
---@field model_catalog_revision? integer Invalidate catalog results after a binding or model change.
---@field render_rows table<integer, table>
---@field fold_installed table<string, boolean>
---@field activity_expanded table<string, boolean>
---@field rendered_lines string[]
---@field render_namespace integer?
---@field render_initialized boolean
---@field render_fold_signature? string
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
---@field subagent_tools? boolean
---@field lsp_tools? boolean
---@field session_tools? boolean
---@field check_editing? boolean
---@field tui_test? boolean
---@field tui_test_pending? boolean
---@field check_settings_request? integer
---@field checks_deferred? boolean
---@field initial_snapshot_pending? boolean Suppresses stale session presentation until startup synchronization.
---@field startup_trace? ForgeHarnessStartupTrace
---@field configuration_revision? integer
---@field configuration_error? string
---@field pending_steer table[]
---@field pending_handoff table[] Shown follow-ups the owner claimed for a turn the transcript does not hold yet.
---@field pending_submit table[] Unclaimed prompts that have not demonstrably waited, which no view stages.
---@field question_draft? {owner_id?:string, question_set_id:string, question_id:string, option_label?:string, text:string, authored?:ForgePromptDraft} Rejected clarification retained for retry.
---@field transcript_buf integer?
---@field transcript_win integer?
---@field composer_buf integer?
---@field composer_win integer?
---@field timeline_tab integer?
---@field prompt_line integer[]
---@field activity_range table[]
---@field active_plan table?
---@field active_elicitation table?
---@field active_wait table?
---@field approval table[]
---@field approval_open boolean
---@field artifact table[]
---@field timeline table[]
---@field timeline_revision integer
---@field status_revision? integer
---@field status table
---@field plan_annotations table[]
---@field no_checkpoint boolean
---@field plan_review table?
---@field command_set ForgeViewCommandSet?
---@field goal table?
---@field pending_fork_rename? string Inherited name eligible for replacement on this view's first turn.
---@field rename_request? {opening_exchange_id?: string} Last rename owns replies and suppresses duplicate first-turn requests.
---@field rename_status string?
---@field mode_restart_requested boolean?
---@field mode_restart {accepted: boolean, finished: boolean, applying: boolean, cancelled?: boolean, stopping?: boolean}?
---@field host_error string?
---@field start_failure? string Reason the session could not start.
---@field execution_notice string?
---@field plan_question_open boolean?
---@field presented_question_key string?
---@field timeline_status_timer any?
---@field timeline_status_line integer?
---@field timeline_status_animated boolean?
---@field timeline_status_trace_fingerprint string?
---@field prompt_history (string|ForgePromptDraft)[]
---@field prompt_history_index integer
---@field prompt_history_draft ForgePromptDraft?
---@field prompt_recall boolean? The host serves composer history by cursor.
---@field prompt_recall_browse ForgePromptRecallBrowse?
---@field prompt_recall_writes {count: integer}?
---@field agent table
---@field selected_agent_run_id string?
---@field selected_agent_exchange_id string?

--- Constructs an initialized Harness presentation state record for a session.
---@return ForgeHarnessPresentationState state Initialized Harness presentation state table.
local function new_harness_state()
  return {
  ready = false,
  mode_restart_requested = false,
  session = nil,
  capability = {},
  render_rows = {},
  fold_installed = {},
  activity_expanded = {},
  rendered_lines = {},
  render_namespace = nil,
  render_initialized = false,
  render_fold_signature = nil,
  queue = {},
  pending_steer = {},
  pending_handoff = {},
  pending_submit = {},
  transcript_buf = nil,
  transcript_win = nil,
  composer_buf = nil,
  composer_win = nil,
  timeline_tab = nil,
  prompt_line = {},
  activity_range = {},
  active_plan = nil,
  active_elicitation = nil,
  active_wait = nil,
  approval = {},
  approval_open = false,
  dismissed_approval_id = nil,
  artifact = {},
  timeline = {},
  timeline_revision = 0,
  status = { kind = "idle" },
  plan_annotations = {},
  no_checkpoint = false,
  plan_review = nil,
  plan_question_open = false,
  presented_question_key = nil,
  timeline_status_timer = nil,
  timeline_status_line = nil,
  timeline_status_animated = nil,
  prompt_history = {},
  prompt_history_index = 0,
  prompt_history_draft = nil,
  agent = { definition = {}, run = {}, exchange = {} },
  selected_agent_run_id = nil,
  }
end

--- Presentation state indexed by durable Harness session id.
---@type table<string, ForgeHarnessPresentationState>
M.harness_by_id = {}

--- Active presentation: the selected one, or the one a callback or render temporarily acts on.
---@type ForgeHarnessPresentationState
M.harness = new_harness_state()

-- The presentation the user last selected. `M.harness` also names the presentation a host reply or
-- a render is scoped to, so code that decides whether to take focus reads this record instead.
local selected_harness = M.harness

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

--- Constructs a fresh Harness presentation state container.
---@return ForgeHarnessPresentationState state Newly initialized presentation state.
function M.new_harness_state() return new_harness_state() end

--- Sets the active Harness presentation state used by the current window or tab.
---@param state ForgeHarnessPresentationState Target presentation state.
function M.activate_harness(state)
  M.harness = state
end

--- Select the user-visible session independently of temporary callback/rendering scopes.
---@param state ForgeHarnessPresentationState
function M.select_harness(state)
  local previous = selected_harness
  M.harness = state
  selected_harness = state
  harness_selection = harness_selection + 1
  if previous ~= state and previous.provider_usage_panel then
    previous.provider_usage_panel.close()
  end
end

--- The presentation the user last selected, whatever presentation a callback is scoped to now.
---@return ForgeHarnessPresentationState
function M.selected_harness() return selected_harness end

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
