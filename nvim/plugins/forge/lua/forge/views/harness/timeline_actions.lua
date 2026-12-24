local client = require("forge.client")
local control_keys = require("forge.shared.keymaps").controls
local notifications = require("forge.infra.notifications")
local picker_host = require("forge.views.harness.picker_host")
local rpc = require("forge.rpc")
local session = require("forge.session")
local session_navigation = require("forge.views.harness.session_navigation")
local session_sync = require("forge.views.harness.session_sync")
local winbar = require("forge.views.harness.winbar")

local M = {}

function M.open_timeline_entry()
  local state = session.harness
  if vim.api.nvim_get_current_buf() ~= state.transcript_buf then return end
  if not state.transcript_view then return end
  local workspace = state.session and state.session.workspace
  if require("forge.shared.diff_jump").open_diff_line(state.transcript_view.transcript, workspace) then return end
  state.transcript_view.activate(function(action, captured)
    if state.transcript_view.open_output(action, captured, workspace) then return end
    if action.kind == "historical_questions" then
      require("forge.views.harness.questions").open_saved(picker_host.for_session(state), action.questions)
    elseif action.kind == "question" then
      for _, question in ipairs((state.questions or {}).questions or {}) do
        if question.id == action.question_set_id then
          state.question_show_history = question.resolution.kind ~= "pending"
          state.question_picker_resume = nil
          require("forge.views.harness.questions").open(state, picker_host.for_session(state), question.id)
          return
        end
      end
      local elicitation = state.active_elicitation and state.active_elicitation.elicitation
      if elicitation and elicitation.question_set and elicitation.question_set.id == action.question_set_id then
        session_sync.open_plan_question(true)
      else
        state.transcript_view.toggle_heading(vim.api.nvim_get_current_win())
      end
    elseif action.kind == "session" then session_navigation.open_parent(action.session_id)
    elseif action.kind == "agent" then M.select_agent(action.run_id, "follow")
    elseif action.kind == "agent_exchange" then M.select_agent_exchange(action.session_id, action.exchange_id)
    elseif action.kind == "url" then
      require("forge.views.harness.source_actions").open_link(state.session.workspace, action.url, action.column)
    elseif action.kind == "suggestion" then
      local transcript_view = state.transcript_view
      require("forge.shared.suggestion").confirm_apply(state.session.workspace, action.edit, {
        refresh = function(applied)
          transcript_view.refresh_suggestion(action.edit.path, applied and captured.target or nil)
        end,
      })
    elseif action.kind == "declaration" then
      rpc.session.plan_declaration_get(state.session.id, action, function(snapshot, failure)
        if failure then notifications.error(failure, "Plan declaration") return end
        vim.cmd("tabnew")
        local declaration_buffer = vim.api.nvim_get_current_buf()
        vim.api.nvim_buf_set_name(declaration_buffer, ("PlanDeclaration://%s/%d/%s/%s"):format(
          action.plan_id, action.revision, action.baseline and "baseline" or "proposed", action.path)
          .. "#" .. declaration_buffer)
        vim.api.nvim_buf_set_lines(declaration_buffer, 0, -1, false, vim.split(snapshot.text, "\n", { plain = true }))
        vim.bo[declaration_buffer].buftype = "nofile"
        vim.bo[declaration_buffer].bufhidden = "wipe"
        vim.bo[declaration_buffer].swapfile = false
        vim.bo[declaration_buffer].filetype = vim.filetype.match({ filename = action.path }) or ""
        vim.bo[declaration_buffer].modifiable = false
        vim.bo[declaration_buffer].readonly = true
        vim.wo.winbar = ("Plan declaration • revision %d • %s"):format(action.revision, action.path)
        vim.api.nvim_win_set_cursor(0, { math.max(1, math.min(action.line or 1, vim.api.nvim_buf_line_count(0))), 0 })
        vim.keymap.set("n", control_keys.close, "<Cmd>tabclose<CR>", { buffer = declaration_buffer, silent = true, desc = "Close declaration" })
      end)
    elseif action.kind == "file" then
      require("forge.views.harness.source_actions").open_file(state.session.workspace, action)
    elseif action.kind == "plan" or action.kind == "plan_review" then
      M.open_artifact(state, { id = action.plan_id }, action.revision, action.kind == "plan_review" and action or nil)
    end
  end)
end

function M.open_artifact(state, artifact, revision, target)
  require("forge.views.plan_review").open_artifact(state, artifact, revision, target)
end

---@param state ForgeHarnessViewState
function M.browse_artifacts(state)
  local session_id, generation = state.session.id, client.host_get_generation()
  local artifact_list = vim.deepcopy(state.artifact or {})
  local current_id = state.active_plan and state.active_plan.id
  table.sort(artifact_list, function(left, right)
    if (left.id == current_id) ~= (right.id == current_id) then return left.id == current_id end
    return (left.updated_at_ms or 0) > (right.updated_at_ms or 0)
  end)
  local option_list = vim.tbl_map(function(artifact)
    local title = artifact.title and artifact.title ~= "" and artifact.title or "[unnamed plan]"
    return { label = title, detail = artifact.state or "unknown", value = artifact }
  end, artifact_list)
  picker_host.choose(state, "Select Artifact", nil, option_list, function(artifact)
    if not artifact or not state.session or state.session.id ~= session_id
      or client.host_get_generation() ~= generation then return end
    M.open_artifact(state, artifact)
  end, { empty_text = "This session has no artifacts." })
end

function M.open_artifact_picker(target_state)
  local state = target_state or session.harness
  local status = state.status
  if status and status.kind == "awaiting_plan_review" then
    M.open_artifact(state, { id = status.plan_id })
    return
  end
  local active = state.active_plan
  if active and active.state == "awaiting_review" then
    M.open_artifact(state, active)
    return
  end
  M.browse_artifacts(state)
end

local function select_agent_timeline(state, target_run_id, navigation, exchange_id)
  local previous_run_id, previous_exchange_id = state.selected_agent_run_id, state.selected_agent_exchange_id
  state.selected_agent_run_id = target_run_id
  state.selected_agent_exchange_id = exchange_id
  -- Keep the composer eligibility aligned with the transcript after a failed selection.
  local function selection_settled(outcome, detail)
    local failure = type(outcome) == "string" and outcome or (outcome == false and (detail or true)) or nil
    if not failure or state.selected_agent_run_id ~= target_run_id
      or state.selected_agent_exchange_id ~= exchange_id then return end
    state.selected_agent_run_id = previous_run_id
    state.selected_agent_exchange_id = previous_exchange_id
    winbar.render(state)
  end
  if state.transcript_view then
    local immediate = state.transcript_view.select_agent(target_run_id, selection_settled, navigation, exchange_id)
    if type(immediate) == "string" then selection_settled(immediate) end
  end
  winbar.render(state)
end

---Inspect one child timeline or return to Main.
---@param selector string
---@param navigation? HarnessTimelineNavigation
function M.select_agent(selector, navigation, target_state)
  local state = target_state or session.harness
  local run_id
  if selector:lower() ~= "main" then
    local run, resolve_error = require("forge.views.harness.agent_catalog").resolve(state, selector)
    if not run then
      notifications.warn(resolve_error or ("No child agent matches " .. selector), "Harness agent")
      return
    end
    run_id = run.id
    if run.parent_exchange then
      select_agent_timeline(state, run_id, navigation, run.parent_exchange)
      return
    end
  end
  select_agent_timeline(state, run_id, navigation)
end

---Follow a saved child assignment to the exact exchange it records.
---@param session_id string
---@param exchange_id string
function M.select_agent_exchange(session_id, exchange_id)
  select_agent_timeline(session.harness, session_id, "follow", exchange_id)
end

function M.open_agent_picker(target_state)
  local state = target_state or session.harness
  require("forge.views.harness.agent_picker").open({
    host = picker_host.for_session(state),
    state_provider = function() return state end,
    on_select = function(run_id, run)
      if run then select_agent_timeline(state, run_id, nil, run.parent_exchange)
      else M.select_agent(run_id or "main", nil, state) end
    end,
  })
end

---@param delta integer
function M.jump_prompt(delta)
  local state = session.harness
  if vim.api.nvim_get_current_buf() ~= state.transcript_buf then
    if not (state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win)) then return end
    vim.api.nvim_set_current_win(state.transcript_win)
  end
  if state.transcript_view then state.transcript_view.navigate_prompt(delta < 0) end
end

function M.toggle_activity()
  local state = session.harness
  if vim.api.nvim_get_current_buf() ~= state.transcript_buf then
    if not (state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win)) then return end
    vim.api.nvim_set_current_win(state.transcript_win)
  end
  if state.transcript_view and state.transcript_view.toggle_heading(vim.api.nvim_get_current_win()) then return end
end

---Locate the row in the attached transcript, including answers still streaming.
---@param message ForgeInlineMessageLink
---@param transcript table
local function message_row(message, transcript)
  local exchange = message.exchange_id
  local sequence = transcript.sequence
  local function row(id)
    local node = sequence.node[id]
    if not node or node.entry.row_count == 0 then return end
    local _, offset = sequence:position(id)
    return require("forge.buffer").physical_row(transcript, offset) + 1
  end
  if message.target then
    return row(exchange .. ":" .. message.target) or row(exchange .. ":prompt")
  end
  -- Live and saved answers share the provider turn's content block identity.
  local item, turn = message.stream_id:match("^message:((.+):message:%d+)$")
  if turn then return row(turn .. ":content:" .. item) end
end

---@param message ForgeInlineMessageLink
---@param source integer
local function discussion_destination(message, source)
  local buffer = vim.api.nvim_win_get_buf(source)
  local function focus(window, transcript)
    if not vim.api.nvim_win_is_valid(source) or vim.api.nvim_win_get_buf(source) ~= buffer
      or not window or not vim.api.nvim_win_is_valid(window)
      or vim.api.nvim_win_get_tabpage(window) ~= vim.api.nvim_get_current_tabpage()
      or vim.api.nvim_win_get_buf(window) ~= transcript.buffer then return end
    local jump = require("forge.infra.jump")
    jump.link(window, jump.push(source))
    vim.api.nvim_set_current_win(window)
    local row = message_row(message, transcript)
    if not row then return end
    vim.api.nvim_win_set_cursor(window, { row, 0 })
    vim.cmd("normal! zvzz")
  end
  local function live(state)
    local transcript_view = state.transcript_view
    if not transcript_view then return end
    local selected = vim.api.nvim_get_current_win()
    local function reveal()
      if state.transcript_view ~= transcript_view or vim.api.nvim_get_current_win() ~= selected then return end
      focus(state.transcript_win, transcript_view.transcript)
    end
    if transcript_view.timeline_key ~= "main" or state.selected_agent_run_id then
      M.select_agent("main", nil, state)
      transcript_view.sync(reveal)
    elseif transcript_view.ready then
      reveal()
    else
      transcript_view.when_rendered(function(rendered)
        if rendered then vim.schedule(reveal) end
      end)
    end
  end
  return { open_mode = "tab", on_open = live, on_saved = function(view)
    focus(assert(view.destination).window, view.transcript)
  end }
end

---Open the discussion that owns the selected message.
---@param message ForgeInlineMessageLink
---@param window integer
function M.open_discussion(message, window)
  session_navigation.resume(message.session_id, discussion_destination(message, window))
end

return M
