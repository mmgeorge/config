local AgentPicker = {}

local agent_catalog = require("forge.views.harness.agent_catalog")
local agent_summary = require("forge.render.harness.agent_summary")
local config = require("forge.infra.config")
local picker = require("forge.views.picker")
local model_options = require("forge.views.harness.model_options")

local active = nil
local build_spec
local refresh
local stop_timer

---@param instance table
---@param action string
---@param context table
local function edit_message(instance, action, context)
  local run = context.option and context.option.value.run
  if not run then return end
  instance.editing = true
  local state = instance.state_provider()
  local session = state.session
  local selection = run.selection or {}
  local summary = state.agent and (state.agent.summary or {})[run.id]
  local target = session and {
    kind = "turn", session_id = session.id, turn_id = summary and summary.latest_exchange_id,
    workspace = session.workspace or vim.fn.getcwd(), session = state, child_id = run.id,
    provider = selection.provider,
    selection = { model = selection.model, effort = selection.reasoning_effort,
      service_tier = selection.service_tier, context_window = selection.context_window },
    is_current = function()
      if active ~= instance or not instance.editing or instance.state_provider() ~= state then return false end
      return vim.iter((state.agent and state.agent.run) or {}):any(function(candidate) return candidate.id == run.id end)
    end,
  }
  local sending = false
  picker.update({
    owner = "agent", host = instance.host, initial_input_kind = "other",
    page_list = { {
      id = "agent-message", title = (action == "message" and "Message " or "Follow up with ") .. agent_summary.label(run),
      allow_input = true, input_height = 5, column_headers = { "Action", "Details" }, prompt_target = target,
      option_list = { { id = action, label = action == "message" and "Informational message" or "Follow-up assignment",
        input_kind = "other", detail = action == "message" and "Tries the running assignment, then queues undelivered messages in order. An idle child stays idle."
          or "Queued for this child's next turn. Retains only its own conversation history." } },
    } },
    on_confirm = function(result)
      if sending or result.text == nil then return false end
      local function complete(failure, outcome)
        sending = false
        if failure or active ~= instance or not picker.is_open("agent") then return end
        if action == "message" and outcome then
          instance.message_by_run_id[run.id] = { outcome = outcome, exchange_id = target and target.turn_id }
        end
        instance.editing = false
        picker.update(build_spec(instance))
      end
      if target and result.draft and instance.on_draft then
        sending = true
        instance.on_draft(action, run.id, result.draft, target, complete)
      else
        instance.on_action(action, run.id, result.text)
        complete()
      end
      return false
    end,
    on_close = function()
      stop_timer(instance)
      if active == instance then active = nil end
    end,
  })
end

---@param instance table
stop_timer = function(instance)
  if not instance.timer then return end
  instance.timer:stop()
  instance.timer:close()
  instance.timer = nil
end

local terminal_after_interrupt = { cancelled = true, interrupted = true }

--- How long an interrupt's outcome stays in its row while the child's state is unchanged,
--- matching how long a warning notice shows.
AgentPicker.interrupt_notice_ms = 3000

--- Identify the child state an interrupt outcome describes; a follow-up changes it.
---@param status string The child's current status.
---@param summary table? The child's summary, whose run count a follow-up raises.
---@return string
local function interrupt_outcome_key(status, summary)
  return status .. "#" .. tostring(summary and summary.exchange_count or "")
end

--- Describe a picker interrupt the row has not yet shown settling, or nil once it has.
---
--- A child keeps drawing its running state until the host has applied every event it produced
--- before the interrupt, so the row says that the interrupt was requested instead of looking
--- ignored. A refusal, or a child that finished on its own first, describes the state the child
--- had then: the note leaves the row when that state changes, as when a follow-up starts the
--- child again, or once the notice period has passed.
---@param interrupt table? The picker's record of the interrupt sent for this child.
---@param status string The child's current status.
---@param summary table? The child's summary.
---@return string? note
local function interrupt_note(interrupt, status, summary)
  if not interrupt then return nil end
  local outcome_key = interrupt_outcome_key(status, summary)
  if not interrupt.outcome then
    if interrupt.failure then
      interrupt.outcome = "Interrupt failed: " .. interrupt.failure
    elseif agent_summary.is_active(status) then
      return "Cancelling"
    elseif terminal_after_interrupt[status] then
      return nil
    else
      interrupt.outcome = "Finished before the interrupt reached it"
    end
    interrupt.outcome_key = outcome_key
    interrupt.outcome_at_ms = vim.uv.now()
  end
  if outcome_key ~= interrupt.outcome_key
    or vim.uv.now() - interrupt.outcome_at_ms >= AgentPicker.interrupt_notice_ms then
    return nil
  end
  return interrupt.outcome
end

---@param instance table
---@param run table
local function interrupt_run(instance, run)
  local state = instance.state_provider()
  local status = agent_summary.status(run, (state.agent.summary or {})[run.id])
  if not agent_summary.is_active(status) then
    instance.interrupt_by_run_id[run.id] = { failure = agent_summary.label(run) .. " is not running" }
    refresh(instance)
    return
  end
  local interrupt = {}
  instance.interrupt_by_run_id[run.id] = interrupt
  refresh(instance)
  instance.on_action("interrupt", run.id, nil, function(failure_message)
    if instance.interrupt_by_run_id[run.id] ~= interrupt then return end
    interrupt.failure = failure_message
    refresh(instance)
  end)
end

---@param instance table
---@param state table
---@param selected_run_id string?
---@return table[]
---@return integer
local function option_list(instance, state, selected_run_id)
  local result = {
    { id = "main", value = { kind = "main" }, label = "Main", detail = "Parent conversation", columns = { "Main", "—", "Parent conversation" } },
  }
  -- The host stamps running clocks in epoch milliseconds; whole seconds would shift every
  -- duration by up to a second against the status row that counts the same clock.
  local seconds, microseconds = vim.uv.gettimeofday()
  local now_ms = seconds * 1000 + math.floor(microseconds / 1000)
  for _, group in ipairs({
    { title = "Running", run_list = agent_catalog.run_list(state, true) },
    { title = "Done", run_list = agent_catalog.run_list(state, false) },
  }) do
    for _, run in ipairs(group.run_list) do
      local summary = (state.agent.summary or {})[run.id]
      local detail = agent_summary.status_detail(run, summary, now_ms)
      -- A follow-up's run counts only its own tools, so the row also keeps every run's tally.
      if summary and type(summary.run_tool_label) == "string" then
        detail = detail .. " · " .. summary.run_tool_label .. " across " .. tostring(summary.exchange_count) .. " runs"
      end
      local message = instance.message_by_run_id[run.id]
      if message and message.exchange_id == (summary and summary.latest_exchange_id) then
        local label = ({
          steered = "Message accepted by provider",
          pending = "Message queued",
          unconfirmed = "Message delivery unconfirmed",
        })[message.outcome]
        if label then detail = label .. " · " .. detail end
      else
        instance.message_by_run_id[run.id] = nil
      end
      local note = interrupt_note(instance.interrupt_by_run_id[run.id], agent_summary.status(run, summary), summary)
      if note then
        detail = note .. " · " .. detail
      else
        instance.interrupt_by_run_id[run.id] = nil
      end
      result[#result + 1] = {
        id = "run:" .. run.id,
        value = { kind = "run", run = run },
        label = agent_summary.label(run),
        detail = detail,
        section = group.title,
      }
      local entry = result[#result]
      local selection = run.selection or {}
      local catalog = state.model_provider == selection.provider and state.model_list or {}
      local settings = { entry.detail }
      if type(selection.provider) == "string" then settings[#settings + 1] = selection.provider end
      if model_options.concrete(selection.model) then
        settings[#settings + 1] = model_options.label(catalog, selection.model)
      end
      if type(selection.reasoning_effort) == "string" then
        settings[#settings + 1] = "Thinking " .. selection.reasoning_effort
      end
      if type(selection.service_tier) == "string" then settings[#settings + 1] = selection.service_tier end
      entry.columns = { entry.label, run.definition or "", table.concat(settings, " · ") }
    end
  end
  local initial = 1
  for index, entry in ipairs(result) do
    if entry.value.run and entry.value.run.id == selected_run_id then initial = index end
    entry.key = config.options.picker.session_keys[index]
  end
  return result, initial
end

---@param instance table
---@return table
build_spec = function(instance)
  local state = instance.state_provider()
  local entries, initial = option_list(instance, state, state.selected_agent_run_id)
  return {
    owner = "agent",
    host = instance.host,
    page_list = {
      {
        id = "agents",
        title = "Agents · model tools " .. (state.subagent_tools == true and "On" or "Off"),
        column_headers = { "Timeline", "Agent", "Status" },
        option_list = entries,
        selected_index = initial,
      },
    },
    action_list = instance.on_action and {
      { id = "message", key = "<C-g>", desc = "Send informational message", callback = function(context) edit_message(instance,"message",context) end },
      { id = "followup", key = "<C-f>", desc = "Queue follow-up assignment", callback = function(context) edit_message(instance,"followup",context) end },
      { id = "interrupt", key = "<C-x>", desc = "Interrupt selected child", callback = function(context)
        local run = context.option and context.option.value.run
        if run then interrupt_run(instance, run) end
      end },
      { id = "interrupt-all", key = "<C-a>", desc = "Interrupt all children", callback = function() instance.on_action("interrupt_all") end },
      { id = "tools", key = "<C-t>", desc = "Toggle root model delegation tools", callback = function() instance.on_action("tools") end },
    } or {},
    on_confirm = function(result)
      stop_timer(instance)
      if active == instance then active = nil end
      local item = result.option.value
      instance.on_select(item.run and item.run.id or nil)
    end,
    on_close = function()
      stop_timer(instance)
      if active == instance then active = nil end
      if instance.on_close then instance.on_close() end
    end,
  }
end

---@param instance table
refresh = function(instance)
  if active ~= instance or instance.editing or not picker.is_open("agent") then return end
  picker.update(build_spec(instance))
end

---@class ForgeAgentPickerOptions
---@field host table
---@field state_provider fun(): table
---@field on_select fun(run_id: string?)
---@field on_action? fun(action: string, run_id: string?, message: string?, complete: fun(error?: string)?)
---@field on_draft? fun(action: string, run_id: string, draft: ForgePromptDraft, target: ForgeTurnPromptTarget, complete: fun(error?: string, outcome?: string))
---@field on_close? fun()

---@param options ForgeAgentPickerOptions
function AgentPicker.open(options)
  if active then
    stop_timer(active)
    active = nil
  end
  local instance = {
    host = options.host,
    state_provider = options.state_provider,
    on_select = options.on_select,
    on_action = options.on_action,
    on_draft = options.on_draft,
    on_close = options.on_close,
    interrupt_by_run_id = {},
    message_by_run_id = {},
    timer = vim.uv.new_timer(),
  }
  active = instance
  picker.open(build_spec(instance))
  instance.timer:start(1000, 1000, function()
    vim.schedule(function() refresh(instance) end)
  end)
end

function AgentPicker.refresh()
  if active then refresh(active) end
end

function AgentPicker.close()
  if active then stop_timer(active) end
  active = nil
  if picker.is_open("agent") then picker.close(true) end
end

function AgentPicker._state_for_test()
  return active
end

return AgentPicker
