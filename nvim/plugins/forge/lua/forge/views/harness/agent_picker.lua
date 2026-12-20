local AgentPicker = {}

local agent_catalog = require("forge.views.harness.agent_catalog")
local agent_summary = require("forge.render.harness.agent_summary")
local config = require("forge.infra.config")
local picker = require("forge.views.picker")
local model_options = require("forge.views.harness.model_options")

local active = nil
---@param instance table
local function stop_timer(instance)
  if not instance.timer then return end
  instance.timer:stop()
  instance.timer:close()
  instance.timer = nil
end

---@param state table
---@param selected_run_id string?
---@return table[]
---@return integer
local function option_list(state, selected_run_id)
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
local function build_spec(instance)
  local state = instance.state_provider()
  if instance.history then
    -- Keep live observations authoritative for runs present in both views.
    local agent = { run = {}, summary = vim.tbl_extend("force", {}, instance.history.summary or {}, (state.agent or {}).summary or {}) }
    local seen = {}
    for _, source in ipairs({ state.agent or {}, instance.history }) do
      for _, runs in ipairs({ source.run or {}, source.observed or {} }) do
        for _, run in ipairs(runs) do
          if not seen[run.id] then
            seen[run.id] = true
            agent.run[#agent.run + 1] = run
          end
        end
      end
    end
    state = setmetatable({ agent = agent }, { __index = state })
  end
  local entries, initial = option_list(state, state.selected_agent_run_id)
  return {
    owner = "agent",
    host = instance.host,
    page_list = {
      {
        id = "agents",
        title = "Agents",
        column_headers = { "Timeline", "Agent", "Status" },
        option_list = entries,
        selected_index = initial,
      },
    },
    on_confirm = function(result)
      stop_timer(instance)
      if active == instance then active = nil end
      local item = result.option.value
      instance.on_select(item.run and item.run.id or nil, item.run)
    end,
    on_close = function()
      stop_timer(instance)
      if active == instance then active = nil end
      if instance.on_close then instance.on_close() end
    end,
  }
end

---@param instance table
local function refresh(instance)
  if active ~= instance or not picker.is_open("agent") then return end
  picker.update(build_spec(instance))
end

---@class ForgeAgentPickerOptions
---@field host table
---@field state_provider fun(): table
---@field on_select fun(run_id: string?, run: table?)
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
    on_close = options.on_close,
    timer = vim.uv.new_timer(),
  }
  active = instance
  picker.open(build_spec(instance))
  local state = instance.state_provider()
  local id = state.session and state.session.id
  if id then
    local epoch = state.runtime_epoch
    local client = require("forge.client")
    local generation = client.host_get_generation()
    require("forge.rpc").active.agent_history_list(id, {}, function(history, failure)
      if active ~= instance or not state.session or state.session.id ~= id
        or state.runtime_epoch ~= epoch or client.host_get_generation() ~= generation then return end
      if failure then
        require("forge.infra.notifications").error(failure, "Harness agents")
        return
      end
      instance.history = history
      refresh(instance)
    end)
  end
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
