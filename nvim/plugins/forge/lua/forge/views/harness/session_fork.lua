local rpc = require("forge.rpc")
local M = {}
local client = require("forge.client")
local exchange_picker = require("forge.views.harness.exchange_picker")
local notifications = require("forge.infra.notifications")
local perf = require("forge.infra.perf")
local picker = require("forge.views.picker")

---Check whether Harness can fork without a selected checkpoint.
---@param capability? { live_fork?: boolean, native_fork?: boolean }
---@return boolean
function M.supported(capability)
  return capability ~= nil and (capability.live_fork == true or capability.native_fork == true)
end

---@class ForgeSessionForkBoundary
---@field id string
---@field turn_id string

---@param id string
---@param options {name?: string, aside?: boolean, exchange_id?: string, turn_id?: string, attachment: ForgeHarnessAttachmentRequest}
---@param callback fun(result?: table, failure?: string)
local function dispatch(id, options, callback)
  local params = vim.tbl_extend("force", options, { session_id = id })
  local started = perf.now()
  rpc.session.fork(id, params, function(result, failure)
    if failure then
      perf.event("harness", "harness.fork.failed", {
        ms = perf.elapsed_ms(started), source_session_id = id, error = tostring(failure),
      })
    else
      local performance = result and result.fork_performance or {}
      perf.event("harness", "harness.fork.complete", {
        ms = perf.elapsed_ms(started), broker_ms = performance.total_ms,
        source_session_id = id, child_session_id = result and result.session and result.session.id,
      })
      for _, timing in ipairs(performance.timing or {}) do
        perf.event("harness", "harness.fork.phase", {
          phase = timing.phase, ms = timing.duration_ms, source_session_id = id,
        })
      end
    end
    callback(result, failure)
  end)
end

---@class ForgeSessionForkOpening
---@field name? string
---@field aside? boolean
---@field exchange_id? string
---@field turn_id? string
---@field workspace? string
---@field source_state? ForgeHarnessPresentationState
---@field source_window? integer Transcript window to return to through the jump list.
---@field current fun(): boolean
---@field refused? fun()
---@field opened? fun(state: ForgeHarnessPresentationState, result: table)

---Reserve and attach a child from any live or saved source.
---@param id string
---@param options ForgeSessionForkOpening
function M.open(id, options)
  local navigation = require("forge.views.harness.session_navigation")
  local session_open = require("forge.views.harness.session_open")
  local generation = client.host_get_generation()
  local window = options.source_window
  if window and vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_tabpage(window) == vim.api.nvim_get_current_tabpage() then
    vim.api.nvim_win_call(window, function() vim.cmd("normal! m'") end)
  end
  local pending = navigation.begin_new(options.name, "tab", false, "fork")
  local startup = require("forge.harness_startup_log").begin({ workspace = options.workspace, operation = "fork" })
  pending.state.startup_trace = startup
  startup.mark("layout.ready")
  local requested = session_open.attachment(pending.state.transcript_win)
  startup.mark("session.fork.dispatch")
  dispatch(id, { name = options.name ~= "" and options.name or nil, aside = options.aside,
    exchange_id = options.exchange_id, turn_id = options.turn_id, attachment = requested }, function(result, failure)
    startup.mark("session.fork.received", { error = failure, session_id = result and result.session and result.session.id })
    local current_host = generation == client.host_get_generation()
    if not current_host or not options.current() then failure = failure or "The source session changed before the fork completed"
    elseif not failure and (not result or not session_open.bind_attachment(result, requested)) then
      failure = "Harness returned a document for a different fork"
    end
    if failure then
      if current_host then session_open.release_attachment(result, requested) end
      startup.finish("failed", { error = failure })
      if options.refused then options.refused() end
      navigation.fail_pending(pending, failure, "Harness fork")
      return
    end
    local state = navigation.open_fork(result, pending, options.source_state)
    if not state then
      session_open.release_attachment(result, requested)
      startup.finish("closed_before_ready")
    else
      if vim.trim(options.name or "") == "" then
        state.pending_fork_rename = result.session.name
      end
      if options.opened then options.opened(state, result) end
    end
  end)
end

---@class ForgeSessionForkPicker
---@field id string
---@field owner? string
---@field host fun(): table
---@field current fun(): boolean
---@field preview? fun(): ForgeHarnessExchangePreview?
---@field refused? fun()
---@field choose fun(boundary: ForgeSessionForkBoundary)

---@param options ForgeSessionForkPicker
function M.pick_exchange(options)
  local generation = client.host_get_generation()
  local function current()
    return options.current() and client.host_get_generation() == generation
  end
  rpc.session.fork_turn_list(options.id, {}, function(rows, failure)
    if not current() then return end
    if failure then
      if options.refused then options.refused() end
      notifications.error(failure, "Harness fork")
      return
    end
    local choices, selected = {}, nil
    exchange_picker.append(choices, rows or {}, function(exchange)
      return {
        value = { id = exchange.id, turn_id = exchange.turn_id },
        unavailable = exchange.fork_unavailable,
        disabled_reason = exchange.fork_unavailable,
      }
    end)
    for index = #choices, 1, -1 do
      if not choices[index].disabled_reason then selected = index break end
    end
    local preview = options.preview and options.preview()
    picker.open({
      owner = options.owner,
      host = options.host(),
      height_ratio = 0.3,
      page_list = { {
        id = "Fork at",
        title = "Fork at",
        option_list = choices,
        selected_index = selected or #choices,
        wrap_selection = false,
        column_headers = { "Time", "Checkpoint", "Details" },
        flexible_column = 3,
        empty_text = "This session has no finished exchanges available to fork.",
      } },
      on_change = preview and function(context)
        local destination = context.option and context.option.value
        preview.show(destination and destination.id, context.preview_height)
      end,
      on_dispose = preview and preview.close,
      on_confirm = function(result)
        local boundary = result.option.value
        if current() and boundary.id and boundary.turn_id then options.choose(boundary) end
      end,
    })
  end)
end

return M
