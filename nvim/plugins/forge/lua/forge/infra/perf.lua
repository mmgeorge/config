---@alias ForgePerfScope "diff"|"harness"

---@class ForgePerfScopeConfig
---@field enabled boolean
---@field info? boolean Record sparse Harness diagnostics at Info and Trace.
---@field log_path string?

---@class ForgePerfConfig
---@field diff ForgePerfScopeConfig
---@field harness ForgePerfScopeConfig

---@class ForgePerfModule
---@field options ForgePerfConfig
---@field sequence table<ForgePerfScope, integer>
---@field rejected_record_count table<ForgePerfScope, integer>
local M = {}
local LOG_OPTIONS = { rotation_bytes = 100 * 1024 * 1024, segments = 10, queue_records = 4096, queue_bytes = 1024 * 1024 }
local INFO_EVENTS = { ["ui.render"] = 100, ["ui.buffer.patch"] = 100, ["ui.loop_lag"] = 250,
  ["plan.review.open_ready"] = 100, ["ui.queue.rejected"] = 0, ["ui.queue.recovered"] = 0 }
local info_windows = {}
local views = {}
local METADATA_FIELD = {
  buf = true, line_count = true, cursor_row = true, cursor_col = true, viewport_top = true,
  ms = true, elapsed_ms = true, duration_ms = true, count = true, rows = true, bytes = true, spans = true,
  retained_buffer = true, open_setup_ms = true, response_setup_ms = true, response_ms = true,
  render_ms = true, snapshot_layout_ms = true, buffer_setup_ms = true, source_reset_ms = true,
  apply_wait_ms = true, buffer_apply_ms = true,
  fold_layout_ms = true, source_layout_ms = true, comment_layout_ms = true, comment_buffer_ms = true,
  source_paint_ms = true, answer_layout_ms = true, commands_ms = true,
  source_bytes = true, result_bytes = true, file_count = true,
  added = true, deleted = true, phase = true, source = true, operation = true, operation_id = true,
  request_id = true, session_id = true, provider = true, method = true, event_type = true,
  command_id = true, turn_id = true, outcome = true,
  status = true, code = true, enabled = true, cached = true, cancelled = true, generation = true,
  revision = true, queue_bytes = true, queue_count = true,
  span_id = true,
  document = true, text_edits = true, metadata_edits = true,
  preflight_ms = true, view_capture_ms = true,
  sequence_and_folds_ms = true, text_diff_ms = true, text_ms = true, metadata_ms = true,
  view_restore_ms = true,
  buffer_api_ms = true, editable_callback_ms = true, editable_callback_count = true,
  slices = true, maximum_ms = true, maximum_prepare_ms = true, maximum_commit_ms = true,
  dropped = true,
  entry_id = true, reservation_id = true, reason = true, suppressed = true,
}
M.rejected_record_count = { diff = 0, harness = 0 }
local saturation_reported = { diff = false, harness = false }
local loop_timer
local update_loop_watch

M.options = {
  diff = { enabled = false, log_path = nil },
  harness = { enabled = false, info = false, log_path = nil },
}
M.sequence = { diff = 0, harness = 0 }

---@param options? {diff?: ForgePerfScopeConfig, harness?: ForgePerfScopeConfig}
function M.setup(options)
  M.options = vim.tbl_deep_extend("force", vim.deepcopy(M.options), options or {})
  if not M.options.harness.info then info_windows = {} end
  update_loop_watch()
end

---@param options table?
function M.configure_from_forge_options(options)
  options = options or {}
  M.setup({
    diff = {
      enabled = options.diff_logging == true,
      log_path = options.diff_log_path,
    },
    harness = {
      enabled = options.log_level == "trace",
      info = options.log_level == "info" or options.log_level == "trace",
      log_path = options.harness_log_path,
    },
  })
end

---@return integer
function M.now()
  local uv = vim.uv or vim.loop
  return uv.hrtime()
end

---@param started integer
---@param finished? integer
---@return number
function M.elapsed_ms(started, finished)
  local elapsed = (finished or M.now()) - started
  return math.floor((elapsed / 1000000) * 1000 + 0.5) / 1000
end

---@param scope ForgePerfScope
---@return ForgePerfScopeConfig
local function scope_options(scope)
  return M.options[scope]
end

---@param scope ForgePerfScope
---@return boolean
function M.enabled(scope)
  return scope_options(scope).enabled == true
end

---Cheap outer-boundary timing is enabled at Info; detailed phases remain Trace-only.
function M.timing_enabled()
  return M.options.harness.info or M.enabled("harness")
end

---Track only displayed Harness views; hidden views do not need a loop watcher.
function M.watch_view(buf, session_id)
  if not vim.api.nvim_buf_is_valid(buf) then return end
  if views[buf] then
    if views[buf] ~= session_id then views[buf] = session_id update_loop_watch() end
    return
  end
  views[buf] = session_id
  vim.api.nvim_create_autocmd({ "BufWinEnter", "BufWinLeave", "BufWipeout" }, {
    buffer = buf, callback = function(args)
      if args.event == "BufWipeout" then views[buf] = nil end
      vim.schedule(update_loop_watch)
    end,
  })
  update_loop_watch()
end

---Only fixed event names can allocate aggregation state. No user text is accepted.
function M.diagnostic(event, payload)
  local threshold = INFO_EVENTS[event]
  if not threshold or not M.options.harness.info then return end
  local elapsed = payload.elapsed_ms or 0
  if elapsed < threshold then return end
  local now = M.now()
  local previous = info_windows[event]
  if previous and now - previous.at < 10e9 then
    previous.count = previous.count + 1
    previous.maximum = math.max(previous.maximum, elapsed)
    return
  end
  local fields = M.payload(payload)
  fields.suppressed = previous and previous.count or 0
  fields.maximum_ms = math.max(elapsed, previous and previous.maximum or 0)
  info_windows[event] = { at = now, count = 0, maximum = 0 }
  M.event("harness", event, fields, true)
end

---@param scope ForgePerfScope
---@return string
function M.log_path(scope)
  local options = scope_options(scope)
  if options.log_path and options.log_path ~= "" then return options.log_path end
  return vim.fs.joinpath(vim.fn.stdpath("cache"), "forge", scope .. "-perf.log")
end

---@param scope ForgePerfScope
---@param err any
local function notify_write_error(scope, err)
  pcall(vim.schedule, function()
    vim.notify("Forge " .. scope .. " perf log failed: " .. tostring(err), vim.log.levels.WARN, { title = "Forge" })
  end)
end

---@param scope ForgePerfScope
---@return ForgeJsonlLog
local function scope_writer(scope)
  return require("forge.infra.jsonl_log").new(function() return M.log_path(scope) end,
    function(failure) notify_write_error(scope, failure) end, LOG_OPTIONS)
end
local writer = { diff = scope_writer("diff"), harness = scope_writer("harness") }

---@param scope ForgePerfScope
---@param record table
---@return "queued"|"saturated"
local function append_record(scope, record)
  if writer[scope].append(record) then
    saturation_reported[scope] = false
    return "queued"
  end
  M.rejected_record_count[scope] = M.rejected_record_count[scope] + 1
  if not saturation_reported[scope] then
    saturation_reported[scope] = true
    notify_write_error(scope, "diagnostic queue saturated; inspect rejected_record_count")
  end
  return "saturated"
end

---@param payload table
---@return table
function M.payload(payload)
  if type(payload) ~= "table" then return {} end
  local record = {}
  for key, value in pairs(payload) do
    if METADATA_FIELD[key] then
      local kind = type(value)
      if kind == "string" then record[key] = value:sub(1, 256)
      elseif kind == "boolean" or kind == "number" then record[key] = value end
    end
  end
  return record
end

---@param scope ForgePerfScope
---@param event string
---@param payload table?
---@param info? boolean Internal sparse-diagnostic admission after filtering.
---@return "queued"|"saturated"|"disabled"
function M.event(scope, event, payload, info)
  if not M.enabled(scope) and not (info and M.options.harness.info) then return "disabled" end
  M.sequence[scope] = M.sequence[scope] + 1
  local record = M.payload(payload or {})
  record.seq = M.sequence[scope]
  record.scope = scope
  record.event = event:sub(1, 256)
  record.time = os.date("%Y-%m-%d %H:%M:%S")
  record.kind = "forge.infra.perf"
  if info then record.level = "info" end
  record.pid = vim.fn.getpid()
  record.monotonic_us = math.floor(M.now() / 1000)
  return append_record(scope, record)
end

update_loop_watch = function()
  if loop_timer then loop_timer:stop() loop_timer:close() loop_timer = nil end
  if not M.timing_enabled() then return end
  local visible
  for buf, session_id in pairs(views) do
    if vim.api.nvim_buf_is_valid(buf) and #vim.fn.win_findbuf(buf) > 0 then visible = session_id break end
  end
  if not visible then return end
  local timer = assert(vim.uv.new_timer())
  loop_timer = timer
  local previous = M.now()
  timer:start(250, 250, vim.schedule_wrap(function()
    if loop_timer ~= timer then return end
    local now = M.now()
    local delay = (now - previous) / 1e6 - 250
    previous = now
    if M.enabled("harness") then
      if delay >= 100 then M.event("harness", "ui.loop_lag", { elapsed_ms = delay, session_id = visible }) end
    else M.diagnostic("ui.loop_lag", { elapsed_ms = delay, session_id = visible }) end
  end))
end

--- Measures a synchronous UI boundary without recording callback arguments or results.
---@param scope ForgePerfScope
---@param event string
---@param payload table?
---@param callback fun(): any
---@return any ...
function M.trace(scope, event, payload, callback)
  if not M.enabled(scope) then return callback() end
  local started = M.now()
  local fields = M.payload(payload or {})
  fields.span_id = tostring(M.sequence[scope] + 1)
  fields.phase = "begin"
  M.event(scope, event, fields)
  local result = { n = 0 }
  local function capture(...)
    result = { n = select("#", ...), ... }
  end
  capture(pcall(callback))
  fields.phase = "end"
  fields.status = result[1] and "ok" or "error"
  fields.elapsed_ms = M.elapsed_ms(started)
  M.event(scope, event, fields)
  if not result[1] then error(result[2], 0) end
  return (table.unpack or unpack)(result, 2, result.n)
end

return M
