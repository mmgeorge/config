local rpc = require("forge.rpc")
local session = require("forge.session")
local picker = require("forge.views.picker")
local notifications = require("forge.infra.notifications")
local M = {}
local client = require("forge.client")
local replica = require("forge.buffer")
local input = require("forge.input")
local perf = require("forge.infra.perf")
local diagnostic = require("forge.views.harness.diagnostic")
local buffer_view = require("forge.buffer_view")
local layout = require("forge.views.harness.layout")
local exchange_preview_namespace = vim.api.nvim_create_namespace("forge.harness.exchange_preview")

---@class ForgeHarnessExchangePreview
---@field show fun(exchange_id: string?, height: integer)
---@field close fun()

-- A displayed transcript synchronizes on every wake: the host's output window already paces
-- streamed text, and one request in flight absorbs the wakes that arrive during it. A timer here
-- only added latency, and on Windows a sub-tick delay rounds up to a whole 15.6 ms tick.
-- A transcript that no window of the current tab page shows still has to stay within the host's
-- retained patch history, but nobody watches it, so it synchronizes once a second and leaves the
-- main loop to the session on screen. Entering its tab page synchronizes it at once.
local hidden_refresh_interval_ns = 1e9
function M.open(options, callback)
  local startup = options.startup_trace
  if startup then startup.mark("document.open.begin") end
  local loading_namespace = vim.api.nvim_create_namespace("ForgeHarnessLoading" .. options.transcript_buffer)
  local loading_mark = {}
  local function clear_loading()
    if vim.api.nvim_buf_is_valid(options.transcript_buffer) then
      vim.api.nvim_buf_clear_namespace(options.transcript_buffer, loading_namespace, 0, -1)
    end
    loading_mark = {}
  end
  local attachment = options.attachment
  options.attachment = nil
  local requested = attachment and attachment.request
  local identity = requested and requested.document_id
    or "harness:" .. options.session_id .. ":" .. tostring(vim.uv.hrtime())
  ---@class HarnessPresentation
  ---@field status_view HarnessStatusView
  ---@field sticky_prompt ForgeStickyPrompt
  ---@field auto_scroll_timeline boolean
  ---@field can_interrupt_steering? boolean
  ---@field runtime_epoch? string Runtime epoch of the host session owner that holds the documents,
  ---  when `options.runtime_epoch` reports one.
  local owner = { document = identity, closed = false, syncing = false, pending = false, output = {},
    auto_scroll_timeline = options.auto_scroll_timeline ~= false,
    session_id = options.session_id, host_generation = client.host_get_generation(), views = {},
    runtime_epoch = options.runtime_epoch and options.runtime_epoch() or nil,
    timeline_key = "main", timeline_view = {}, timeline_history = {}, epoch = 0 }
  ---Whether the host can still hold this presentation's documents. They live in the session owner
  ---that opened them. A new host generation starts without them, and so does the owner that
  ---replaces a failed one when its session is reopened, which reports a new runtime epoch. That
  ---replacement refuses every request for a document its predecessor held. A presentation opened
  ---before its view knew an epoch has none to compare.
  ---@return boolean
  local function host_owner_current()
    return owner.host_generation == client.host_get_generation()
      and (owner.runtime_epoch == nil or options.runtime_epoch() == owner.runtime_epoch)
  end
  local response_reveal = require("forge.views.harness.response_reveal").new(owner)
  local view_change_epoch
  local exchange_preview_update
  local function exchange_row(exchange_id)
    local transcript = owner.transcript
    for index = 0, transcript.sequence:count() - 1 do
      local block = transcript.sequence:at(index)
      if block.entry.metadata.transcript_exchange == exchange_id and not block.id:match(":separator$") then
        local _, start = transcript.sequence:position(block.id)
        return replica.physical_row(transcript, start) + 1
      end
    end
  end
  ---Callers of `owner.when_rendered` waiting for the first rendered transcript, and whether the
  ---transcript opened (`true`) or can no longer open (`false`) once that is known.
  local rendered_waiter_list, rendered_outcome = {}, nil
  ---@param rendered boolean
  local function settle_rendered(rendered)
    if rendered_outcome == nil or not rendered then rendered_outcome = rendered end
    local waiter_list = rendered_waiter_list
    rendered_waiter_list = {}
    for _, waiter in ipairs(waiter_list) do
      waiter(rendered and not owner.closed and owner.failure == nil)
    end
  end
  local function alive()
    return not owner.closed and host_owner_current()
      and client.host_is_accepting() and options.is_alive()
  end
  local function notice(message)
    if options.notice then options.notice(message) end
  end
  local queued, active, retrying = {}, false, false
  local session_stopped = false
  local flush_diff
  local function fail(message)
    if startup then startup.finish("failed", { error = tostring(message) }) end
    local previous = owner.failure
    owner.failure = tostring(message) .. (owner.session_missing and ". The Harness session no longer exists."
      or ". Reopen Harness to retry.")
    owner.pending, owner.syncing, owner.applying, owner.highlighting, owner.selecting = false, false, false, false, false
    owner.section_inflight = {}
    clear_loading()
    if owner.transcript then owner.transcript.fold_loading = {} end
    if previous ~= owner.failure then notice(owner.failure) end
    if owner.ready and options.status_context then pcall(owner.status_view.render, owner.status_view) end
    if options.on_update then pcall(options.on_update) end
    owner.settle_selection(owner.failure)
    settle_rendered(false)
    if not owner.ready and not owner.open_failed then
      owner.open_failed = true
      pcall(callback, nil, owner.failure)
      -- The caller still owns the composer and any draft in it after a failed open, as it does
      -- after `reject_open`, so closing releases only the presentation's own state.
      vim.schedule(function() if owner.close then owner.close({ preserve_buffer = true }) end end)
    end
  end
  ---Settles the caller waiting on a deferred agent selection, if any.
  ---@param failure string?
  ---@param superseded boolean?
  function owner.settle_selection(failure, superseded)
    local waiter = owner.selection_waiter
    owner.selection_waiter = nil
    if waiter then pcall(waiter.settled, failure, superseded) end
  end
  local function guard(callback)
    local epoch = owner.epoch
    return function(...)
      if not alive() or owner.epoch ~= epoch then return end
      local ok, failure = pcall(callback, ...)
      if not ok then fail("Presentation callback failed: " .. tostring(failure)) end
    end
  end
  local function cleanup_request(params)
    return params.operation == "close" or params.operation == "close_view"
  end
  local function lifetime_request(params)
    return cleanup_request(params) or params.operation == "open_view" or params.operation == "resize"
  end
  local function valid_request(current)
    if session_stopped then return false end
    if cleanup_request(current.params) then return true end
    if not alive() or owner.failure then return false end
    if current.epoch ~= owner.epoch and not lifetime_request(current.params) then return false end
    if current.valid and not current.valid() then return false end
    -- `open` adopts the document for the whole presentation, not for the view it names. A window
    -- that shows another buffer while it is in flight, such as the session picker's preview, must
    -- not discard it, or the open callback never runs and the presentation never becomes ready.
    local view_id = current.params.operation ~= "open"
      and (current.params.view or (current.params.input and current.params.input.view))
    if view_id then
      for _, view in pairs(owner.views) do
        if view.id == view_id and view.active and vim.api.nvim_win_is_valid(view.window)
          and vim.api.nvim_win_get_buf(view.window) == options.transcript_buffer then return true end
      end
      return false
    end
    return true
  end
  local function clamp_preview()
    for window in pairs(owner.views) do
      layout.clamp_scroll(options.transcript_buffer, window)
    end
  end
  local function dispatch_next()
    if active or retrying or owner.applying then return end
    if #queued == 0 then if flush_diff then flush_diff() end return end
    while #queued > 0 and not valid_request(queued[1]) do
      local discarded = table.remove(queued, 1)
      if discarded.cancel then discarded.cancel() end
    end
    if #queued == 0 then return end
    active = true
    local current = table.remove(queued, 1)
    local started = perf.now()
    perf.event("harness", "ui.request", { phase = "begin", session_id = options.session_id,
      operation = current.params.operation, revision = current.params.revision,
      queue_count = #queued, elapsed_ms = perf.elapsed_ms(current.queued_at) })
    local function complete_request(result, failure, detail)
      local operation = current.params.operation
      local code = detail and detail.code
      local read = operation == "sync" or operation == "open" or operation == "history_before"
      -- A closed owner requires a new open. Retrying this document could never restore it.
      if (code == "session_not_found" or code == "session_not_active") and not cleanup_request(current.params) then
        owner.session_missing = true
        diagnostic.set(owner, "sync_failure", nil)
      end
      local retryable = not owner.session_missing and (code == "not_admitted"
        or (read and code ~= "invalid_state" and code ~= "invalid_request" and code ~= -32602)
        or ((not detail or code == "outcome_unknown")
          and (operation == "node" or operation == "select_agent")))
      if failure and retryable and valid_request(current) then
        diagnostic.set(owner, "sync_failure", "Retrying transcript " .. operation .. ": " .. tostring(failure),
          { owner = identity, category = "presentation", severity = "info" })
        if options.status_context then owner.status_view:render() end
        if options.on_update then options.on_update() end
        table.insert(queued, 1, current)
        retrying = true
        vim.defer_fn(function() retrying = false dispatch_next() end, 1000)
        return
      end
      if not failure and owner.sync_failure then
        diagnostic.set(owner, "sync_failure", nil)
        if options.status_context then owner.status_view:render() end
      end
      perf.event("harness", "ui.request", { phase = "end", session_id = options.session_id,
        operation = current.params.operation, revision = current.params.revision,
        elapsed_ms = perf.elapsed_ms(started), status = failure and "error" or "ok" })
      -- Requests run in order. The next sync includes this change even if a
      -- streaming notification queued the sync before the action replied.
      if not failure and (operation == "node" or operation == "diff_input") then view_change_epoch = current.epoch end
      local accepted, callback_error = pcall(perf.trace, "harness", "ui.response", {
        session_id = options.session_id, operation = current.params.operation,
        revision = current.params.revision }, function()
          if valid_request(current) then current.done(result, failure, detail)
          elseif current.cancel then current.cancel() end
        end)
      if not accepted and alive() then fail("Presentation callback failed: " .. tostring(callback_error)) end
      if failure and code == "outcome_unknown" and alive() and owner.ready then owner.sync() end
    end
    local receive = require("forge.infra.request_completion").new({
      timeout_ms = 30000, timeout_message = "Presentation response is delayed",
      complete = complete_request,
      failed = function(failure) fail("Presentation completion failed: " .. failure) end,
      finally = function() active = false dispatch_next() end,
    })
    if not host_owner_current() or not client.host_is_accepting() then
      receive(current.params.operation == "close" and {} or nil, current.params.operation ~= "close" and "Harness session owner changed" or nil)
    else
      local dispatched, failure = pcall(function()
        if options.request then options.request(current.params, receive)
        else rpc.active.document(options.session_id, current.params, receive) end
      end)
      if not dispatched then receive(nil, tostring(failure), { code = "invalid_state" }) end
    end
  end
  local function request(params, done, valid, cancel)
    if not host_owner_current() or not client.host_is_accepting() then
      done(params.operation == "close" and {} or nil, params.operation ~= "close" and "Harness session owner changed" or nil)
      return
    end
    queued[#queued + 1] = { params = params, done = done, queued_at = perf.now(), epoch = owner.epoch,
      valid = valid, cancel = cancel }
    dispatch_next()
  end
  -- Only an acknowledged profile can suppress a subsequent resize for that view.
  local acknowledged_width = {}

  ---Apply the display preference to current splits and subsequent attachments.
  ---@param enabled boolean
  function owner.set_auto_scroll(enabled)
    owner.auto_scroll_timeline = enabled
  end

  local function view_for(window)
    if not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= owner.transcript.buffer then return nil end
    local view = owner.views[window]
    if view then return view end
    view = layout.open_transcript_view(owner.transcript, window)
    owner.views[window] = view
    local width = require("forge.width").capture(window)
    request({ operation = "open_view", document = identity, view = view.id, width = width }, function(_, failure)
      if not alive() then return end
      if failure then notice(failure) return end
      acknowledged_width[view.id] = width
      owner.sync()
    end)
    return view
  end
  local function action_view(captured)
    if captured then
      for _, view in pairs(owner.views) do if view.id == captured.view then return view end end
      return nil
    end
    return view_for(vim.api.nvim_get_current_win()) or view_for(options.transcript_window)
  end
  local function current_input(view, captured, semantic)
    if not alive() or owner.failure or owner.transcript.status ~= "Applied"
      or owner.views[view.window] ~= view or view.sequence ~= captured.sequence
      or not vim.api.nvim_win_is_valid(view.window)
      or vim.api.nvim_win_get_buf(view.window) ~= owner.transcript.buffer then return false end
    local cursor = vim.api.nvim_win_get_cursor(view.window)
    local location = replica.locate(owner.transcript, cursor[1] - 1, cursor[2])
    if not location or location.block ~= captured.block or location.target ~= captured.target then return false end
    return semantic or (owner.transcript.revision == captured.revision
      and vim.deep_equal(location.position, captured.position))
  end
  local watched = {}
  local suggestion_event

  function owner.refresh_suggestion(path, applied)
    if not alive() or not options.workspace then return end
    local buffer = require("forge.infra.util").loaded_file_buffer(vim.fs.joinpath(options.workspace, path))
    local source
    if buffer then
      watched[path] = vim.api.nvim_buf_get_changedtick(buffer)
      local newline = vim.bo[buffer].fileformat == "dos" and "\r\n" or "\n"
      source = table.concat(vim.api.nvim_buf_get_lines(buffer, 0, -1, false), newline)
        .. (vim.bo[buffer].endofline and newline or "")
    end
    request({ operation = "suggestion_refresh", document = identity, path = path,
      source = source, applied = applied }, function(_, failure)
      if not alive() then return end
      if failure then notice(failure) else owner.highlight() end
    end)
  end

  local function watch_suggestions(paths)
    if not options.workspace then return end
    local next_paths = {}
    for _, path in ipairs(paths or {}) do
      next_paths[path] = watched[path] or true
      if not watched[path] then
        local buffer = require("forge.infra.util").loaded_file_buffer(vim.fs.joinpath(options.workspace, path))
        if buffer then
          owner.refresh_suggestion(path)
          next_paths[path] = watched[path]
        end
      end
    end
    watched = next_paths
    if suggestion_event or not next(watched) then return end
    suggestion_event = vim.api.nvim_create_autocmd({ "TextChanged", "InsertLeave", "BufWritePost", "BufReadPost" }, {
      callback = function(event)
        if not alive() then return true end
        local name = vim.api.nvim_buf_get_name(event.buf)
        for path, tick in pairs(watched) do
          if vim.fs.normalize(vim.fs.joinpath(options.workspace, path)) == name
            and tick ~= vim.api.nvim_buf_get_changedtick(event.buf) then
            owner.refresh_suggestion(path)
          end
        end
      end,
    })
  end

  local function request_open(done)
    if attachment then
      local document = attachment.document
      attachment = nil
      acknowledged_width[requested.view_id] = requested.width
      vim.schedule(function() done(document) end)
      return
    end
    local params = { operation = "open", document = identity, view = owner.view.id,
      width = require("forge.width").capture(options.transcript_window) }
    request(params, function(opened, failure)
      if not failure then acknowledged_width[params.view] = params.width end
      done(opened, failure)
    end)
  end
  local steering_timer
  local function cancel_steering_timer()
    if not steering_timer then return end
    steering_timer:stop()
    steering_timer:close()
    steering_timer = nil
  end
  local function schedule_steering_refresh(delay_ms)
    cancel_steering_timer()
    if owner.closed or type(delay_ms) ~= "number" then return end
    local timer = vim.uv.new_timer()
    if not timer then return end
    steering_timer = timer
    timer:start(math.max(0, math.ceil(delay_ms)), 0, vim.schedule_wrap(function()
      if steering_timer ~= timer then return end
      steering_timer = nil
      timer:close()
      if alive() and owner.ready then owner.sync() end
    end))
  end

  local transcript_tick = vim.api.nvim_buf_get_changedtick(options.transcript_buffer)
  local function reject_open(message)
    owner.closed = true
    cancel_steering_timer()
    if owner.sticky_prompt then owner.sticky_prompt.close() end
    if owner.status_view then owner.status_view:close() end
    if owner.selection then owner.selection.close() end
    if owner.group then vim.api.nvim_del_augroup_by_id(owner.group) end
    if owner.view then input.close(owner.view) end
    if owner.transcript and not owner.transcript.generated_owned then replica.close(owner.transcript) end
    request({ operation = "close", document = identity }, function() end)
    settle_rendered(false)
    callback(nil, message)
  end
  local transfer_timing
  owner.transcript = replica.open(identity, { buffer = options.transcript_buffer, generated = true, preserve_screen_row = true, preserve_topline = true, source_projected = true,
    show_exchange_timestamps = options.show_exchange_timestamps,
    expected_changedtick = transcript_tick, filetype = "ForgeHarness", notice = notice,
    before_commit = function()
      if transfer_timing and not transfer_timing.commit then transfer_timing.commit = perf.now() end
      if owner.ready then response_reveal:capture() end
      if not owner.save_timeline then return end
      local saved = {}
      for _, window in ipairs(vim.fn.win_findbuf(options.transcript_buffer)) do
        saved[window] = vim.api.nvim_win_call(window, vim.fn.winsaveview)
      end
      owner.timeline_view[owner.save_timeline] = saved
      if owner.timeline_navigation == "follow" then
        owner.timeline_history[#owner.timeline_history + 1] = owner.save_timeline
      elseif owner.timeline_navigation == "back" then
        table.remove(owner.timeline_history)
      else
        owner.timeline_history = {}
      end
      owner.timeline_navigation = nil
      owner.save_timeline = nil
    end })
  local status_options = {
    transcript = owner.transcript, transcript_window = options.transcript_window,
    composer_window = options.composer_window, alive = alive, notice = notice,
    status_context = options.status_context,
    on_resize = function() owner.schedule_resize() end,
  }
  owner.status_view = require("forge.views.harness.status_view").new(status_options)

  ---Resolve after the initial native transcript and status commit, or report an opening failure.
  ---A session switch prepares the target out of sight and shows it only after this commit.
  ---@param waiter fun(rendered: boolean)
  function owner.when_rendered(waiter)
    if owner.closed or owner.failure or rendered_outcome == false then waiter(false) return end
    if rendered_outcome == true then waiter(true) return end
    rendered_waiter_list[#rendered_waiter_list + 1] = waiter
  end

  ---Give a presentation opened without a composer, as one prepared out of sight, the composer
  ---window it now sits above: live progress follows from it, and the status split opens above it.
  ---@param composer_window integer
  function owner.bind_composer(composer_window)
    if owner.closed or options.composer_window == composer_window then return end
    assert(options.composer_window == nil, "presentation composer is already bound")
    options.composer_window, status_options.composer_window = composer_window, composer_window
    local status_view = owner.status_view
    status_view.release_geometry = require("forge.views.harness.layout").observe_composer(composer_window,
      function() status_view:resize() end)
    status_view:resize()
  end
  owner.selection = require("forge.document_commands").attach_selection(owner.transcript, { normalize = false })
  owner.transcript.fold_loading = {}
  owner.view = layout.open_transcript_view(owner.transcript, options.transcript_window,
    requested and requested.view_id)
  owner.views[options.transcript_window] = owner.view
  owner.group = vim.api.nvim_create_augroup("ForgeHarnessPresentation" .. tostring(vim.uv.hrtime()), { clear = true })
  owner.sticky_prompt = require("forge.views.harness.sticky_prompt").attach(
    owner.transcript, owner.group, options.show_sticky_prompt ~= false)
  request_open(function(opened, failure)
    if startup then startup.mark("document.open.received", { error = failure, rust = opened and opened.startup_timing }) end
    if not alive() then
      request({ operation = "close", document = identity }, function() end)
      settle_rendered(false)
      return
    end
    if failure then reject_open(failure) return end
    if vim.api.nvim_buf_get_changedtick(options.transcript_buffer) ~= transcript_tick then
      reject_open("Harness startup text changed before native adoption")
      return
    end
    owner.applying = true
    owner.status_view:prepare(opened.status, guard(function(prepared)
    if not prepared then reject_open("Harness status could not be adopted") return end
    replica.apply_async(owner.transcript, opened.transcript, alive, guard(function(transcript)
    if startup then startup.mark("document.apply.end", { result = transcript.kind }) end
    owner.applying = false
    if not alive() then return end
    if transcript.kind ~= "Applied" then
      reject_open("Harness native documents could not be adopted")
      return
    end
    owner.can_interrupt_steering = opened.can_interrupt_steering == true
    owner.history_pending = opened.history_pending == true
    owner.status_view:publish(opened.status)
    owner.ready = true
    schedule_steering_refresh(opened.activity_due_in_ms)
    response_reveal:publish(true)
    owner.sticky_prompt.refresh()
    owner.exchange_speed = type(opened.exchange_speed) == "string" and opened.exchange_speed or nil
    owner.diff_view = opened.diff_view and opened.diff_view ~= vim.NIL and opened.diff_view or { visibility = "all", presentation = "full" }
    clamp_preview()
    vim.schedule(function() if alive() then owner.observe_sections() end end)
    if not options.read_only then owner.terminals = require("forge.views.harness.terminals").watch({
      session_id = options.session_id, alive = alive, notice = notice, capability = options.capability,
      update = function(snapshot)
        owner.status_view.context.background_terminals = snapshot
        owner.status_view:render()
        if options.on_update then options.on_update() end
      end,
    }) end
    vim.bo[options.composer_buffer].modifiable = not options.read_only
    callback(owner)
    if vim.api.nvim_get_current_buf() ~= options.transcript_buffer then owner.follow_tail() end
    settle_rendered(true)
    watch_suggestions(opened.suggestion_paths)
    if opened.syntax_pending then vim.schedule(function() owner.highlight() end) end
    if startup then startup.mark("document.ready") startup.watch(options.transcript_buffer) end
    dispatch_next()
    end))
    end))
  end)

  local function section_state(id)
    local header = owner.transcript.node_owner[id]
    if not header then
      local record = owner.transcript.fold.record[id]
      if record and record.fold.heading_marker then header = record.owner end
    end
    local block = header and owner.transcript.block[header]
    local node = block and block.metadata.node
    if node and node ~= vim.NIL then return node, header end
  end

  local function clear_opening(window, id)
    local opening = owner.transcript.fold_loading[window]
    if opening then
      opening[id] = nil
      if not next(opening) then owner.transcript.fold_loading[window] = nil end
    end
    if loading_mark[id] then
      vim.api.nvim_buf_del_extmark(options.transcript_buffer, loading_namespace, loading_mark[id])
      loading_mark[id] = nil
    end
  end

  local function page_boundary(id)
    local boundary_id = id .. ":deferred-body"
    local block = owner.transcript.block[boundary_id]
    if not block then
      local node, header = section_state(id)
      local parent = header and owner.transcript.block[header]
      if node and parent and node.id ~= id then
        for _, section in ipairs(parent.metadata.section or {}) do
          if section.id == id and section.more then
            return table.concat({ node.generation, id, section.revision }, ":")
          end
        end
      end
      return nil
    end
    local revision
    for _, section in ipairs(block.metadata.section or {}) do
      if section.id == id and section.more then revision = section.revision break end
    end
    if revision == nil then return nil end
    local node = section_state(id)
    local cursor = node and table.concat({ tostring(node.generation), tostring(node.loaded_rows), tostring(node.loaded_bytes) }, ":") or id
    cursor = cursor .. ":" .. tostring(revision)
    local _, row = owner.transcript.sequence:position(boundary_id)
    if not row or row == 0 then return cursor .. ":empty" end
    local previous = replica.locate(owner.transcript, row - 1, 0)
    if not previous then return cursor .. ":empty" end
    local text = vim.api.nvim_buf_get_lines(owner.transcript.buffer, row - 1, row, false)[1] or ""
    return cursor .. ":" .. previous.block .. ":" .. previous.position.row .. ":" .. text
  end

  local function section_pending(id)
    for _, pending in pairs(owner.section_inflight or {}) do
      if pending[id] then return true end
    end
    return false
  end

  local function section_failed(id, message, generation)
    local node, header = section_state(id)
    -- Settlement can replace the requested live fold while the host is answering.
    if not node or generation and node.generation ~= generation then return end
    owner.section_failure = owner.section_failure or {}
    owner.section_failure[id] = tostring(message)
    owner.section_failure_revision = owner.section_failure_revision or {}
    owner.section_failure_revision[id] = tostring(node.generation) .. ":" .. tostring(node.content_revision)
    local _, row = owner.transcript.sequence:position(header)
    if row then
      if loading_mark[id] then vim.api.nvim_buf_del_extmark(options.transcript_buffer, loading_namespace, loading_mark[id]) end
      loading_mark[id] = vim.api.nvim_buf_set_extmark(options.transcript_buffer, loading_namespace, row, 0,
        { virt_text = { { " Section unavailable · reopen to retry", "Comment" } }, virt_text_pos = "eol" })
    end
    if options.on_update then options.on_update() end
  end

  local function publish_openings()
    for _, requests in pairs(owner.section_inflight or {}) do
      for id, pending in pairs(requests) do
        if pending.ready then
          local node = section_state(id)
          if node and node.generation ~= pending.generation then
            requests[id] = nil
            local intent = owner.section_intent and owner.section_intent[pending.view]
            for window, view in pairs(owner.views) do
              if view.id == pending.view and (not intent or intent[id] ~= false) then
                local opening = owner.transcript.fold_loading[window]
                if opening and opening[id] then opening[id].ready = false end
                vim.schedule(function()
                  local current = owner.section_request and owner.section_request[view.id]
                  if alive() and current and current[id] == pending.sequence then owner.set_section(id, true, false, view) end
                end)
              end
            end
          elseif pending.more and pending.boundary and page_boundary(id) == pending.boundary then
            local node = section_state(id)
            local observation = node and tostring(node.generation) .. ":" .. tostring(node.content_revision)
            if observation and pending.observation ~= observation then
              pending.observation = observation
              owner.pending = true
            else
              section_failed(id, "The current page is unchanged. Reopen the section to retry.")
              requests[id] = nil
            end
          else
            requests[id] = nil
          end
        end
      end
    end
    for window, opening in pairs(owner.transcript.fold_loading) do
      local view = owner.views[window]
      for id, pending in pairs(opening) do
        local section = section_state(id)
        if not view or view.id ~= pending.view or not vim.api.nvim_win_is_valid(window)
          or vim.api.nvim_win_get_buf(window) ~= options.transcript_buffer or not section then
          clear_opening(window, id)
        elseif pending.ready and section.display ~= "heading" then
          clear_opening(window, id)
        elseif pending.ready then
          local intent = owner.section_intent and owner.section_intent[view.id]
          local observation = tostring(section.generation) .. ":" .. tostring(section.content_revision)
          if not intent or not intent[id] then clear_opening(window, id)
          elseif pending.observation ~= observation then
            pending.observation = observation
            owner.pending = true
          else
            clear_opening(window, id)
            section_failed(id, "Section content is unavailable. Reopen the section to retry.")
          end
        end
      end
    end
  end

  local function reject_openings()
    owner.section_inflight = {}
    for window, opening in pairs(owner.transcript.fold_loading) do
      for id in pairs(opening) do clear_opening(window, id) end
    end
  end

  ---@return boolean displayed Whether a window of the current tab page shows the transcript.
  function owner.displayed()
    local tabpage = vim.api.nvim_get_current_tabpage()
    for window in pairs(owner.views) do
      if vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_tabpage(window) == tabpage
        and vim.api.nvim_win_get_buf(window) == options.transcript_buffer then return true end
    end
    return false
  end

  --- Retire the hidden transcript's pending interval without synchronizing.
  local function cancel_refresh_timer()
    if not owner.refresh_timer then return end
    owner.refresh_timer:stop()
    owner.refresh_timer:close()
    owner.refresh_timer = nil
  end

  --- End the hidden pace once the transcript is on screen, so its tab page shows current text.
  --- An exchange that finished while the tab page was hidden is revealed now: a pending
  --- synchronization publishes the reveal itself, and otherwise the committed text needs only it.
  function owner.hasten_displayed_refresh()
    if not owner.displayed() then return end
    if owner.refresh_timer then
      cancel_refresh_timer()
      owner.sync()
    elseif owner.ready and not owner.syncing and not owner.applying and owner.transcript.status == "Applied" then
      response_reveal:publish(exchange_preview_update ~= nil, owner.status_view:handoff())
    end
  end

  local sync_waiter_list = {}
  local history_request

  -- Serialize older pages with live patches so both start from the applied revision.
  local function before_history(after)
    if not alive() or not owner.ready or not owner.history_pending or owner.timeline_key ~= "main" then return end
    if history_request then
      if after then history_request.after = after end
      return
    end
    history_request = { epoch = owner.epoch, after = after }
    owner.sync()
  end

  ---@param on_synced? fun() Runs after a synchronization requested by this call commits.
  function owner.sync(on_synced)
    if not alive() or not owner.ready or owner.failure then return end
    if on_synced then sync_waiter_list[#sync_waiter_list + 1] = on_synced end
    owner.pending = true
    if owner.syncing or owner.selecting then return end
    if owner.next_timeline and not owner.restore_timeline then
      owner.select_agent(owner.next_timeline, nil, owner.next_timeline_navigation, owner.next_timeline_exchange)
      return
    end
    if owner.displayed() then
      cancel_refresh_timer()
    elseif not owner.refresh_ready then
      if not owner.refresh_timer then
        owner.refresh_deadline = vim.uv.hrtime() + hidden_refresh_interval_ns
        local function publish()
          owner.refresh_timer = nil
          if not alive() then return end
          local remaining = math.ceil((owner.refresh_deadline - vim.uv.hrtime()) / 1000000)
          if remaining > 0 then
            vim.uv.update_time()
            owner.refresh_timer = vim.defer_fn(publish, remaining)
            return
          end
          owner.refresh_ready = true
          owner.sync()
        end
        vim.uv.update_time()
        owner.refresh_timer = vim.defer_fn(publish, math.ceil(hidden_refresh_interval_ns / 1e6))
      end
      return
    end
    owner.refresh_ready = nil
    owner.pending, owner.syncing = false, true
    local page = history_request
    if page and (page.epoch ~= owner.epoch or owner.timeline_key ~= "main" or not owner.history_pending) then
      history_request, page = nil, nil
    end
    local sync_started = perf.timing_enabled() and perf.now()
    local waiters = sync_waiter_list
    sync_waiter_list = {}
    local recovering = false
    local function receive(result, failure)
      if not alive() then owner.syncing = false return end
      if failure then
        owner.syncing = false
        reject_openings()
        fail("Transcript synchronization failed: " .. tostring(failure))
        return
      end
      owner.sync_failure = nil
      owner.applying = true
      -- Reuse the existing document and view to recover both snapshots under one host
      -- lock. A standalone snapshot can put the two sides of a transfer out of step.
      local function recover()
        owner.applying = false
        reject_openings()
        if recovering then fail("Harness snapshots could not be adopted") return end
        recovering = true
        request_open(receive)
      end
      schedule_steering_refresh(result.activity_due_in_ms)
      local next_status = result.status ~= vim.NIL and result.status or nil
      local can_interrupt = result.can_interrupt_steering == true
      local hint_changed = owner.can_interrupt_steering ~= can_interrupt
      local function publish_status()
        if next_status == nil then
          if not hint_changed then return end
          owner.can_interrupt_steering = can_interrupt
          owner.status_view:render()
          return
        end
        if not hint_changed and owner.status_view.snapshot
          and owner.status_view.snapshot.revision == next_status.revision then return end
        owner.can_interrupt_steering = can_interrupt
        owner.status_view:publish(next_status)
      end
      local function complete()
        local view_changed = view_change_epoch == owner.epoch
        view_change_epoch = nil
        owner.applying, owner.syncing = false, false
        owner.history_pending = result.history_pending == true
        if page then history_request = nil end
        local speed = type(result.exchange_speed) == "string" and result.exchange_speed or nil
        local speed_changed = owner.exchange_speed ~= speed
        owner.exchange_speed = speed
        if result.diff_view and result.diff_view ~= vim.NIL then owner.diff_view = result.diff_view end
        publish_openings()
        local switched_timeline = owner.restore_timeline ~= nil
        if owner.restore_timeline then
          for window, saved in pairs(owner.timeline_view[owner.restore_timeline] or {}) do
            if vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == options.transcript_buffer then
              vim.api.nvim_win_call(window, function() vim.fn.winrestview(saved) end)
            end
          end
          owner.restore_timeline = nil
        end
        local focused_exchange = owner.focused_exchange
        owner.focused_exchange = nil
        if focused_exchange and not owner.next_timeline then
          local row = exchange_row(focused_exchange)
          local window = options.transcript_window
          if not row then
            notice("The selected child exchange is unavailable")
          elseif window and vim.api.nvim_win_is_valid(window)
            and vim.api.nvim_win_get_buf(window) == owner.transcript.buffer then
            local topline = layout.maximum_content_topline(owner.transcript.buffer, window)
            vim.api.nvim_win_call(window, function()
              vim.fn.winrestview({ lnum = row, col = 0, topline = math.min(row, topline),
                leftcol = 0, skipcol = 0, topfill = 0 })
            end)
          end
        end
        if exchange_preview_update then exchange_preview_update() end
        clamp_preview()
        owner.observe_sections()
        if options.on_update then options.on_update(speed_changed) end
        response_reveal:publish(view_changed or exchange_preview_update ~= nil or switched_timeline or focused_exchange ~= nil,
          owner.status_view:handoff())
        owner.sticky_prompt.refresh()
        for _, waiter in ipairs(waiters) do waiter() end
        if page and page.after and page.epoch == owner.epoch then page.after() end
        watch_suggestions(result.suggestion_paths)
        if result.syntax_pending then owner.highlight() end
        if owner.pending then owner.sync() end
        dispatch_next()
      end
      local function apply_transcript()
        local snapshot = result.transcript or (type(result.snapshot) == "table" and result.snapshot or nil)
        local patches = result.patch or {}
        if not snapshot and #patches == 0 then
          if owner.save_timeline then owner.transcript.before_commit() end
          publish_status()
          complete()
          return
        end
        -- A sync carries one status snapshot for the final transcript revision. Prepare
        -- the first edit cooperatively, then commit the rest before the next redraw.
        if sync_started and next_status and owner.status_view.snapshot
          and owner.status_view.snapshot.revision ~= next_status.revision then transfer_timing = {} end
        local update = snapshot or patches[1]
        replica.apply_async(owner.transcript, update, alive, guard(function(applied)
          if not snapshot then
            for index = 2, #patches do
              if applied.kind ~= "Applied" then break end
              applied = replica.apply_patch(owner.transcript, patches[index])
            end
          end
          local timing = transfer_timing
          transfer_timing = nil
          if applied.kind ~= "Applied" then recover() return end
          publish_status()
          if timing and timing.commit then
            local finished = perf.now()
            perf.event("harness", "ui.staging_commit", {
              session_id = options.session_id, patch_count = #patches,
              sync_ms = perf.elapsed_ms(sync_started, finished),
              commit_ms = perf.elapsed_ms(timing.commit, finished),
            }, true)
          end
          complete()
        end))
      end
      if next_status == nil then
        if recovering then recover() return end
        apply_transcript()
      else
        owner.status_view:prepare(next_status, guard(function(prepared)
          if not prepared then recover() return end
          apply_transcript()
        end))
      end
    end
    request({ operation = page and "history_before" or "sync", document = identity, revision = owner.transcript.revision }, receive)
  end

  flush_diff = function()
    if not alive() or not owner.ready or owner.failure or active or #queued > 0 or owner.applying or owner.pending or owner.syncing or owner.selecting or owner.diff_inflight then return end
    local action
    for _, candidate in ipairs({ "toggle_visibility", "toggle_presentation", "toggle_context" }) do
      if owner.diff_toggle and owner.diff_toggle[candidate] then action = candidate break end
    end
    if not action then return end
    local view = action_view()
    if not view then return end
    local captured, failure = input.capture(owner.transcript, view, action)
    if not captured then notice(failure) return end
    owner.diff_toggle[action], owner.diff_inflight = nil, true
    request({ operation = "diff_input", input = captured }, function(_, failure)
      owner.diff_inflight = false
      if not alive() then return end
      if failure then notice(failure) end
      owner.sync()
    end, nil, function() owner.diff_inflight = false end)
  end

  ---Expand one captured interval outside the option-toggle coalescer.
  ---@param action ForgeGapKey
  ---@return boolean consumed
  function owner.expand_gap(action)
    if not alive() or not owner.ready or owner.failure then return false end
    local window = vim.api.nvim_get_current_win()
    local transcript = owner.transcript
    local function resolve(block_id, gap_id)
      if not alive() or owner.transcript ~= transcript or owner.selecting then return end
      if block_id then
        local block = transcript.block[block_id]
        for _, gap in ipairs(block and block.metadata.gaps or {}) do
          if gap.id == gap_id then return { id = block_id, metadata = block.metadata }, gap.row end
        end
        return
      end
      local cursor = vim.api.nvim_win_get_cursor(window)
      local location = replica.locate(transcript, cursor[1] - 1, cursor[2])
      local block = location and transcript.block[location.block]
      if block then return { id = location.block, metadata = block.metadata }, location.position.row end
    end
    local diff_view = require("forge.shared.diff_view")
    return diff_view.gap(transcript.buffer, action, resolve, function(gap, block, done)
      local view = view_for(window)
      local _, row = resolve(block.id, gap.id)
      if not view or not row then return done(false) end
      local captured, failure = input.capture(transcript, view, diff_view.gap_action(gap),
        { block = block.id, position = { row = row, column = 0 } })
      if not captured then
        done(false)
        notice(failure)
        return
      end
      request({ operation = "diff_input", input = captured }, function(_, problem)
        if problem then
          done(false)
          notice(problem)
          return
        end
        owner.sync(function() done(true) end)
      end, nil, function() done(false) end)
    end)
  end

  function owner.toggle_diff(action)
    if action ~= "toggle_visibility" and action ~= "toggle_presentation" and action ~= "toggle_context" then return end
    owner.diff_toggle = owner.diff_toggle or {}
    owner.diff_toggle[action] = not owner.diff_toggle[action]
    flush_diff()
  end

  function owner.set_section(section, expanded, more, selected_view)
    if not alive() or not owner.ready or owner.failure then return end
    local view = selected_view or action_view()
    if not view then return end
    local node = section_state(section)
    if not node then return end
    local generation = node.generation
    owner.section_failure = owner.section_failure or {}
    local retry = expanded and not more and owner.section_failure[section] ~= nil
    if expanded and not more then
      owner.section_failure[section] = nil
      if owner.section_page then owner.section_page[section] = nil end
      if retry and loading_mark[section] then
        vim.api.nvim_buf_del_extmark(options.transcript_buffer, loading_namespace, loading_mark[section])
        loading_mark[section] = nil
      end
    elseif more and owner.section_failure[section] then return end
    owner.section_intent = owner.section_intent or {}
    local intent = owner.section_intent[view.id] or {}
    -- A request for the transition already in flight would supersede it, and a superseded answer
    -- never synchronizes the replica. Reissuing it before each answer arrived once kept the
    -- transcript behind the host until an unrelated session read synchronized it.
    local inflight = owner.section_inflight and owner.section_inflight[view.id]
    local active = inflight and inflight[section]
    if active and not more and not retry and not active.more and intent[section] == expanded
      and active.generation == generation then
      return
    end
    owner.section_intent[view.id] = intent
    if not more then intent[section] = expanded end
    owner.section_sequence = (owner.section_sequence or 0) + 1
    local sequence = owner.section_sequence
    owner.section_request = owner.section_request or {}
    local requests = owner.section_request[view.id] or {}
    owner.section_request[view.id] = requests
    requests[section] = sequence
    owner.section_inflight = owner.section_inflight or {}
    local pending = owner.section_inflight[view.id] or {}
    owner.section_inflight[view.id] = pending
    pending[section] = { sequence = sequence, ready = false, view = view.id,
      generation = generation, more = more, boundary = more and page_boundary(section) or nil }
    request({ operation = "node", document = identity, view = view.id,
      sequence = sequence, node = section, generation = generation,
      action = more and "load_more" or (retry and "retry_loading" or "set_expansion"), expanded = expanded,
      rows = 2 * vim.api.nvim_win_get_height(view.window),
      width = require("forge.width").capture(view.window) }, function(_, failure)
      if not alive() then return end
      local attached = false
      for _, candidate in pairs(owner.views) do if candidate.id == view.id then attached = true break end end
      if not attached then return end
      if requests[section] ~= sequence then return end
      local active = pending[section]
      if active and active.sequence ~= sequence then return end
      if failure then
        pending[section] = nil
        clear_opening(view.window, section)
        intent[section] = nil
        section_failed(section, failure, generation)
      else
        if active then active.ready = true end
        local opening = owner.transcript.fold_loading[view.window]
        if opening and opening[section] then opening[section].ready = true end
        owner.sync()
      end
    end, function() return requests[section] == sequence end)
  end

  function owner.defer_open(window, id)
    local view = view_for(window)
    if not view then return false end
    local loading = owner.transcript.fold_loading
    local opening = loading[window]
    if opening and opening[id] then
      clear_opening(window, id)
      owner.set_section(id, false, false, view)
      return true
    end
    local section = section_state(id)
    if not section or section.display ~= "heading" then return false end
    opening = opening or {}
    loading[window] = opening
    opening[id] = { view = view.id, ready = false }
    owner.set_section(id, true, false, view)
    return true
  end

  function owner.observe_sections()
    if not alive() or not owner.ready or owner.applying or owner.transcript.update_pending or owner.failure then return end
    if vim.api.nvim_get_current_buf() ~= options.transcript_buffer then return end
    owner.section_page = owner.section_page or {}
    local admitted = 0
    for window, view in pairs(owner.views) do
      if vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == options.transcript_buffer then
        vim.api.nvim_win_call(window, function()
          local first, last = require("forge.shared.diff_view").viewport(window)
          local row, visited = first, {}
          while row <= last do
            local located = replica.locate(owner.transcript, row - 1, 0)
            local block = located and owner.transcript.block[located.block]
            if located and block and not visited[located.block] then
              visited[located.block] = true
              for _, section in ipairs(block.metadata.section or {}) do
                if admitted >= 8 then return end
                local loading = owner.transcript.fold_loading[window]
                local active = section_pending(section.id)
                local failed = owner.section_failure and owner.section_failure[section.id]
                local current_node = section_state(section.id)
                if failed and current_node and owner.section_failure_revision
                  and owner.section_failure_revision[section.id] ~= tostring(current_node.generation) .. ":" .. tostring(current_node.content_revision) then
                  owner.section_failure[section.id], owner.section_page[section.id] = nil, nil
                  failed = false
                end
                if not active and not (loading and loading[section.id]) then
                  local node = section_state(section.id)
                  local visible = true
                  if node and node.id ~= section.id and block.metadata.node == node then
                    local boundary = require("forge.shared.diff_view").boundary(block.metadata, section.id)
                    local _, start = owner.transcript.sequence:position(located.block)
                    visible = boundary and start + boundary + 1 >= first and start + boundary + 1 <= last
                  end
                  if visible and section.more and node and node.display ~= "heading"
                    and not failed
                    and owner.section_page[section.id] ~= page_boundary(section.id) then
                    owner.section_page[section.id] = page_boundary(section.id)
                    admitted = admitted + 1
                    owner.set_section(section.id, true, true, view)
                  end
                end
              end
            end
            row = row + 1
          end
        end)
      end
    end
  end

  function owner.toggle_heading(window)
    if not alive() or not owner.ready or owner.failure then return false end
    local cursor = vim.api.nvim_win_get_cursor(window)
    local location = replica.locate(owner.transcript, cursor[1] - 1, cursor[2])
    local block = location and owner.transcript.block[location.block]
    local node = block and block.metadata.node
    if (not node or node == vim.NIL) and block and block.metadata.content_node then
      node = section_state(block.metadata.content_node)
    end
    if not block or not node or node == vim.NIL then return false end
    if #(block.metadata.fold or {}) == 0
      and (node.kind == "message" or node.kind == "thought" and node.default_display == "full") then
      return false
    end
    local view = view_for(window)
    if not view then return false end
    for _, fold in ipairs(block.metadata.fold or {}) do
      if fold.heading_marker and fold.id ~= node.id and fold.start.row == location.position.row then
        local desired = fold.closed
        local intent = owner.section_intent and owner.section_intent[view.id]
        if section_pending(fold.id) and intent and intent[fold.id] ~= nil then desired = not intent[fold.id] end
        owner.set_section(fold.id, desired, false, view)
        return true
      end
    end
    local desired = node.display ~= "full"
    if section_pending(node.id) then
      local intent = owner.section_intent and owner.section_intent[view.id]
      if intent and intent[node.id] ~= nil then desired = not intent[node.id] end
    end
    if desired and owner.defer_open(window, node.id) then return true end
    clear_opening(window, node.id)
    owner.set_section(node.id, desired, false, view)
    return true
  end

  function owner.highlight()
    if not alive() or not owner.ready or owner.highlighting or owner.failure then return end
    owner.highlighting = true
    request({ operation = "highlight", document = identity }, function(_, failure)
      owner.highlighting = false
      if not alive() then return end
      if failure then notice(failure) end
      owner.sync()
    end)
  end


  function owner.activate(callback)
    if not alive() or not owner.ready or owner.failure then return end
    local view = action_view()
    if not view then return end
    local captured, failure = input.capture(owner.transcript, view, "activate")
    if not captured then notice(failure) return end
    if not captured.target then return end
    request({ operation = "input", input = captured }, function(action, action_error)
      if not alive() then return end
      if action_error then notice(action_error) return end
      if not current_input(view, captured, action.kind == "tool" or action.kind == "url") then return end
      callback(action, captured)
    end)
  end

  function owner.refresh_views()
    if not alive() or not owner.ready then return end
    for _, window in ipairs(vim.fn.win_findbuf(owner.transcript.buffer)) do view_for(window) end
    for window, view in pairs(owner.views) do
      if not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= owner.transcript.buffer then
        input.close(view)
        owner.views[window] = nil
        acknowledged_width[view.id] = nil
        owner.transcript.fold_loading[window] = nil
        if owner.section_intent then owner.section_intent[view.id] = nil end
        if owner.section_request then owner.section_request[view.id] = nil end
        if owner.section_inflight then owner.section_inflight[view.id] = nil end
        if owner.pending_width then owner.pending_width[view.id] = nil end
        request({ operation = "close_view", document = identity, view = view.id }, function(_, failure)
          if not alive() then return end
          if failure then notice(failure) else owner.sync() end
        end)
      end
    end
  end

  local resize_scheduled = false
  function owner.schedule_resize()
    if resize_scheduled or owner.closed then return end
    resize_scheduled = true
    vim.schedule(function()
      resize_scheduled = false
      owner.resize()
    end)
  end

  function owner.resize()
    if owner.closed then return end
    if not alive() or not owner.ready then owner.status_view:resize() return end
    owner.refresh_views()
    clamp_preview()
    owner.status_view:resize()
    owner.pending_width = owner.pending_width or {}
    for window, view in pairs(owner.views) do
      owner.pending_width[view.id] = require("forge.width").capture(window)
    end
    if owner.resizing then return end
    -- Each view's width is independent, so a failed or discarded update for one view reports its
    -- failure and still sends the widths that remain.
    local changed = false
    local function send_width()
      local view, pending = next(owner.pending_width)
      while view and vim.deep_equal(acknowledged_width[view], pending) do
        owner.pending_width[view] = nil
        view, pending = next(owner.pending_width)
      end
      if not view then
        if changed then owner.sync() end
        return
      end
      owner.pending_width[view], owner.resizing = nil, true
      request({ operation = "resize", document = identity, view = view, width = pending }, function(_, failure)
        owner.resizing = false
        if not alive() then return end
        if failure then
          notice(failure)
        else
          acknowledged_width[view], changed = pending, true
        end
        send_width()
      end, nil, function()
        owner.resizing = false
        -- Discarding runs inside the request queue's dispatch loop, so the next width is queued
        -- after that loop returns.
        vim.schedule(function() if alive() and not owner.resizing then send_width() end end)
      end)
    end
    send_width()
  end

  function owner.open_output(action, previous_input, workspace)
    if not alive() or not owner.ready or (action.kind ~= "tool" and action.kind ~= "diff") then return false end
    local view = action_view(previous_input)
    if not view then return false end
    local captured, failure = input.capture(owner.transcript, view, "activate")
    if not captured then notice(failure) return false end
    local epoch = owner.epoch
    local function current()
      return owner.epoch == epoch and current_input(view, captured, action.kind == "tool")
    end
    local output_options = { session_id = options.session_id, input = captured, window = view.window,
      is_current = current, notice = notice, on_error = notice }
    if action.kind == "diff" then
      output_options.source_workspace = workspace
      require("forge.source_document").open_harness_diff(output_options)
    else
      local retained = {}
      for _, output in ipairs(owner.output) do if not output.closed then retained[#retained + 1] = output end end
      retained[#retained + 1] = require("forge.views.harness.tool_output").open(output_options)
      owner.output = retained
    end
    return true
  end

  function owner.navigate_prompt(previous)
    if not alive() or not owner.ready then return end
    local view = action_view()
    if not view then return end
    local captured, failure = input.capture(owner.transcript, view, "navigate_prompt")
    if not captured then notice(failure) return end
    request({ operation = "navigate_prompt", input = captured, previous = previous }, function(result, navigation_error)
      if not alive() then return end
      if navigation_error then notice(navigation_error) return end
      if result.anchor and result.anchor ~= vim.NIL then
        require("forge.effects").apply(owner.transcript, view, {
          id = "prompt", document = captured.document, revision = captured.revision, view = captured.view,
          sequence = captured.sequence, kind = "cursor", block = result.anchor.block, position = result.anchor.position,
        })
      elseif previous and current_input(view, captured) then
        before_history(function()
          if current_input(view, captured, true) and vim.api.nvim_get_current_win() == view.window then
            owner.navigate_prompt(true)
          end
        end)
      end
    end)
  end

  ---Reveal the root exchange's opening and responses while the exchange picker owns focus.
  ---@param window integer
  ---@return ForgeHarnessExchangePreview?
  function owner.exchange_preview(window)
    if owner.timeline_key ~= "main" then return nil end
    local origin
    local exchange_id, visible_height, pending
    local opening_mark
    local epoch = owner.epoch
    local transcript = owner.transcript
    local function owns_window()
      return vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == transcript.buffer
    end
    local function clear_opening_mark()
      if opening_mark and vim.api.nvim_buf_is_valid(transcript.buffer) then
        vim.api.nvim_buf_del_extmark(transcript.buffer, exchange_preview_namespace, opening_mark)
      end
      opening_mark = nil
    end
    local function close()
      exchange_preview_update = nil
      clear_opening_mark()
      if not origin then return end
      if vim.api.nvim_win_is_valid(window) then vim.w[window].forge_harness_preview_height = nil end
      if owns_window() and owner.epoch == epoch and owner.timeline_key == "main" then
        buffer_view.restore(owner.transcript, { origin })
      end
      origin = nil
    end
    local function expand_responses(opening_index)
      local view = view_for(window)
      if not view then return end
      for index = opening_index + 1, transcript.sequence:count() - 1 do
        local block = transcript.sequence:at(index)
        -- Main inserts a separator before every subsequent exchange.
        if block.id:match(":separator$") then break end
        local metadata = block.entry.metadata
        local node = metadata.node
        local marker = metadata.layout and metadata.layout.marker
        if node and node ~= vim.NIL and node.kind == "message" and node.display == "preview"
          and (not node.parent or node.parent == vim.NIL)
          and marker and marker ~= vim.NIL and marker.capture == "ForgeHarnessResponse" then
          owner.set_section(node.id, true, false, view)
        end
      end
    end
    local function reveal()
      if not pending or not alive() or not owner.ready or owner.epoch ~= epoch or owner.timeline_key ~= "main"
        or not owns_window() then return end
      -- The projection names user prompts, task notices, and input-free exchange headings.
      local opening_index, row
      for _, suffix in ipairs({ ":prompt", ":start", ":origin", ":summary" }) do
        local index, start = transcript.sequence:position(exchange_id .. suffix)
        if start then
          opening_index, row = index, replica.physical_row(transcript, start) + 1
          break
        end
      end
      if not row then return end
      pending = false
      if not origin then
        for _, saved in ipairs(buffer_view.capture(owner.transcript, function() return true end)) do
          if saved.window == window then origin = saved break end
        end
      end
      vim.w[window].forge_harness_preview_height = visible_height
      local bottom_topline = layout.maximum_content_topline(transcript.buffer, window, visible_height)
      vim.api.nvim_win_call(window, function()
        vim.fn.winrestview({ lnum = row, col = 0, topline = math.min(row, bottom_topline),
          leftcol = 0, skipcol = 0, topfill = 0 })
      end)
      opening_mark = vim.api.nvim_buf_set_extmark(transcript.buffer, exchange_preview_namespace, row - 1, 0,
        { id = opening_mark, line_hl_group = "ForgePickerSelectedLine", priority = 500 })
      expand_responses(opening_index)
    end
    return {
      show = function(id, height)
        if not id then close() return end
        if exchange_id ~= id then clear_opening_mark() end
        exchange_id, visible_height, pending = id, height, true
        exchange_preview_update = reveal
        reveal()
      end,
      close = close,
    }
  end

  ---Find the timeline to return to after following a child link.
  ---@return string?
  function owner.timeline_back_target()
    if owner.selecting or owner.restore_timeline or owner.next_timeline then return nil end
    return owner.timeline_history[#owner.timeline_history]
  end

  ---@alias HarnessTimelineNavigation "follow"|"back"

  ---Select the timeline the transcript presents: a child run, or Main when `run_id` is nil.
  ---A selection made while another update is in flight is deferred and coalesced with later ones.
  ---`on_settled` runs once: with no failure when the transcript shows `run_id`; with the failure
  ---text when the selection did not take effect, so the caller can revert its own selection; or
  ---with `superseded = true` when a later selection replaced this one before it was sent.
  ---@param run_id string?
  ---@param on_settled? fun(failure?: string, superseded?: boolean)
  ---@param navigation? HarnessTimelineNavigation
  ---@param exchange_id? string Exact exchange to reveal after applying the selected history.
  function owner.select_agent(run_id, on_settled, navigation, exchange_id)
    if not alive() or not owner.ready or owner.failure then
      if on_settled then pcall(on_settled, owner.failure or "Harness documents are not ready") end
      return
    end
    local target = run_id or "main"
    local waiter = owner.selection_waiter
    if waiter and (on_settled or waiter.target ~= target) then owner.settle_selection(nil, true) end
    if on_settled then owner.selection_waiter = { target = target, settled = on_settled } end
    owner.next_timeline, owner.next_timeline_navigation, owner.pending = target, navigation, true
    owner.next_timeline_exchange = exchange_id
    if owner.syncing or owner.selecting or owner.applying then return end
    owner.next_timeline, owner.next_timeline_navigation = nil, nil
    owner.next_timeline_exchange = nil
    waiter = owner.selection_waiter
    owner.selection_waiter = nil
    local function settle(failure)
      if not waiter then return end
      local settled = waiter.settled
      waiter = nil
      pcall(settled, failure)
    end
    if target == owner.timeline_key and not exchange_id then owner.sync() settle(nil) return end
    owner.epoch = owner.epoch + 1
    owner.section_inflight, owner.section_request, owner.section_intent = {}, {}, {}
    owner.section_failure, owner.section_page = {}, {}
    owner.section_error, owner.highlighting = nil, false
    clear_loading()
    owner.transcript.fold_loading = {}
    owner.selecting = true
    owner.selection_sequence = (owner.selection_sequence or 0) + 1
    request({ operation = "select_agent", document = identity, sequence = owner.selection_sequence,
      run_id = target ~= "main" and target or vim.NIL, exchange_id = exchange_id }, function(_, failure)
      owner.selecting = false
      if not alive() then settle("Harness presentation closed") return end
      if failure then notice(failure) settle(failure) return end
      if target ~= owner.timeline_key then
        owner.save_timeline = owner.timeline_key
        owner.timeline_navigation = navigation
        owner.timeline_key, owner.restore_timeline = target, target
      end
      -- A native notice uses the parent exchange to authorize selection.
      -- Its child transcript has independent exchange IDs.
      owner.focused_exchange = nil
      if not target:match("^native%-agent:") then owner.focused_exchange = exchange_id end
      owner.sync()
      settle(nil)
    end, nil, function()
      owner.selecting = false
      settle("Agent selection was discarded")
    end)
  end

  ---Position the transcript at its tail once for an explicit action without changing focus.
  function owner.follow_tail()
    if not alive() or not owner.ready then return end
    for window in pairs(owner.views) do
      if vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == owner.transcript.buffer then
        layout.position_tail(owner.transcript.buffer, window)
      end
    end
  end

  ---Capture the current draft's view identity without owning its request lifetime.
  ---@return ForgePromptContext? context
  ---@return string? failure
  function owner.capture_prompt()
    if options.read_only then return nil, "This timeline is read-only" end
    if not alive() or not (requested or owner.ready) then return nil, "Harness documents are not ready" end
    if owner.failure then return nil, owner.failure end
    if owner.ready then owner.follow_tail() end
    return { document = identity, buffer = options.composer_buffer, is_current = alive }
  end

  ---@param close_options? { preserve_buffer?: boolean, session_stopped?: boolean }
  function owner.close(close_options)
    if owner.closed then return true end
    if suggestion_event then pcall(vim.api.nvim_del_autocmd, suggestion_event) end
    if startup then startup.finish("closed_before_redraw") end
    session_stopped = close_options and close_options.session_stopped == true or false
    local collected = session_stopped or not host_owner_current()
      or not vim.api.nvim_buf_is_valid(options.composer_buffer) or not vim.api.nvim_buf_is_valid(options.transcript_buffer)
    owner.closed = true
    owner.settle_selection("Harness presentation closed")
    settle_rendered(false)
    owner.selection.close()
    owner.epoch = owner.epoch + 1
    owner.applying = false
    owner.section_inflight = {}
    clear_loading()
    owner.transcript.fold_loading = {}
    cancel_refresh_timer()
    cancel_steering_timer()
    if owner.terminals then owner.terminals.close() end
    owner.sticky_prompt.close()
    if owner.group then vim.api.nvim_del_augroup_by_id(owner.group) end
    for _, output in ipairs(owner.output) do output.close() end
    owner.status_view:close()
    owner.output = {}
    for _, view in pairs(owner.views) do input.close(view) end
    owner.views = {}
    if collected then replica.invalidate(owner.transcript) else replica.close(owner.transcript, close_options) end
    if not collected and not (close_options and close_options.preserve_buffer) then
      vim.api.nvim_buf_delete(options.composer_buffer, { force = true })
    end
    if not session_stopped then
      request({ operation = "close", document = identity }, function(_, failure)
        -- An owner that replaced this one while the close was in flight never held the document.
        if failure and host_owner_current() and client.host_is_accepting() then notice(failure) end
      end)
    end
    return true
  end
  vim.api.nvim_create_autocmd("TextYankPost", {
    group = owner.group, buffer = options.transcript_buffer,
    callback = function()
      if owner.transcript.status == "Applied" then
        require("forge.markdown_position").yank_cell(owner.transcript, vim.v.event)
      end
    end,
  })
  local observation_scheduled = false
  vim.api.nvim_create_autocmd("WinScrolled", {
    group = owner.group, callback = function(event)
      local window = tonumber(event.match)
      if not window or not owner.views[window] or not owner.history_pending then return end
      local movement = vim.v.event[event.match]
      if movement and movement.topline < 0 and vim.fn.line("w0", window) <= vim.api.nvim_win_get_height(window) then
        vim.schedule(function() before_history() end)
      end
    end,
  })
  vim.api.nvim_create_autocmd({ "WinScrolled", "CursorMoved", "CursorMovedI", "BufWinEnter", "WinClosed" }, {
    group = owner.group, callback = function()
      if observation_scheduled then return end
      observation_scheduled = true
      vim.schedule(function()
        observation_scheduled = false
        owner.observe_sections()
      end)
    end,
  })
  vim.api.nvim_create_autocmd({ "BufWinEnter", "BufWinLeave", "WinClosed" }, {
    group = owner.group, callback = function() vim.schedule(owner.refresh_views) end,
  })
  vim.api.nvim_create_autocmd({ "TabEnter", "BufWinEnter" }, {
    group = owner.group, callback = function() vim.schedule(owner.hasten_displayed_refresh) end,
  })
  for _, buffer in ipairs({ options.transcript_buffer, options.composer_buffer }) do
    vim.api.nvim_create_autocmd("BufWipeout", { group = owner.group, buffer = buffer, once = true,
      callback = function() vim.schedule(function() owner.close() end) end })
  end
  return owner
end

function M.render(state, callbacks)
  if picker.is_open("sessions") then require("forge.views.harness.session_picker").refresh_activity() end
  if state.initial_snapshot_pending or state.host_error or state.switching_provider then
    callbacks.refresh_winbar(state)
    return
  end
  if not (state.transcript_buf and vim.api.nvim_buf_is_valid(state.transcript_buf)
      and state.composer_buf and vim.api.nvim_buf_is_valid(state.composer_buf)) then return end
  if not (state.session and state.session.id) then
    callbacks.refresh_winbar(state)
    return
  end
  ---@type HarnessPresentation?
  local owner = state.presentation
  -- A presentation belongs to the host session owner that opened its documents. Another session,
  -- a new host generation, or the owner that replaced a failed one in the same host, which the
  -- snapshot reports as a new runtime epoch, holds none of them and gets a new presentation.
  if owner and (owner.session_id ~= state.session.id or owner.host_generation ~= client.host_get_generation()
      or (owner.runtime_epoch ~= nil and owner.runtime_epoch ~= state.runtime_epoch)) then
    if not owner.close({ preserve_buffer = true }) then return end
    state.presentation = nil
    owner = nil
  end
  if owner and not owner.closed then
    callbacks.render_status_hint(state)
    owner.sync()
    callbacks.write_winbar(state)
    return
  end
  if not (state.transcript_win and vim.api.nvim_win_is_valid(state.transcript_win)) then
    state.transcript_win = vim.fn.win_findbuf(state.transcript_buf)[1]
    if not state.transcript_win then return end
  end
  local opening_session_id, opening_generation = state.session.id, client.host_get_generation()
  local opening_epoch = state.runtime_epoch
  local opening_revision = state.timeline_revision
  local startup_attachment = state.startup_attachment
  state.startup_attachment = nil
  local function displays_session()
    return state.session ~= nil and state.session.id == opening_session_id
  end
  local function presentation_epoch()
    -- /clear reuses this view for another session. Its epoch says nothing about whether the
    -- original session still holds the document, including while its close waits to dispatch.
    local view = displays_session() and state or session.harness_by_id[opening_session_id]
    if view and view.session and view.session.id == opening_session_id then return view.runtime_epoch end
    return opening_epoch
  end
  local function owns_presentation()
    return not state.switching_provider and displays_session()
      and client.host_get_generation() == opening_generation
      and (opening_epoch == nil or state.runtime_epoch == opening_epoch)
  end
  state.presentation = M.open({
    workspace = state.session.workspace,
    show_exchange_timestamps = state.show_exchange_timestamps,
    show_sticky_prompt = state.show_sticky_prompt,
    auto_scroll_timeline = state.auto_scroll_timeline,
    startup_trace = state.startup_trace,
    attachment = startup_attachment,
    capability = function() return state.capability end,
    runtime_epoch = presentation_epoch,
    session_id = state.session.id, transcript_buffer = state.transcript_buf, composer_buffer = state.composer_buf,
    -- A presentation rebuilt behind the view binds the composer once the retired one releases it.
    transcript_window = state.transcript_win, composer_window = not state.pending_rebuild and state.composer_win or nil,
    is_alive = function() return displays_session()
      and vim.api.nvim_buf_is_valid(state.transcript_buf) and vim.api.nvim_buf_is_valid(state.composer_buf) end,
    notice = function(message) if owns_presentation() then notifications.error(message, "ForgeHarness") end end,
    status_context = callbacks.status_context,
    on_update = function(speed_changed)
      if speed_changed and owns_presentation() then callbacks.write_winbar(state) end
      if callbacks.observer then callbacks.observer(vim.api.nvim_buf_get_lines(state.transcript_buf, 0, -1, false), { native = true }) end
    end,
  }, function(opened, failure)
    if not owns_presentation() then return end
    if failure then notifications.error(failure, "ForgeHarness") return end
    if state.selected_agent_run_id then
      local run_id, exchange_id = state.selected_agent_run_id, state.selected_agent_exchange_id
      opened.select_agent(run_id, function(selection_failure)
        if selection_failure and owns_presentation() and state.selected_agent_run_id == run_id
          and state.selected_agent_exchange_id == exchange_id then
          state.selected_agent_run_id, state.selected_agent_exchange_id = nil, nil
          callbacks.render(state)
        end
      end, nil, exchange_id)
    end
    if not startup_attachment or state.timeline_revision ~= opening_revision then opened.sync() end
  end)
  callbacks.refresh_winbar(state)
end


return M
