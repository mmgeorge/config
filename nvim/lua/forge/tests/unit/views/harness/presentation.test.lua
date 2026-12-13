-- Unit tests for `forge.views.harness.presentation` (presentation.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["harness_file_paging"] = function()
  local client = require("forge.client")
  local expanded, loaded, revision = false, 0, 0
  local requests, notices, pending = {}, {}, {}
  local total, hold = 300, false
  local unchanged_page = false
  local owner
  local transcript = buffer.scratch()
  local composer = buffer.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.o.lines, vim.o.columns = 24, 100
  vim.api.nvim_win_set_buf(window, transcript)

  local function snapshot(document)
    local body = {}
    for row = 1, loaded do body[row] = ("source row %03d"):format(row) end
    local last = expanded and "file:deferred-body" or "empty"
    local blocks = {
      { id = "file", text = { "Modified source.rs" }, metadata = {
        node = { id = "file", kind = "file", lifecycle = "settled", generation = 1,
          content_revision = revision, loaded_rows = loaded, loaded_bytes = 0, order = 0, more = false,
          display = expanded and "full" or "heading", default_display = "heading", expansion = expanded },
        section = { { id = "file", revision = revision, open = expanded, more = false } },
        fold = { { id = "file", start = { row = 0, column = 0 },
          ["end"] = { block = last, position = { row = 1, column = 0 } },
          closed = true, expand_children = true } },
      } },
    }
    if expanded then
      blocks[#blocks + 1] = { id = "hunk", text = { "@@ -1 +1 @@" }, metadata = {
        section = { { id = "hunk", revision = revision, open = true, more = false } },
        fold = { { id = "hunk", start = { row = 0, column = 0 },
          ["end"] = { block = "rows", position = { row = #body, column = 0 } }, closed = false } },
      } }
      blocks[#blocks + 1] = { id = "rows", text = body, metadata = {} }
      blocks[#blocks + 1] = { id = "file:deferred-body", text = { loaded < total and "More content available" or "End" }, metadata = {
        section = loaded < total and { { id = "file", revision = revision, open = true, more = true } } or {},
      } }
    else
      blocks[#blocks + 1] = { id = "empty", text = { "" }, metadata = {} }
    end
    for _, block in ipairs(blocks) do
      block.metadata.target = {}
      block.metadata.decoration = {}
      block.metadata.editable_region = {}
    end
    return { document = document, revision = revision, block = blocks }
  end

  local function deliver(params, callback)
    if params.operation == "node" then
      assert(params.node == "file", "hunk body caused a separate request")
      eq(params.rows, 2 * vim.api.nvim_win_get_height(window))
      assert(params.width.columns > 0)
      expanded = params.expanded
      if expanded and not unchanged_page then
        loaded = math.min(total, (params.action == "load_more") and loaded + params.rows or math.max(loaded, params.rows))
      end
      unchanged_page = false
      revision = revision + 1
      callback({})
    elseif params.operation == "sync" then callback({ snapshot = snapshot(params.document) })
    else callback({}) end
  end

  client.host_is_accepting = function() return true end
  client.request = function(request_specification, callback)
    local params = request_specification.params or {}

    callback = dofile("nvim/lua/forge/tests/support/presentation_status.lua")(params, callback)
    if params.operation == "background_terminals" then callback({ supported = false })
    elseif params.operation == "open" then
      vim.schedule(function() callback({ transcript = snapshot(params.document) }) end)
    else
      requests[#requests + 1] = params
      if hold and params.operation == "node" and (params.action == "load_more") then
        pending[#pending + 1] = { params = params, callback = callback }
      else deliver(params, callback) end
    end
  end

  local function settled()
    return not owner.syncing and not owner.applying and not owner.pending and not owner.transcript.update_pending
  end
  local function page_count()
    local count = 0
    for _, request in ipairs(requests) do
      if request.operation == "node" and (request.action == "load_more") then count = count + 1 end
    end
    return count
  end
  MiniTest.finally(function() if owner then pcall(owner.close) end end)
  owner = require("forge.views.harness.presentation").open({
    session_id = "file-paging", transcript_buffer = transcript, composer_buffer = composer,
    transcript_window = window, is_alive = function() return true end,
    notice = function(message) notices[#notices + 1] = message end,
  }, function() end)
  wait_until(function() return owner.ready end, "file presentation did not become ready",
    { context = function() return table.concat(notices, "\n") end })
  assert(owner.toggle_heading(window))
  wait_until(function() return expanded and settled() and owner.transcript.block.file.metadata.node.display == "full" end, "opening the file heading did not settle its full display")
  local initial = loaded
  eq(initial, 2 * vim.api.nvim_win_get_height(window))
  for _ = 1, 5 do owner.observe_sections() end
  assert(page_count() == 0, "visible heading fetched another page")
  assert(owner.transcript.block.hunk ~= nil, "initial hunk was not opened with its file")

  hold = true
  vim.api.nvim_win_set_cursor(window, { math.floor(initial / 2) + 4, 0 })
  vim.cmd("normal! zt")
  local picker = vim.api.nvim_open_win(composer, true, {
    relative = "editor", row = 2, col = 2, width = 30, height = 4, style = "minimal",
  })
  owner.observe_sections()
  assert(#pending == 0, "approval picker triggered background paging")
  vim.api.nvim_win_close(picker, true)
  vim.api.nvim_set_current_win(window)
  owner.observe_sections()
  assert(#pending == 1, "one-screen lead did not request the next page")
  for _ = 1, 8 do owner.observe_sections() end
  assert(#pending == 1, "duplicate page requests while delivery was pending")
  local cursor = vim.api.nvim_win_get_cursor(window)
  local top = vim.fn.line("w0")
  local delivery = table.remove(pending, 1)
  unchanged_page = true
  deliver(delivery.params, delivery.callback)
  wait_until(settled, "metadata-only page did not settle the presentation")
  eq(loaded, initial)
  owner.observe_sections()
  eq(#pending, 1)
  delivery = table.remove(pending, 1)
  deliver(delivery.params, delivery.callback)
  wait_until(settled, "page delivery did not settle the presentation")
  eq(loaded, initial + 2 * vim.api.nvim_win_get_height(window))
  assert(vim.deep_equal(cursor, vim.api.nvim_win_get_cursor(window)), "page delivery moved cursor")
  assert(top == vim.fn.line("w0"), "page delivery moved viewport")
  assert(page_count() == 2, "publication fetched another page away from the boundary")

  vim.api.nvim_win_set_cursor(window, { loaded - math.floor(initial / 2) + 4, 0 })
  vim.cmd("normal! zt")
  owner.observe_sections()
  eq(#pending, 1)
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
  assert(owner.toggle_heading(window))
  wait_until(settled, "closing the file heading did not settle the presentation")
  delivery = table.remove(pending, 1)
  -- A stale page response cannot reopen a fold the user has closed.
  delivery.callback({})
  wait_until(settled, "stale page response did not settle the presentation")
  eq(owner.transcript.block.file.metadata.node.display, "heading")
  assert(#notices == 0, table.concat(notices, "\n"))

  assert(owner.toggle_heading(window))
  wait_until(function() return settled() and owner.transcript.block.file.metadata.node.display == "full" end, "reopening the file heading did not settle its full display")
  vim.api.nvim_win_set_cursor(window, { loaded - math.floor(initial / 2) + 4, 0 })
  vim.cmd("normal! zt")
  owner.observe_sections()
  eq(#pending, 1)
  delivery = table.remove(pending, 1)
  -- The host rejects an oversized page with a typed error; a failure without detail is an
  -- unknown outcome that the presentation retries.
  delivery.callback(nil, "section exceeds the 16 MiB loaded-body limit", { code = "invalid_request" })
  local failed_pages = page_count()
  for _ = 1, 20 do owner.observe_sections() end
  assert(page_count() == failed_pages and #pending == 0, "failed page cascaded into automatic retries")
  -- A failed section reports inline on its heading rather than through a notification.
  assert(#notices == 0, table.concat(notices, "\n"))
  local failure_marks = vim.api.nvim_buf_get_extmarks(transcript,
    vim.api.nvim_create_namespace("ForgeHarnessLoading" .. transcript), 0, -1, { details = true })
  assert(#failure_marks == 1 and failure_marks[1][4].virt_text[1][1]:find("Section unavailable", 1, true),
    "failed page did not mark its section unavailable")
  owner.set_section("file", true, false)
  wait_until(settled, "explicit retry was blocked")
end

-- An editor may ask for the same section transition again before the first answer arrives.
-- When each repeat superseded the request in flight, no answer was ever current, nothing
-- synchronized the replica, and the section stayed collapsed although the host had opened it.
T["repeated_section_request_keeps_the_answer_in_flight"] = function()
  local client = require("forge.client")
  local expanded, revision = false, 0
  local held, notices = {}, {}
  local owner
  local transcript = buffer.scratch()
  local composer = buffer.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, transcript)
  local function snapshot(document)
    local blocks = {
      { id = "exchange", text = { "Exchange heading" }, metadata = {
        node = { id = "exchange", kind = "exchange", lifecycle = "settled", generation = 1,
          content_revision = revision, loaded_rows = 0, loaded_bytes = 0, order = 0, more = false,
          display = expanded and "full" or "heading", default_display = "heading", expansion = expanded },
        section = { { id = "exchange", revision = revision, open = expanded, more = false } },
      } },
    }
    if expanded then blocks[#blocks + 1] = { id = "body", text = { "Exchange body" }, metadata = {} } end
    for _, block in ipairs(blocks) do
      block.metadata.target, block.metadata.decoration, block.metadata.editable_region = {}, {}, {}
    end
    return { document = document, revision = revision, block = blocks }
  end
  client.host_is_accepting = function() return true end
  client.request = function(request_specification, callback)
    local params = request_specification.params or {}
    callback = dofile("nvim/lua/forge/tests/support/presentation_status.lua")(params, callback)
    if params.operation == "background_terminals" then callback({ supported = false })
    elseif params.operation == "open" then
      vim.schedule(function() callback({ transcript = snapshot(params.document) }) end)
    elseif params.operation == "node" then held[#held + 1] = { params = params, callback = callback }
    elseif params.operation == "sync" then callback({ snapshot = snapshot(params.document) })
    else callback({}) end
  end
  -- Answer the oldest held node request the way the host does: apply it, then reply.
  local function answer()
    local request = table.remove(held, 1)
    expanded = request.params.expanded
    revision = revision + 1
    request.callback({})
  end
  MiniTest.finally(function() if owner then pcall(owner.close) end end)
  owner = require("forge.views.harness.presentation").open({
    session_id = "superseded-section", transcript_buffer = transcript, composer_buffer = composer,
    transcript_window = window, is_alive = function() return true end,
    notice = function(message) notices[#notices + 1] = message end,
  }, function() end)
  wait_until(function() return owner.ready end, "presentation did not become ready",
    { context = function() return table.concat(notices, "\n") end })
  owner.set_section("exchange", true, false)
  wait_until(function() return #held == 1 end, "the first expansion was not sent")
  for _ = 1, 3 do owner.set_section("exchange", true, false) end
  eq(#held, 1)
  answer()
  wait_until(function() return owner.transcript.block.body ~= nil end,
    "the replica never read the expansion the host applied",
    { context = function() return owner.transcript.block.exchange.metadata.node.display end })
  eq(owner.transcript.block.exchange.metadata.node.display, "full")
  assert(#notices == 0, table.concat(notices, "\n"))
end

local function presentation_requests()
  local client = require("forge.client")
  client.host_is_accepting = function() return true end
  local requests = {}
  local input_state = require("forge.views.harness.input_state")
  local session_state = { session = { id = "test-session" } }
  local host = dofile("nvim/lua/forge/tests/support/input.lua").new(session_state)
  client.request = function(request_specification, callback)
    local session = request_specification.session_id
    local method = request_specification.method
    local params = request_specification.params or {}

    local receive = callback
    callback = function(result, failure, detail)
      if type(result) == "table" and (params.operation == "open" or params.operation == "sync") then
        result.status = result.status or { document = params.document .. ":status", revision = 0, block = {} }
      end
      receive(result, failure, detail)
    end
    eq(session, "test-session")
    if host.request(method, params, callback) then return end
    eq(method, "session.active.document")
    if params.operation == "background_terminals" then callback({ supported = false }) return end
    requests[#requests + 1] = { method = method, params = params, callback = callback }
  end
  local function snapshot(document, text, editable)
    return { document = document, revision = 0, block = { { id = "body", text = { text },
      metadata = { target = {}, decoration = {}, editable_region = editable and {
        { id = "composer", revision = 0, range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #text } } },
      } or {} } } } }
  end
  input_state.attach(session_state, function() end)
  local window = vim.api.nvim_get_current_win()
  local transcript, composer = buffer.scratch(), buffer.scratch()
  vim.api.nvim_win_set_buf(window, transcript)
  return requests, snapshot, window, transcript, composer, host, session_state
end

local function read_transcript(owner, requests)
  local function refresh()
    if not owner.syncing then owner.sync() end
    local read
    wait_until(function()
      if not owner.syncing or owner.applying then return false end
      for index = #requests, 1, -1 do
        local params = requests[index].params
        if params.operation == "sync" and params.document == owner.document then read = requests[index] return true end
      end
      return false
    end, "sync did not dispatch a transcript read")
    return read
  end
  return refresh
end

T["prompt_submission_queues_retractions_and_completes_once_after_close"] = function()
  local input_state = require("forge.views.harness.input_state")
  local requests, snapshot, window, transcript, composer, host, session_state = presentation_requests()
  local owner
  local prompt_submission = require("forge.views.harness.prompt_submission")
  local function submit(callback)
    local context, failure = owner.capture_prompt()
    assert(context, failure)
    prompt_submission.start(session_state, { text = "", context = context }, callback)
  end
  buffer.set(composer, { "draft" })
  local attached
  owner = require("forge.views.harness.presentation").open({ session_id = "test-session",
    transcript_buffer = transcript, composer_buffer = composer, transcript_window = window,
    is_alive = function() return true end, notice = function(message) error(message) end,
  }, function(value, error_message) assert(not error_message, error_message) attached = value end)
  local opened = requests[1].params
  assert(opened.initial == nil and opened.composer == nil, "opening transmitted an unsent draft")
  local history = snapshot(opened.document, "native transcript")
  history.block[1].text = { "native transcript", "previous exchange", "previous answer" }
  history.block[1].metadata.node = {
    id = "body", kind = "thought", order = 0, lifecycle = "live", more = false,
    default_display = "full", display = "full", generation = 1, content_revision = 1,
    loaded_rows = 3, loaded_bytes = #table.concat(history.block[1].text, "\n"),
  }
  requests[1].callback({ transcript = history })
  wait_until(function() return owner.ready end, "presentation did not finish applying its opening snapshot")
  assert(attached == owner and owner.ready)
  eq(buffer.line(transcript, 1), "native transcript")
  assert(vim.bo[composer].modifiable and not vim.bo[transcript].modifiable)
  owner.activate(function() error("plain transcript text was activated") end)
  assert(#requests == 1, "plain transcript text dispatched an action without a target")
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
  assert(not owner.toggle_heading(window), "a thought without activity offered a fold")
  assert(#requests == 1, "a thought without activity dispatched an expansion")
  owner.sync()
  assert(#requests == 2, "a displayed refresh waited for a timer")
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
  requests[2].callback({ snapshot = vim.NIL, patch = {} })
  assert(owner.transcript.status == "Applied", "null snapshot desynchronized incremental transcript updates")
  assert(#requests == 2, "one burst dispatched redundant refreshes")
  assert(vim.api.nvim_win_get_cursor(window)[1] == 1, "native patch publication moved a reader away from history")
  vim.api.nvim_buf_set_text(composer, 0, 0, 0, 5, { "first typed prompt" })
  assert(#requests == 2, "typing sent a composer request")
  owner.follow_tail()
  assert(vim.api.nvim_win_get_cursor(window)[1] == 3, "explicit agent action did not follow the tail")
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
  submit(function() end)
  assert(vim.api.nvim_win_get_cursor(window)[1] == 3, "explicit submission did not resume following the transcript tail")
  local submission = host.requests[#host.requests]
  eq(submission.parameters.action.message.text, "first typed prompt")
  local function retract(id)
    if not id then
      host.retract(submission.parameters.action.message.id)
      return
    end
    host.revision = host.revision + 1
    input_state.receive(session_state, { revision = host.revision, suspended = true, upsert = {}, removed = {},
      retracted = id })
  end
  eq(buffer.line(composer, 1), "")
  host.complete(submission)
  retract("stale-message")
  assert(buffer.line(composer, 1) == "", "stale retraction restored a draft")
  local retracted_requests = #host.requests
  retract()
  -- The returned prompt stays in the host's queue; the composer is not written.
  eq(buffer.line(composer, 1), "")
  eq(#host.requests, retracted_requests)
  host.flush()
  eq(buffer.line(composer, 1), "")

  buffer.set(composer, { "first typed prompt" })
  submit(function() end)
  submission = host.requests[#host.requests]
  buffer.set(composer, { "newer draft", "λ" })
  host.complete(submission)
  assert(buffer.line(composer, 1) == "newer draft", "acceptance overwrote newer typing")
  retract()
  assert(buffer.line(composer, 1) == "newer draft", "retraction overwrote newer typing")
  host.flush()

  submit(function() end)
  submission = host.requests[#host.requests]
  assert(submission.parameters.action.message.text == "newer draft\nλ", "submission lost multiline Unicode text")
  host.complete(submission)
  buffer.set(composer, { "typed after acceptance" })
  retract()
  eq(buffer.line(composer, 1), "typed after acceptance")
  host.flush()

  local cancellation
  submit(function(_, message) cancellation = message end)
  host.complete(nil, "interrupted")
  assert(cancellation == "interrupted", "composer dropped submission failure")
  eq(buffer.line(composer, 1), "typed after acceptance")
  submit(function() end)
  host.complete(nil, "admission failed")
  assert(buffer.line(composer, 1) == "typed after acceptance", "failure lost the draft")
  local request_count = #host.requests
  buffer.set(composer, { " " })
  local rejected
  submit(function(result, submission_error) rejected = not result and submission_error end)
  assert(rejected and #host.requests == request_count, "blank draft reached Rust")
  for _, source in ipairs({ { string.rep("x", 65537) }, vim.fn["repeat"]({ "row" }, 4097) }) do
    buffer.set(composer, source)
    submit(function() end)
    local large_submission = host.requests[#host.requests]
    assert(large_submission.parameters.action.message.text == table.concat(source, "\n"), "valid draft was truncated")
    host.complete(large_submission)
  end
  buffer.set(composer, { "draft at close" })
  local completed_after_close = 0
  submit(function() completed_after_close = completed_after_close + 1 end)
  submission = host.requests[#host.requests]
  assert(owner.close())
  eq(requests[#requests].params.operation, "close")
  host.complete(submission)
  host.complete(submission)
  retract()
  assert(completed_after_close == 1,
    "presentation close discarded or duplicated request completion")
  assert(not vim.api.nvim_buf_is_valid(composer), "closing the workspace retained its owned composer buffer")
end

T["typing_during_startup_keeps_the_composer_draft"] = function()
  local requests, snapshot, window, transcript, composer = presentation_requests()
  local rejected
  require("forge.views.harness.presentation").open({ session_id = "test-session",
    transcript_buffer = transcript, composer_buffer = composer, transcript_window = window,
    is_alive = function() return true end,
  }, function(value, error_message) assert(value and not error_message) rejected = false end)
  local delayed = requests[#requests]
  buffer.set(composer, { "new startup draft" })
  local changedtick = vim.api.nvim_buf_get_changedtick(composer)
  delayed.callback({ transcript = snapshot(delayed.params.document, "stale transcript") })
  assert(rejected == false, "typing during startup rejected the transcript")
  assert(vim.api.nvim_buf_is_valid(composer) and vim.api.nvim_buf_get_changedtick(composer) == changedtick)
  eq(buffer.line(composer, 1), "new startup draft")

  vim.api.nvim_buf_delete(transcript, { force = true })
  vim.api.nvim_buf_delete(composer, { force = true })
end

T["streamed_snapshots_preserve_navigation_and_terminal_failures_keep_the_last_revision"] = function()
  local requests, snapshot, window, transcript, composer = presentation_requests()
  local notices = {}
  local owner = require("forge.views.harness.presentation").open({ session_id = "test-session",
    transcript_buffer = transcript, composer_buffer = composer, transcript_window = window,
    is_alive = function() return true end, notice = function(message) notices[#notices + 1] = message end,
  }, function(value, error_message) assert(value and not error_message) end)
  local initial = requests[#requests]
  local stream = snapshot(initial.params.document, "retained history")
  for row = 1, vim.api.nvim_win_get_height(window) * 2 do
    stream.block[1].text[#stream.block[1].text + 1] = "history row " .. row
  end
  initial.callback({ transcript = stream })
  local refresh = read_transcript(owner, requests)
  owner.follow_tail()
  local before_stream = vim.api.nvim_win_get_cursor(window)
  stream.revision = 1
  stream.block[1].text[#stream.block[1].text + 1] = "streamed at bottom"
  refresh().callback({ snapshot = vim.deepcopy(stream) })
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(window), before_stream),
    "snapshot publication moved a window already at the bottom")
  local delayed = refresh()
  vim.api.nvim_win_call(window, function() vim.cmd("normal! ggzt") end)
  local reading_view = vim.api.nvim_win_call(window, vim.fn.winsaveview)
  local composer_window = vim.api.nvim_open_win(composer, true, {
    relative = "editor", row = 0, col = 0, width = 20, height = 3, style = "minimal",
  })
  stream.revision = 2
  stream.block[1].text[#stream.block[1].text + 1] = "streamed while reading"
  delayed.callback({ snapshot = vim.deepcopy(stream) })
  assert(vim.api.nvim_win_get_cursor(window)[1] == 1,
    "an in-flight snapshot ignored navigation before publication")
  assert(vim.api.nvim_win_call(window, vim.fn.winsaveview).topline == reading_view.topline,
    "composer focus resumed following while the transcript was scrolled up")
  vim.api.nvim_win_close(composer_window, true)
  local retained_lines = buffer.lines(transcript)
  local retained_cursor = vim.api.nvim_win_get_cursor(window)
  local retained_view = vim.api.nvim_win_call(window, vim.fn.winsaveview)
  local retained_revision = owner.transcript.revision
  refresh().callback(nil, "duplicate block identity", { code = "invalid_state" })
  local failed_count = #requests
  for _ = 1, 3 do owner.sync() end
  assert(#requests == failed_count, "failed presentation retried a request requiring reopening")
  assert(owner.failure and owner.failure:find("Reopen Harness to retry", 1, true))
  assert(not owner.pending and not owner.syncing, "permanent projection failure left publication pending")
  assert(#notices == 1, "refresh failure flooded notifications: " .. vim.inspect(notices))
  assert(owner.transcript.status == "Applied" and owner.transcript.revision == retained_revision,
    "permanent projection failure invalidated the usable transcript revision")
  assert(vim.deep_equal(buffer.lines(transcript), retained_lines),
    "permanent projection failure replaced usable transcript content")
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(window), retained_cursor)
    and vim.deep_equal(vim.api.nvim_win_call(window, vim.fn.winsaveview), retained_view),
    "permanent projection failure moved the transcript cursor or viewport")
  assert(owner.close())
end

local function deferred_requests()
  local deferred = {}
  vim.defer_fn = function(callback, delay)
    local timer = { callback = callback, delay = delay }
    function timer:is_closing() return self.closed == true end
    function timer:stop() self.stopped = true end
    function timer:close() self.closed = true end
    deferred[#deferred + 1] = timer
    return timer
  end
  local function pending_deferred(matches)
    local pending = {}
    for _, timer in ipairs(deferred) do
      if matches(timer.delay) and not timer.stopped and not timer.closed then pending[#pending + 1] = timer end
    end
    return pending
  end
  local function fire_deferred(matches)
    local pending = pending_deferred(matches)
    for _, timer in ipairs(pending) do
      timer.closed = true
      timer.callback()
    end
    return #pending
  end
  return pending_deferred, fire_deferred
end

T["retry_stops_once_the_session_has_been_deleted"] = function()
  local requests, snapshot, window, transcript, composer = presentation_requests()
  local pending_deferred, fire_deferred = deferred_requests()
  local function is_retry(delay) return delay == 1000 end
  local function is_publication(delay) return delay ~= 1000 and delay ~= 30000 end
  local deleted_notices = {}
  local owner = require("forge.views.harness.presentation").open({ session_id = "test-session",
    transcript_buffer = transcript, composer_buffer = composer, transcript_window = window,
    is_alive = function() return true end,
    notice = function(message) deleted_notices[#deleted_notices + 1] = message end,
  }, function(value, error_message) assert(value and not error_message) end)
  requests[#requests].callback({ transcript = snapshot(requests[#requests].params.document, "deleted history") })
  assert(owner.ready, "deleted-session fixture did not open")
  local before_sync = #requests
  owner.sync()
  while #requests == before_sync and fire_deferred(is_publication) > 0 do end
  assert(#requests == before_sync + 1 and requests[#requests].params.operation == "sync",
    "sync was not dispatched")
  requests[#requests].callback(nil, "temporary admission contention", { code = "not_admitted" })
  assert(owner.sync_failure and #pending_deferred(is_retry) == 1, "transient failure did not schedule a retry")
  local before_retry = #requests
  eq(fire_deferred(is_retry), 1)
  assert(#requests == before_retry + 1 and requests[#requests].params.operation == "sync",
    "retry did not reissue the transcript read")
  requests[#requests].callback(nil, "session not found", { code = "session_not_found" })
  assert(#pending_deferred(is_retry) == 0, "deleted session scheduled another transcript retry")
  assert(not owner.sync_failure, "deleted session retained the retry footer")
  assert(owner.failure and owner.failure:find("no longer exists", 1, true)
    and not owner.failure:find("Reopen", 1, true),
    "deleted session was not marked terminal: " .. tostring(owner.failure))
  local terminal_count = #requests
  for _ = 1, 3 do owner.sync() end
  fire_deferred(is_publication)
  fire_deferred(is_retry)
  assert(#requests == terminal_count, "deleted session dispatched further transcript reads")
  assert(#deleted_notices == 1, "deleted session flooded notifications: " .. vim.inspect(deleted_notices))
  assert(owner.close())
end

T["a_successful_retry_clears_the_failed_sync_diagnostic"] = function()
  local requests, snapshot, window, transcript, composer = presentation_requests()
  local _, fire = deferred_requests()
  local owner = require("forge.views.harness.presentation").open({ session_id = "test-session",
    transcript_buffer = transcript, composer_buffer = composer, transcript_window = window,
    is_alive = function() return true end, notice = function(message) error(message) end,
  }, function(value, error_message) assert(value and not error_message) end)
  requests[1].callback({ transcript = snapshot(owner.document, "history") })
  owner.sync()
  fire(function(delay) return delay ~= 1000 and delay ~= 30000 end)
  local retry = requests[#requests]
  eq(retry.params.operation, "sync")
  local revision = owner.transcript.revision
  retry.callback(nil, "temporary admission contention", { code = "not_admitted" })
  assert(not owner.failure and owner.transcript.revision == revision)
  eq(fire(function(delay) return delay == 1000 end), 1)
  local retried = requests[#requests]
  eq(retried.params.operation, "sync")
  retried.callback({ patch = {}, status = { document = owner.document .. ":status", revision = 0, block = {} } })
  assert(not owner.failure and not owner.sync_failure, "successful retry retained its diagnostic")
  owner.close()
end

T["a_collapsed_thought_requests_its_deferred_tools"] = function()
  local requests, snapshot, window, transcript, composer = presentation_requests()
  local owner = require("forge.views.harness.presentation").open({ session_id = "test-session",
    transcript_buffer = transcript, composer_buffer = composer, transcript_window = window,
    is_alive = function() return true end, notice = function(message) error(message) end,
  }, function(value, error_message) assert(value and not error_message) end)
  local opening = requests[#requests]
  local collapsed = snapshot(opening.params.document, "Thought with deferred tools")
  collapsed.block[1].metadata.node = {
    id = "body", kind = "thought", order = 0, lifecycle = "live", more = false,
    default_display = "heading", display = "heading", generation = 1, content_revision = 1,
    loaded_rows = 3, loaded_bytes = #table.concat(collapsed.block[1].text, "\n"),
  }
  opening.callback({ transcript = collapsed })
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
  assert(owner.toggle_heading(window), "collapsed thought without materialized fold ranges did not open")
  local expansion = requests[#requests].params
  assert(expansion.operation == "node" and expansion.node == "body"
    and expansion.action == "set_expansion" and expansion.expanded,
    "deferred thought did not request its owned activity")
  assert(owner.close())
end

T["prompt_insertion_keeps_the_retained_response_and_separator"] = function()
  local requests, snapshot, window, transcript, composer = presentation_requests()
  local owner = require("forge.views.harness.presentation").open({ session_id = "test-session",
    transcript_buffer = transcript, composer_buffer = composer, transcript_window = window,
    is_alive = function() return true end, notice = function(message) error(message) end,
  }, function(value, error_message) assert(value and not error_message) end)
  local retained_opening = requests[#requests]
  local history = snapshot(retained_opening.params.document, "retained response")
  history.block[2] = { id = "tail", text = { "" },
    metadata = { target = {}, decoration = {}, editable_region = {} } }
  retained_opening.callback({ transcript = history })
  local refresh = read_transcript(owner, requests)
  refresh().callback({ patch = { {
    document = owner.document, base = 0, next = 1, base_rows = 2, next_rows = 4,
    base_blocks = 2, next_blocks = 2,
    text_edit = { { start_row = 1, removed_rows = 1, text = { "", "new prompt", "Working" } } },
    block_edit = {}, removed_block = {},
    metadata_edit = { { block = "tail", row_count = 3, metadata = history.block[2].metadata } },
  } } })
  wait_until(function() return owner.transcript.revision == 1 end, "prompt insertion did not publish")
  MiniTest.expect.equality(vim.api.nvim_buf_get_lines(transcript, 0, -1, false),
    { "retained response", "", "new prompt", "Working" })
  assert(owner.close())
end

T["idle_resizing_preserves_cursor_focus_and_transcript_revision"] = function()
  local requests, snapshot, window, transcript, composer = presentation_requests()
  vim.cmd("belowright 3split")
  local composer_window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(composer_window, composer)
  local owner = require("forge.views.harness.presentation").open({ session_id = "test-session",
    transcript_buffer = transcript, composer_buffer = composer, transcript_window = window,
    is_alive = function() return true end, notice = function(message) error(message) end,
  }, function(value, error_message) assert(value and not error_message) end)
  local opening = requests[#requests]
  local idle = snapshot(opening.params.document, "")
  idle.block[1].text = {}
  idle.block[1].metadata.status = nil
  opening.callback({ transcript = idle })
  local status_revision = owner.transcript.revision
  local status_cursor = vim.api.nvim_win_get_cursor(window)
  for _, resize in ipairs({
    { height = 7, event = "WinResized" },
    { height = 3, event = "VimResized" },
    { height = 5, event = "WinResized" },
  }) do
    vim.api.nvim_win_set_height(composer_window, resize.height)
    vim.api.nvim_exec_autocmds(resize.event, {})
    local height = vim.api.nvim_win_get_height(window) - (vim.wo[window].winbar ~= "" and 1 or 0)
    local measured = vim.api.nvim_win_text_height(window, { start_row = 0 }).all
    assert(owner.status_view.window == nil,
      ("resize left idle status using %d rows in a %d-row pane"):format(measured, height))
    assert(owner.transcript.revision == status_revision, "resize required a new transcript revision")
    assert(vim.deep_equal(buffer.lines(transcript), { "" }),
      "resize inserted spacing into transcript text")
    assert(vim.deep_equal(vim.api.nvim_win_get_cursor(window), status_cursor), "resize moved the transcript cursor")
    assert(vim.api.nvim_get_current_win() == composer_window, "resize stole composer focus")
  end
  assert(owner.close())

end

T["pending_input_is_read_from_the_status_snapshot"] = function()
  local client = require("forge.client")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(client, "host_is_accepting", function() return true end)
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  local transcript, composer = buffer.scratch(), buffer.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, transcript)
  local owner = require("forge.views.harness.presentation").open({
    session_id = "pending-input", transcript_buffer = transcript, composer_buffer = composer,
    transcript_window = window, is_alive = function() return true end, read_only = true,
    notice = function(message) error(message) end,
  }, function(value, failure) assert(value and not failure, failure) end)
  local initial = requests[1]
  local document = initial.spec.params.document
  local status = { document = document .. ":status", revision = 0, block = {} }
  initial.callback({ transcript = { document = document, revision = 0, block = {} }, status = status })
  wait_until(function() return owner.ready end, "pending input presentation did not open")
  eq(owner.can_interrupt_steering, false)
  owner.sync()
  eq(#requests, 2)
  eq(requests[2].spec.params.operation, "sync")
  local pending = { document = status.document, revision = 1, block = {
    { id = "harness:staging", text = { "Steering active turn", "• first direction" },
      metadata = { target = {}, decoration = {}, editable_region = {} } },
  } }
  local hints = {}
  local render = owner.status_view.render
  stub(owner.status_view, "render", function(view, ...)
    hints[#hints + 1] = owner.can_interrupt_steering
    return render(view, ...)
  end)
  requests[2].callback({ patch = {}, status = pending, can_interrupt_steering = true })
  wait_until(function()
    return owner.status_view.snapshot and owner.status_view.snapshot.revision == 1
  end, "the host's pending steering row did not arrive")
  eq(owner.status_view.snapshot.block[1].text[2], "• first direction")
  eq(owner.status_view.content.lines[2], "  • first direction")
  eq(hints[1], true)
  assert(owner.can_interrupt_steering)
  owner.sync()
  eq(requests[3].spec.params.operation, "sync")
  requests[3].callback({ patch = {}, status = pending })
  wait_until(function() return owner.can_interrupt_steering == false end, "the host did not clear the interrupt hint")
  eq(hints[#hints], false)
  eq(owner.status_view.snapshot.block[1].text[2], "• first direction")
  assert(owner.close())
end

T["publication"] = function()
  local client = require("forge.client")
  local input = require("forge.views.harness.input_state")
  local state = { session = { id = "publication" } }
  local host = dofile("nvim/lua/forge/tests/support/input.lua").new(state)
  local requests = {}
  client.host_is_accepting = function() return true end
  client.request = function(request_specification, callback)
    local params = request_specification.params or {}

    if host.request(request_specification.method, params, callback) then return end
    callback = dofile("nvim/lua/forge/tests/support/presentation_status.lua")(params, callback)
    if params.operation == "background_terminals" then callback({ supported = false }) return end
    requests[#requests + 1] = { params = params, callback = callback }
  end
  local transcript = buffer.scratch()
  local composer = buffer.scratch()
  vim.api.nvim_set_current_buf(transcript)
  local publications = 0
  local owner = require("forge.views.harness.presentation").open({
    session_id = "publication", transcript_buffer = transcript, composer_buffer = composer,
    transcript_window = vim.api.nvim_get_current_win(), is_alive = function() return true end,
    notice = function(message) error(message) end, on_update = function() publications = publications + 1 end,
  }, function(value, failure) assert(value and not failure, failure) end)
  requests[1].callback({ transcript = { document = owner.document, revision = 0, block = {
    { id = "body", text = { "frame 0" }, metadata = { target = {}, decoration = {}, editable_region = {} } },
  } } })
  -- The host's output window paces a displayed transcript, so the first wake of a burst
  -- synchronizes at once and the in-flight request absorbs the rest.
  local function burst(expected)
    owner.sync()
    local dispatched = #requests
    for _ = 2, 100 do owner.sync() end
    assert(owner.refresh_timer == nil, "a displayed refresh waited on a publication timer")
    assert(dispatched == expected, "a displayed refresh did not dispatch at once")
    assert(#requests == expected, "one burst dispatched more than one refresh")
  end
  burst(2)
  for _ = 1, 100 do owner.sync() end
  local patch = {}
  for revision = 1, 64 do
    patch[revision] = { document = owner.document, base = revision - 1, next = revision,
      base_rows = 1, next_rows = 1, base_blocks = 1, next_blocks = 1,
      block_edit = {}, removed_block = {}, metadata_edit = {},
      text_edit = { { start_row = 0, removed_rows = 1, text = { "frame " .. revision } } },
    }
  end
  local observations = 0
  local timer = vim.uv.new_timer()
  timer:start(0, 1, vim.schedule_wrap(function()
    observations = observations + 1
    local text = buffer.lines(transcript)
    -- A backlog may yield between patches, but only at a complete revision.
    assert(#text == 1 and text[1] == "frame " .. (owner.transcript.revision or 0), "a partial patch reached the main loop")
  end))
  local initial_publications = publications
  requests[2].callback({ patch = patch })
  -- The transcript reaches revision 64 before the status document of the same reply is applied, so
  -- the case awaits the batch's one publication and then checks that it came after the final patch.
  wait_until(function() return publications > initial_publications end, "patch backlog was never published")
  assert(owner.transcript.revision == 64, "batch notified before its final revision")
  assert(publications == initial_publications + 1, "one batch notified more than once")
  wait_until(function() return #requests == 3 end, "in-flight burst lost its trailing update")
  assert(requests[3].params.revision == 64, "trailing refresh did not request the applied revision")
  requests[3].callback({ patch = {} })
  assert(#requests == 3, "an in-flight burst dispatched more than one trailing refresh")
  timer:stop()
  timer:close()
  assert(observations > 0)
  input.attach(state, function() end)
  ---@type string[]
  local prompt_rows = {}
  for index = 1, 5000 do prompt_rows[index] = string.rep("complete prompt ", 5) end
  local prompt = table.concat(prompt_rows, "\n")
  assert(#prompt > 65536)
  buffer.set(composer, prompt_rows)
  local submitted = false
  require("forge.views.harness.prompt_submission").start(state,
    { text = prompt, context = assert(owner.capture_prompt()) }, function(result, failure)
    assert(result and not failure, failure)
    submitted = true
  end)
  local submission = host.requests[#host.requests]
  assert(submission.parameters.action.kind == "submit"
    and submission.parameters.action.message.text == prompt, "large composer draft lost content")
  host.complete(submission)
  assert(submitted, "large composer submission did not finish")
  owner.sync()
  assert(owner.close())
  local closed_count = #requests
  vim.wait(100, function() return false end, 1)
  assert(#requests == closed_count, "closed presentation dispatched a pending refresh")
end

T["sections"] = function()
  local client = require("forge.client")
  local expanded, revision, generation = false, 0, 1
  local section_id = "tools"
  local requests, notices = {}, {}
  local held, deferred = {}, false
  local owner
  local transcript = buffer.scratch()
  local composer = buffer.scratch()
  local window = vim.api.nvim_get_current_win()
  local tool_lines = {}
  for index = 1, 65 do tool_lines[index] = "Tool call " .. index end
  vim.api.nvim_win_set_buf(window, transcript)
  local function snapshot(document)
    local value = { document = document, revision = revision, block = {
      { id = "heading", text = { "Tools" }, metadata = {
        node = { id = section_id, kind = "tool_group", lifecycle = "settled", generation = generation, order = 0, more = false,
          content_revision = revision, loaded_rows = expanded and #tool_lines or 0, loaded_bytes = 0,
          display = expanded and "full" or "heading", default_display = "heading", expansion = expanded },
        target = {}, decoration = {}, editable_region = {},
        section = { { id = section_id, revision = revision, open = expanded, more = false } },
        fold = { { id = section_id, start = { row = 0, column = 0 },
          ["end"] = { block = expanded and "body" or "heading",
            position = { row = expanded and #tool_lines or 1, column = 0 } }, closed = not expanded } },
      } },
      { id = "body", text = tool_lines,
        metadata = { target = {}, decoration = {}, editable_region = {} } },
    } }
    if not expanded then table.remove(value.block) end
    return value
  end
  client.host_is_accepting = function() return true end
  client.request = function(request_specification, callback)
    local params = request_specification.params or {}

    callback = dofile("nvim/lua/forge/tests/support/presentation_status.lua")(params, callback)
    requests[#requests + 1] = params
    if deferred and (params.operation == "node" or params.operation == "sync") then
      held[#held + 1] = { params = params, callback = callback }
      return
    end
    if params.operation == "background_terminals" then callback({ supported = false })
    elseif params.operation == "open" then
      vim.schedule(function() callback({ transcript = snapshot(params.document) }) end)
    elseif params.operation == "node" then
      expanded = params.expanded
      revision = revision + 1
      callback({})
    elseif params.operation == "sync" then callback({ snapshot = snapshot(params.document) })
    else callback({}) end
  end
  local function respond(failure)
    local pending = assert(table.remove(held, 1), "no held request")
    if failure then pending.callback(nil, failure, { code = "request_failed" })
    elseif pending.params.operation == "node" then
      if pending.params.generation == generation then expanded = pending.params.expanded end
      revision = revision + 1
      pending.callback({})
    else pending.callback({ snapshot = snapshot(pending.params.document) }) end
    return pending.params.operation
  end
  local function body_loaded()
    return buffer.line(transcript, 2) == tool_lines[1]
  end
  MiniTest.finally(function() if owner then pcall(owner.close) end end)
  owner = require("forge.views.harness.presentation").open({
    session_id = "sections", transcript_buffer = transcript, composer_buffer = composer,
    transcript_window = window, is_alive = function() return true end,
    notice = function(message) notices[#notices + 1] = message end,
  }, function() end)
  wait_until(function() return owner.ready end, "section presentation did not become ready")
  eq(owner.transcript.block.heading.metadata.node.display, "heading")
  eq(buffer.lines(transcript), { "Tools" })
  local loading_namespace = vim.api.nvim_get_namespaces()["ForgeHarnessLoading" .. transcript]
  local collapsed_lines = buffer.lines(transcript)
  deferred = true
  assert(owner.toggle_heading(window))
  assert(owner.transcript.block.heading.metadata.node.display == "heading", "unloaded fold opened before delivery")
  assert(owner.transcript.fold_loading[window].tools, "opening did not publish loading state")
  assert(#vim.api.nvim_buf_get_extmarks(transcript, loading_namespace, 0, -1, {}) == 0,
    "pending expansion displayed a loading marker")
  assert(vim.deep_equal(buffer.lines(transcript), collapsed_lines),
    "pending expansion replaced the collapsed heading")
  assert(not body_loaded())
  eq(respond(), "node")
  wait_until(function() return #held > 0 end, "node acknowledgement did not request the section body")
  assert(owner.transcript.block.heading.metadata.node.display == "heading", "fold opened on acknowledgement before content")
  assert(#vim.api.nvim_buf_get_extmarks(transcript, loading_namespace, 0, -1, {}) == 0,
    "acknowledged expansion displayed a loading marker before content arrived")
  assert(not body_loaded())
  eq(respond(), "sync")
  wait_until(function()
    return body_loaded() and owner.transcript.block.heading.metadata.node.display == "full"
  end, "opening the native fold did not demand its body")
  eq(vim.api.nvim_buf_get_lines(transcript, 1, -1, false), tool_lines)
  assert(not owner.transcript.fold_loading[window], "loaded fold retained loading state")
  assert(vim.api.nvim_win_get_cursor(window)[1] == 1,
    "section expansion followed the tail instead of retaining its heading")
  deferred = false
  vim.api.nvim_win_set_cursor(window, { 1, 0 })
  assert(owner.toggle_heading(window))
  wait_until(function()
    return not body_loaded()
  end, "closing the native fold retained its body")
  eq(buffer.lines(transcript), { "Tools" })
  deferred = true
  assert(owner.toggle_heading(window))
  assert(owner.toggle_heading(window))
  assert(not owner.transcript.fold_loading[window], "second toggle did not cancel loading")
  eq(respond(), "node")
  eq(respond(), "node")
  wait_until(function() return #held > 0 end, "cancelled expansion did not request a sync")
  eq(respond(), "sync")
  wait_until(function() return not owner.syncing and not owner.applying end, "cancelled delivery did not settle the presentation")
  assert(owner.transcript.block.heading.metadata.node.display == "heading" and not body_loaded(), "cancelled delivery reopened the fold")
  assert(#notices == 0, table.concat(notices, "\n"))
  assert(owner.toggle_heading(window))
  respond("fixture delivery failure")
  assert(owner.transcript.block.heading.metadata.node.display == "heading" and not body_loaded())
  assert(not owner.transcript.fold_loading[window], "failed request retained loading state")
  local failure_marks = vim.api.nvim_buf_get_extmarks(transcript, loading_namespace, 0, -1, { details = true })
  assert(#failure_marks == 1 and failure_marks[1][4].virt_text[1][1]:find("Section unavailable", 1, true),
    "failed expansion lost its retry feedback")
  assert(#notices == 0 and owner.section_failure.tools:find("fixture delivery failure", 1, true))
  assert(not require("forge.views.harness.health").notice({ presentation = owner }), "section failure escaped its local scope")
  deferred = false
  assert(owner.toggle_heading(window))
  wait_until(function() return body_loaded() and owner.transcript.block.heading.metadata.node.display == "full" end, "failed opening was not retryable")
  assert(owner.toggle_heading(window))
  wait_until(function() return not body_loaded() end, "closing the retried fold retained its body")
  deferred = true
  assert(owner.toggle_heading(window))
  generation = generation + 1
  eq(respond(), "node")
  wait_until(function() return #held > 0 end, "retired node generation did not request a sync")
  eq(respond(), "sync")
  wait_until(function() return #held > 0 end, "retired node generation did not reconcile the opening")
  assert(held[1].params.operation == "node" and held[1].params.generation == generation)
  eq(respond(), "node")
  wait_until(function() return #held > 0 end, "replacement node generation did not request a sync")
  eq(respond(), "sync")
  assert(body_loaded() and not owner.section_failure.tools, "generation replacement became a section failure")

  deferred = false
  owner.set_section(section_id, false, false)
  wait_until(function() return not body_loaded() and not owner.syncing end, "closing the replacement fold did not settle")
  deferred = true
  for _, next_section in ipairs({ "tools", "settled-tools" }) do
    owner.sync()
    wait_until(function() return #held > 0 end, "the snapshot request was not held")
    assert(owner.toggle_heading(window))
    local previous_section = section_id
    section_id, generation, revision = next_section, generation + 1, revision + 1
    eq(respond(), "sync")
    wait_until(function() return #held > 0 end, "the stale node request was not delivered")
    eq(held[1].params.node, previous_section)
    eq(respond("obsolete section request"), "node")
    eq(owner.section_failure[previous_section], nil)
    eq(owner.transcript.fold_loading[window], nil)
    eq(owner.failure, nil)
  end
  eq(notices, {})
  local sequence = 0
  for _, request in ipairs(requests) do
    if request.operation == "node" then
      assert(request.sequence > sequence)
      sequence = request.sequence
    end
  end
end

T["timeline_position"] = function()
  local client = require("forge.client")
  local pending = {}
  client.host_is_accepting = function() return true end
  client.request = function(request_specification, callback)
    local params = request_specification.params or {}

    callback = dofile("nvim/lua/forge/tests/support/presentation_status.lua")(params, callback)
    if params.operation == "background_terminals" then callback({ supported = false }) return end
    pending[#pending + 1] = { params = params, callback = callback }
  end

  local function take(operation)
    wait_until(function() return #pending > 0 end, "missing " .. operation)
    local request = table.remove(pending, 1)
    assert(request and request.params.operation == operation, "expected " .. operation .. ", got " .. vim.inspect(request and request.params))
    return request
  end

  local function snapshot(document, revision, count)
    local rows = {}
    for row = 1, count do rows[row] = "source row " .. row end
    return { document = document, revision = revision, block = {
      { id = "body", text = rows, metadata = { target = {}, decoration = {}, editable_region = {} } },
    } }
  end

  local transcript = buffer.scratch()
  local composer = buffer.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, transcript)
  local owner = require("forge.views.harness.presentation").open({
    session_id = "position", transcript_buffer = transcript, composer_buffer = composer,
    transcript_window = window, is_alive = function() return true end,
    notice = function(message) error(message) end,
  }, function(value, message) assert(value and not message) end)
  assert(vim.wo[window].signcolumn == "yes:1" and vim.wo[window].statuscolumn:find("forge.nodes", 1, true)
    and not vim.wo[window].foldenable and vim.wo[window].foldcolumn == "0",
    "initial transcript must use the shared fold marker column")
  local opening = take("open")
  opening.callback({ transcript = snapshot(opening.params.document, 0, 80),
    composer = snapshot(opening.params.composer, 0, 1) })
  local revision = 0
  local function sync(count)
    revision = revision + 1
    take("sync").callback({ snapshot = snapshot(opening.params.document, revision, count) })
  end
  vim.fn.winrestview({ lnum = 40, col = 4, topline = 30 })
  local parent = vim.fn.winsaveview()
  owner.select_agent("child")
  vim.fn.winrestview({ lnum = 45, col = 5, topline = 34 })
  parent = vim.fn.winsaveview()
  take("select_agent").callback({})
  vim.fn.winrestview({ lnum = 48, col = 6, topline = 36 })
  parent = vim.fn.winsaveview()
  sync(8)
  vim.api.nvim_win_set_cursor(window, { 3, 2 })
  owner.select_agent(nil)
  take("select_agent").callback({})
  sync(80)
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(window), { 48, 6 }), "parent cursor was lost")
  assert(vim.fn.winsaveview().topline == parent.topline, "parent viewport was lost")
  owner.select_agent("child")
  take("select_agent").callback({})
  sync(8)
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(window), { 3, 2 }), "child cursor was lost")

  -- A selection queued during refresh captures the outgoing view only after that refresh settles.
  owner.sync()
  wait_until(function() return #pending == 1 end, "refresh did not dispatch its sync request")
  owner.select_agent(nil)
  assert(#pending == 1, "timeline selection raced a refresh")
  sync(8)
  take("select_agent").callback({})
  sync(80)
  eq(vim.api.nvim_win_get_cursor(window), { 48, 6 })
  eq(#pending, 0)
  owner.highlight()
  local highlighting = take("highlight")
  owner.highlight()
  assert(#pending == 0, "syntax analysis was started twice")
  owner.select_agent("child")
  assert(#pending == 0, "timeline selection bypassed an in-flight presentation request")
  highlighting.callback({})
  take("select_agent").callback({})
  sync(8)
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(window), { 3, 2 }),
    "timeline selection lost the saved child position")
  eq(#pending, 0)

  owner.select_agent(nil)
  take("select_agent").callback({})
  local prepared = take("sync")
  revision = revision + 1
  prepared.callback({ snapshot = snapshot(opening.params.document, revision, 6000) })
  assert(owner.transcript.update_pending, "large timeline did not yield during preparation")
  vim.api.nvim_win_set_cursor(window, { 5, 1 })
  wait_until(function() return not owner.transcript.update_pending end, "large timeline preparation did not finish", { timeout_ms = 4000 })
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(window), { 48, 6 }), "return did not restore parent history")
  owner.select_agent("child")
  take("select_agent").callback({})
  sync(8)
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(window), { 5, 1 }),
    "timeline switch lost movement made during asynchronous preparation")

  owner.select_agent(nil)
  take("select_agent").callback({})
  vim.api.nvim_win_set_cursor(window, { 6, 2 })
  take("sync").callback({ patch = {} })
  owner.select_agent("child")
  take("select_agent").callback({})
  sync(8)
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(window), { 6, 2 }),
    "unchanged timeline switch did not capture its outgoing view")
  owner.close()
  take("close").callback({})
end

-- Opens a presentation whose `session.active.document` requests wait in `pending` until the case answers
-- them through `take`. Returns the fixture's handles.
local function pending_presentation(fixture_options)
  fixture_options = fixture_options or {}
  local client = require("forge.client")
  local pending, notices, opened = {}, {}, {}
  client.host_is_accepting = function() return true end
  client.request = function(request_specification, callback)
    local params = request_specification.params or {}
    callback = dofile("nvim/lua/forge/tests/support/presentation_status.lua")(params, callback)
    if params.operation == "background_terminals" then callback({ supported = false }) return end
    pending[#pending + 1] = { params = params, callback = callback }
  end
  local function take(operation)
    wait_until(function() return #pending > 0 end, "missing " .. operation)
    local request = table.remove(pending, 1)
    assert(request.params.operation == operation, "expected " .. operation .. ", got " .. vim.inspect(request.params))
    return request
  end
  local function snapshot(document, revision)
    return { document = document, revision = revision, block = {
      { id = "body", text = { "transcript row" }, metadata = { target = {}, decoration = {}, editable_region = {} } },
    } }
  end
  local transcript = buffer.scratch()
  local composer = buffer.scratch({ "unsent draft" })
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, transcript)
  local owner = require("forge.views.harness.presentation").open({
    session_id = "pending-fixture", transcript_buffer = transcript, composer_buffer = composer,
    transcript_window = window, is_alive = function() return true end,
    notice = function(message) notices[#notices + 1] = message end,
  }, function(value, failure) opened[#opened + 1] = { owner = value, failure = failure } end)
  MiniTest.finally(function() pcall(owner.close) end)
  local fixture = { owner = owner, pending = pending, notices = notices, opened = opened, take = take,
    snapshot = snapshot, transcript = transcript, composer = composer, window = window }
  if fixture_options.ready ~= false then
    local opening = take("open")
    opening.callback({ transcript = snapshot(opening.params.document, 0) })
    wait_until(function() return owner.ready end, "fixture presentation did not become ready")
    fixture.document = opening.params.document
  end
  return fixture
end

T["steering_handoff_publishes_the_final_revision_and_hint_together"] = function()
  local fixture = pending_presentation()
  local owner = fixture.owner
  local status = fixture.document .. ":status"
  local pending = fixture.snapshot(status, 1)
  pending.block[1].id = "harness:staging"
  pending.block[1].text = { "Steering active turn", "• first direction", "• second direction" }
  owner.sync()
  fixture.take("sync").callback({ status = pending, can_interrupt_steering = true, patch = {} })
  wait_until(function() return owner.can_interrupt_steering end, "steering was not staged")

  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local perf = require("forge.infra.perf")
  local timing
  stub(perf, "timing_enabled", function() return true end)
  stub(perf, "event", function(_, name, payload)
    if name == "ui.staging_commit" then timing = payload end
  end)
  local cooperative = require("forge.cooperative")
  local checkpoint = cooperative.checkpoint
  local intermediate
  stub(cooperative, "checkpoint", function(units)
    if owner.transcript.revision == 1 then
      vim.schedule(function() intermediate = owner.transcript.revision end)
      units = 1024
    end
    checkpoint(units)
  end)
  local published
  local render = owner.status_view.render
  stub(owner.status_view, "render", function(view, ...)
    if view.snapshot.revision == 2 and not published then
      published = { owner.transcript.revision, owner.can_interrupt_steering }
    end
    return render(view, ...)
  end)
  local function patch(base, text)
    return { document = fixture.document, base = base, next = base + 1,
      base_rows = 1, next_rows = 1, base_blocks = 1, next_blocks = 1,
      text_edit = { { start_row = 0, removed_rows = 1, text = { text } } },
      block_edit = {}, removed_block = {}, metadata_edit = {} }
  end
  owner.sync()
  fixture.take("sync").callback({ status = { document = status, revision = 2, block = {} },
    patch = { patch(0, "first direction"), patch(1, "first direction and second direction") } })
  wait_until(function() return not owner.syncing end, "the handoff did not settle")
  eq(published, { 2, false })
  eq(timing.patch_count, 2)
  eq(timing.sync_ms >= timing.commit_ms, true)
  eq(buffer.line(fixture.transcript, 1), "first direction and second direction")
  eq(intermediate == 1, false)
end

T["open_failure_keeps_composer"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  -- A failure inside the open callback reaches `fail` before the presentation is ready.
  stub(require("forge.views.harness.status_view"), "apply", function() error("status fixture failure") end)
  local fixture = pending_presentation({ ready = false })
  local opening = fixture.take("open")
  opening.callback({ transcript = fixture.snapshot(opening.params.document, 0) })
  wait_until(function() return #fixture.opened == 1 end, "failed open did not report to its caller")
  assert(fixture.opened[1].failure:find("status fixture failure", 1, true), vim.inspect(fixture.opened))
  wait_until(function() return fixture.owner.closed end, "failed open did not close the presentation")
  assert(vim.api.nvim_buf_is_valid(fixture.composer), "failed open deleted the caller's composer")
  eq(buffer.line(fixture.composer, 1), "unsent draft")
end

T["transcript_scroll_keeps_loaded_history"] = function()
  local fixture = pending_presentation({ ready = false })
  local opening = fixture.take("open")
  local transcript = fixture.snapshot(opening.params.document, 0)
  for index = 1, 65 do
    transcript.block[index] = {
      id = "exchange-" .. index, text = { "exchange " .. index },
      metadata = { target = {}, decoration = {}, editable_region = {} },
    }
  end
  opening.callback({ transcript = transcript })
  wait_until(function() return fixture.owner.ready end, "transcript did not open")
  vim.api.nvim_win_set_cursor(fixture.window, { 1, 0 })
  vim.api.nvim_exec_autocmds("WinScrolled", { group = fixture.owner.group })
  local scrolled = false
  vim.schedule(function() scrolled = true end)
  wait_until(function() return scrolled end, "scroll observer did not settle")
  eq(fixture.pending, {})
  eq(buffer.line(fixture.transcript, 1), "exchange 1")
  eq(buffer.line(fixture.transcript, 65), "exchange 65")
  eq(buffer.line(fixture.composer, 1), "unsent draft")
end

T["open_survives_buffer_swap"] = function()
  local fixture = pending_presentation({ ready = false })
  local opening = fixture.take("open")
  -- The session picker previews another session in the transcript window while `open` is in flight.
  local preview = buffer.scratch({ "preview" })
  vim.api.nvim_win_set_buf(fixture.window, preview)
  opening.callback({ transcript = fixture.snapshot(opening.params.document, 0) })
  wait_until(function() return #fixture.opened == 1 end, "open callback did not run while the window showed another buffer")
  assert(fixture.opened[1].owner == fixture.owner and not fixture.opened[1].failure, vim.inspect(fixture.opened[1].failure))
  assert(fixture.owner.ready, "presentation did not become ready")
end

T["resize_burst_captures_one_profile_per_view"] = function()
  local fixture = pending_presentation()
  local width = require("forge.width")
  local capture, calls = width.capture, 0
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(width, "capture", function(window)
    calls = calls + 1
    local profile = capture(window)
    profile.columns = profile.columns + 1
    return profile
  end)
  for _ = 1, 10 do vim.api.nvim_exec_autocmds("WinResized", { group = fixture.owner.status_view.group }) end
  local resize = fixture.take("resize")
  eq(calls, 1)
  fixture.owner.resize()
  resize.callback({})
  fixture.take("sync").callback({ patch = {} })
  fixture.owner.resize()
  eq(#fixture.pending, 0)
end

T["resize_failure_continues"] = function()
  local fixture = pending_presentation()
  vim.cmd("vsplit")
  fixture.owner.refresh_views()
  local opened_view = fixture.take("open_view")
  opened_view.callback({})
  -- Answer the refresh that the new view requests before measuring widths.
  fixture.take("sync").callback({ patch = {} })
  wait_until(function() return not fixture.owner.syncing end, "view refresh did not settle")
  -- Both windows must differ from the profiles acknowledged when they opened.
  vim.api.nvim_win_set_width(fixture.window, vim.api.nvim_win_get_width(fixture.window) - 3)
  fixture.owner.resize()
  local first = fixture.take("resize")
  first.callback(nil, "resize fixture failure", { code = "invalid_request" })
  local second = fixture.take("resize")
  assert(second.params.view ~= first.params.view, "the remaining view's width was not sent")
  second.callback({})
  eq(fixture.notices, { "resize fixture failure" })
  fixture.take("sync").callback({ patch = {} })
  fixture.owner.resize()
  eq(fixture.take("resize").params.view, first.params.view)
end

T["select_agent_reports_failure"] = function()
  local fixture = pending_presentation()
  local settled = {}
  local function record(label)
    return function(failure, superseded) settled[#settled + 1] = { label = label, failure = failure, superseded = superseded } end
  end
  -- The call without a callback keeps its existing behavior.
  fixture.owner.select_agent("child")
  fixture.take("select_agent").callback(nil, "selection fixture failure", { code = "invalid_request" })
  eq(fixture.owner.timeline_key, "main")

  fixture.owner.select_agent("child", record("failed"))
  fixture.take("select_agent").callback(nil, "selection fixture failure", { code = "invalid_request" })
  eq(settled, { { label = "failed", failure = "selection fixture failure" } })
  eq(fixture.owner.timeline_key, "main")

  -- A selection deferred behind an in-flight refresh is superseded by a later one.
  settled = {}
  fixture.owner.sync()
  local refresh = fixture.take("sync")
  fixture.owner.select_agent("child", record("superseded"))
  fixture.owner.select_agent("other", record("selected"))
  eq(settled, { { label = "superseded", superseded = true } })
  refresh.callback({ patch = {} })
  local selection = fixture.take("select_agent")
  eq(selection.params.run_id, "other")
  selection.callback({})
  eq(settled[2], { label = "selected" })
  eq(fixture.owner.timeline_key, "other")

  -- The selection's own refresh is still in flight, so an unchanged selection settles once it lands.
  fixture.owner.select_agent("other", record("unchanged"))
  eq(settled[3], nil)
  fixture.take("sync").callback({ patch = {} })
  eq(settled[3], { label = "unchanged" })
end

T["select_agent_reveals_the_addressed_exchange_after_sync"] = function()
  local fixture = pending_presentation()
  local owner = fixture.owner
  owner.sync()
  local refresh = fixture.take("sync")
  owner.select_agent("child", nil, "follow", "941")
  refresh.callback({ patch = {} })
  local selection = fixture.take("select_agent")
  eq(selection.params.run_id, "child")
  eq(selection.params.exchange_id, "941")
  selection.callback({})

  local update = fixture.snapshot(fixture.document, 1)
  local function entry(id, exchange_id, text)
    return { id = id, text = { text },
      metadata = { transcript_exchange = exchange_id, target = {}, decoration = {}, editable_region = {} } }
  end
  update.block = {
    entry("935:prompt", "935", "Previous assignment"),
    entry("941:separator", "941", ""),
    entry("941:start", "941", "Addressed assignment"),
    entry("941:response", "941", "Addressed response"),
    entry("993:prompt", "993", "Latest assignment"),
  }
  fixture.take("sync").callback({ snapshot = update })
  wait_until(function() return not owner.syncing end, "child timeline must finish applying")
  eq(vim.api.nvim_win_get_cursor(fixture.window), { 3, 0 })
  eq(fixture.notices, {})
end

local function transcript_history()
  local history = { revision = 0 }
  local client = require("forge.client")
  local request_list = {}
  client.host_is_accepting = function() return true end
  client.request = function(request_specification, callback)
    local params = request_specification.params or {}

    callback = dofile("nvim/lua/forge/tests/support/presentation_status.lua")(params, callback)
    if params.operation == "background_terminals" then callback({ supported = false }) return end
    if params.operation == "resize" then callback({}) return end
    request_list[#request_list + 1] = { params = params, callback = callback }
  end

  history.blocks = {}
  local function snapshot(document, revision, line_list)
    local block_list = {}
    for row, line in ipairs(line_list) do
      block_list[#block_list + 1] = { id = "row:" .. row, text = { line },
        metadata = { target = {}, decoration = {}, editable_region = {} } }
      if line:find("Working", 1, true) == 1 then
        block_list[#block_list].metadata.status = { row = 0, animated = true }
      end
    end
    vim.list_extend(block_list, vim.deepcopy(history.blocks))
    return { document = document, revision = revision, block = block_list }
  end

  local owner
  MiniTest.finally(function() if owner and not owner.closed then pcall(owner.close) end end)
  local transcript = buffer.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, transcript)
  vim.wo[window].wrap = true
  vim.cmd("belowright 3new")
  local composer = vim.api.nvim_get_current_buf()
  local composer_window = vim.api.nvim_get_current_win()
  local line_list = {}
  for row = 1, 60 do line_list[row] = "response row " .. row end
  line_list[#line_list + 1] = "Working · 1s"
  line_list[#line_list + 1] = "Inspecting the current thought"
  owner = require("forge.views.harness.presentation").open({
    session_id = "follow-test", transcript_buffer = transcript, composer_buffer = composer,
    transcript_window = window, composer_window = composer_window, is_alive = function() return true end,
    notice = function(message) error(message) end,
  }, function(value, error_message) assert(value and not error_message) end)
  local opening = table.remove(request_list, 1)
  opening.callback({ transcript = snapshot(opening.params.document, 0, line_list) })
  wait_until(function() return owner.ready end, "opening did not finish")
  assert(vim.api.nvim_get_current_win() == composer_window, "opening stole composer focus")
  assert(vim.api.nvim_win_get_cursor(window)[1] == #line_list, "opening did not position the initial tail")

  local function await_publication()
    wait_until(function()
      return owner.failure or owner.transcript.revision == history.revision and not owner.applying
    end, owner.transcript.diagnostic or "transcript publication did not finish")
    assert(not owner.failure, owner.failure)
    assert(owner.transcript.status == "Applied", owner.transcript.diagnostic)
  end
  local function take_refresh()
    owner.sync()
    wait_until(function()
      return #request_list > 0 and request_list[#request_list].params.operation == "sync"
    end, "missing timeline refresh: " .. vim.inspect({ failure = owner.failure, requests = request_list,
      applying = owner.applying, syncing = owner.syncing }))
    return table.remove(request_list)
  end
  local function publish(pending)
    history.revision = history.revision + 1
    pending.callback({ snapshot = snapshot(opening.params.document, history.revision, line_list) })
    await_publication()
  end
  local function refresh()
    publish(take_refresh())
  end
  local function expect_position(target_window, expected, label)
    local actual = vim.api.nvim_win_get_cursor(target_window)
    assert(vim.deep_equal(actual, expected), label .. ": " .. vim.inspect(actual))
  end

  local function open_sibling()
    local second_window = vim.api.nvim_open_win(transcript, false, { split = "right" })
    owner.refresh_views()
    wait_until(function() return #request_list > 0 end, "missing second view request")
    local view_request = table.remove(request_list)
    eq(view_request.params.operation, "open_view")
    view_request.callback({})
    return second_window
  end
  history.window, history.composer_window, history.transcript = window, composer_window, transcript
  history.owner, history.request_list, history.open_sibling = owner, request_list, open_sibling
  history.refresh, history.take_refresh, history.await_publication = refresh, take_refresh, await_publication
  history.publish, history.lines, history.expect_position = publish, line_list, expect_position
  return history
end

local function live_transcript()
  local history = transcript_history()
  local window, transcript, composer_window = history.window, history.transcript, history.composer_window
  local second_window = history.open_sibling()
  local line_list, refresh = history.lines, history.refresh
  local layout = require("forge.views.harness.layout")
  vim.api.nvim_win_set_config(second_window, { relative = "editor", row = 0, col = 0,
    width = 30, height = 3, style = "minimal" })
  layout.configure_transcript_window(window)
  vim.wo[window].winbar = "Harness"
  layout.attach_scroll_boundary(transcript, window)
  vim.api.nvim_win_set_height(window, 10)

  ---@param identity string
  ---@param lines string[]
  local function begin_response(identity, lines)
    history.blocks = {
      { id = identity .. ":prompt", text = { "Prompt for " .. identity }, metadata = {
        target = {}, decoration = {}, editable_region = {},
        node = { id = identity .. ":prompt", kind = "message", lifecycle = "settled", display = "full",
          default_display = "full", generation = 1, more = false, content_revision = 1,
          loaded_rows = 1, loaded_bytes = 24, order = 0 },
        layout = { indent = 2, marker = { text = "*", capture = "ForgeHarnessPrompt" } },
      } },
      { id = identity .. ":summary", text = { "Exchange activity" }, metadata = {
        target = {}, decoration = {}, editable_region = {},
        node = { id = identity, kind = "exchange", lifecycle = "live", display = "full", generation = 1,
          default_display = "full", more = false, content_revision = 1, loaded_rows = 1, loaded_bytes = 17, order = 0 },
      } },
      { id = identity .. ":response", text = lines, metadata = {
        target = {}, decoration = {}, editable_region = {},
        node = { id = identity .. ":response", kind = "message", lifecycle = "live",
          display = "full", default_display = "full", generation = 1, more = false, content_revision = 1,
          loaded_rows = #lines, loaded_bytes = #table.concat(lines, "\n"), order = 1 },
        layout = { indent = 2, marker = { text = "*", capture = "ForgeHarnessResponse" } },
      } },
    }
    refresh()
    vim.api.nvim_win_set_cursor(window, { 12, 4 })
    vim.api.nvim_win_call(window, function() vim.cmd("normal! zt") end)
  end

  local function finish_response()
    history.blocks[2].metadata.node.lifecycle = "settled"
    refresh()
  end

  local function expect_prompt_at_top(target_window, label)
    vim.cmd("redraw")
    vim.api.nvim_win_call(target_window, function()
      local view = vim.fn.winsaveview()
      assert(view.topline == #line_list + 1 and view.skipcol == 0, label .. ": " .. vim.inspect(view))
    end)
    assert(vim.api.nvim_get_current_win() == composer_window, label .. ": focus changed")
  end

  local function expect_revealed(label)
    local first = #line_list + 2
    local last = vim.api.nvim_buf_line_count(transcript)
    vim.cmd("redraw")
    vim.api.nvim_win_call(window, function()
      assert(vim.fn.line("w0") <= first and vim.fn.line("w$") == last, label)
      local start = vim.fn.winsaveview().topline - 1
      local measured = vim.api.nvim_win_text_height(window, { start_row = start, end_row = last - 1 })
      assert(measured.all <= vim.api.nvim_win_get_height(window) - 1, label .. ": wrapped tail clipped")
    end)
    assert(vim.api.nvim_get_current_win() == composer_window, label .. ": focus changed")
  end

  history.begin_response, history.finish_response = begin_response, finish_response
  history.expect_prompt_at_top, history.expect_revealed = expect_prompt_at_top, expect_revealed
  history.second_window = second_window
  return history
end

T["thought_updates_and_appends_leave_the_cursor_in_place"] = function()
  local history = transcript_history()
  vim.api.nvim_win_set_cursor(history.window, { #history.lines, 4 })
  local thought_cursor = vim.api.nvim_win_get_cursor(history.window)
  history.lines[#history.lines] = "Inspecting the current thought and its updated status"
  history.refresh()
  history.expect_position(history.window, thought_cursor, "thought snapshot moved the cursor to its end")
  assert(vim.api.nvim_get_current_win() == history.composer_window, "thought snapshot stole composer focus")

  local pending = history.take_refresh()
  history.lines[#history.lines] = string.rep("wrapped thought ", 80) .. "end"
  history.revision = history.revision + 1
  pending.callback({ patch = { {
    document = history.owner.document, base = history.revision - 1, next = history.revision,
    base_rows = #history.lines, next_rows = #history.lines, base_blocks = #history.lines, next_blocks = #history.lines,
    block_edit = {}, removed_block = {},
    text_edit = { { start_row = #history.lines - 1, removed_rows = 1, text = { history.lines[#history.lines] } } },
    metadata_edit = { { block = "row:" .. #history.lines, row_count = 1,
      metadata = { target = {}, decoration = {}, editable_region = {} } } },
  } } })
  history.expect_position(history.window, thought_cursor, "wrapped thought patch moved the cursor")

  history.owner.follow_tail()
  local previous_tail = vim.api.nvim_win_get_cursor(history.window)
  history.lines[#history.lines + 1] = "new output after the thought"
  history.refresh()
  history.expect_position(history.window, previous_tail, "append resumed automatic following")
end

T["history_navigation_wins_over_in_flight_publication"] = function()
  local history = transcript_history()
  vim.api.nvim_set_current_win(history.window)
  vim.api.nvim_win_set_cursor(history.window, { 12, 4 })
  vim.cmd("normal! zt")
  local reading_view = vim.fn.winsaveview()
  history.lines[#history.lines] = "updated background output"
  history.refresh()
  history.expect_position(history.window, { 12, 4 }, "focused history cursor moved")
  assert(vim.fn.winsaveview().topline == reading_view.topline, "history viewport moved")

  local pending = history.take_refresh()
  vim.api.nvim_win_set_cursor(history.window, { 15, 5 })
  vim.api.nvim_set_current_win(history.composer_window)
  history.publish(pending)
  history.expect_position(history.window, { 15, 5 }, "delayed response lost movement before publication")
end

T["each_transcript_window_keeps_its_own_reading_position"] = function()
  local history = transcript_history()
  history.second_window = history.open_sibling()
  vim.api.nvim_win_set_cursor(history.window, { 15, 5 })
  vim.api.nvim_win_set_cursor(history.second_window, { #history.lines, 3 })
  history.lines[#history.lines] = "updated output shown in both windows"
  history.refresh()
  history.expect_position(history.window, { 15, 5 }, "sibling publication moved the history cursor")
  history.expect_position(history.second_window, { #history.lines, 3 }, "sibling publication moved the tail cursor")
  local pending = history.take_refresh()
  pending.callback({ patch = {} })
  history.expect_position(history.window, { 15, 5 }, "empty refresh moved the history cursor")
  history.expect_position(history.second_window, { #history.lines, 3 }, "empty refresh moved the tail cursor")
  assert(vim.api.nvim_get_current_win() == history.composer_window, "refresh changed focused window")

  pending = history.take_refresh()
  history.revision = history.revision + 1
  pending.callback({ patch = { {
    document = history.owner.document, base = history.revision - 1, next = history.revision,
    base_rows = #history.lines, next_rows = #history.lines, base_blocks = #history.lines, next_blocks = #history.lines,
    block_edit = {}, removed_block = {}, text_edit = {},
    metadata_edit = { { block = "row:61", row_count = 1,
      metadata = { target = {}, decoration = {}, editable_region = {}, status = { row = 0, animated = false } } } },
  } } })
  history.expect_position(history.window, { 15, 5 }, "status metadata moved the history cursor")
  history.expect_position(history.second_window, { #history.lines, 3 }, "status metadata moved the tail cursor")
end

local function running_tool()
  local history = live_transcript()
  history.begin_response("live-progress", { "Running tool" })
  history.blocks[3].metadata.node.kind = "tool"
  history.blocks[3].metadata.node.parent = history.blocks[2].metadata.node.id
  history.blocks[3].metadata.layout = nil
  history.refresh()
  return history
end

T["live_progress_respects_selection_and_publication_time_focus"] = function()
  local history = running_tool()
  history.expect_revealed("live tool without a response did not follow from the composer")
  history.expect_position(history.window, { vim.api.nvim_buf_line_count(history.transcript), #"Running tool" - 1 },
    "live tool did not position the tail")
  vim.api.nvim_win_set_cursor(history.window, { 12, 4 })
  local pending = history.take_refresh()
  pending.callback({ patch = {} })
  history.expect_position(history.window, { 12, 4 }, "unchanged publication replayed live following")

  pending = history.take_refresh()
  vim.api.nvim_set_current_win(history.window)
  vim.cmd("normal! vll")
  local progress_cursor, progress_anchor = vim.api.nvim_win_get_cursor(history.window), vim.fn.getpos("v")
  local progress_view = vim.fn.winsaveview()
  history.blocks[3].text = { "Running tool with more output" }
  history.publish(pending)
  history.expect_position(history.window, progress_cursor, "live update ignored transcript focus at publication")
  assert(vim.fn.mode() == "v" and vim.deep_equal(vim.fn.getpos("v"), progress_anchor),
    "live following changed the reading selection")
  assert(vim.fn.winsaveview().topline == progress_view.topline, "live following moved the focused viewport")
  vim.cmd("normal! \27")

  pending = history.take_refresh()
  vim.api.nvim_set_current_win(history.composer_window)
  history.blocks[3].text = { "Tool finished", "Next tool is running", string.rep("output ", 20) .. "end" }
  history.publish(pending)
  history.expect_revealed("live following used request-time rather than publication-time focus")
  assert(vim.api.nvim_win_get_cursor(history.second_window)[1] == vim.api.nvim_buf_line_count(history.transcript),
    "live following omitted the sibling transcript window")
end

T["permission_popups_keep_the_follow_policy_of_the_originating_window"] = function()
  local history = running_tool()
  -- A permission review opened over the composer mid-stream takes focus; the tail must keep following.
  vim.api.nvim_win_set_cursor(history.window, { 12, 4 })
  vim.api.nvim_set_current_win(history.composer_window)
  local popup = vim.api.nvim_open_win(buffer.scratch(), true, { relative = "editor",
    row = 1, col = 1, width = 20, height = 2, style = "minimal" })
  history.blocks[3].text = { "Tool finished", "Permission requested", string.rep("detail ", 20) .. "end" }
  history.refresh()
  assert(vim.api.nvim_get_current_win() == popup, "live following stole focus from the permission popup")
  assert(vim.api.nvim_win_get_cursor(history.window)[1] == vim.api.nvim_buf_line_count(history.transcript),
    "a focused popup over the composer stopped live following")
  vim.api.nvim_win_close(popup, true)
  vim.api.nvim_set_current_win(history.window)
  vim.api.nvim_win_set_cursor(history.window, { 12, 4 })
  popup = vim.api.nvim_open_win(buffer.scratch(), true, { relative = "editor",
    row = 1, col = 1, width = 20, height = 2, style = "minimal" })
  history.blocks[3].text[2] = "Permission granted"
  history.refresh()
  history.expect_position(history.window, { 12, 4 }, "a popup opened from transcript history pulled the reader to the tail")
  vim.api.nvim_win_close(popup, true)
  vim.api.nvim_set_current_win(history.composer_window)
end

T["a_short_completion_reveals_the_answer_only_once"] = function()
  local history = live_transcript()
  history.begin_response("short", { "First response line", "Last response line" })
  history.expect_position(history.window, { 12, 4 }, "streaming response moved history")
  history.finish_response()
  history.expect_revealed("completion outside transcript did not reveal the response from history")
  vim.api.nvim_win_set_cursor(history.window, { 12, 4 })
  history.refresh()
  history.expect_position(history.window, { 12, 4 }, "repeated completion replayed reveal")
end

T["leaving_the_transcript_does_not_replay_a_reveal_skipped_for_selection"] = function()
  local history = live_transcript()
  history.begin_response("focused", { "Response while selecting" })
  local pending = history.take_refresh()
  vim.api.nvim_set_current_win(history.window)
  vim.cmd("normal! vll")
  local selected_cursor, selected_anchor = vim.api.nvim_win_get_cursor(history.window), vim.fn.getpos("v")
  local selected_view = vim.fn.winsaveview()
  history.blocks[2].metadata.node.lifecycle = "settled"
  history.publish(pending)
  history.expect_position(history.window, selected_cursor, "completion moved focused selection")
  assert(vim.fn.mode() == "v" and vim.deep_equal(vim.fn.getpos("v"), selected_anchor),
    "completion changed the selection anchor or mode")
  assert(vim.fn.winsaveview().topline == selected_view.topline, "completion moved focused viewport")
  vim.cmd("normal! \27")
  vim.api.nvim_set_current_win(history.composer_window)
  history.refresh()
  history.expect_position(history.window, selected_cursor, "leaving transcript retried a skipped reveal")
end

T["a_completion_reveals_after_focus_moves_to_the_composer"] = function()
  local history = live_transcript()
  history.begin_response("focus-left", { "Focus changed before publication" })
  vim.api.nvim_set_current_win(history.window)
  local pending = history.take_refresh()
  vim.api.nvim_set_current_win(history.composer_window)
  history.blocks[2].metadata.node.lifecycle = "settled"
  history.publish(pending)
  history.expect_revealed("completion used request-time focus instead of publication-time focus")
end

T["response_height_uses_each_window_height"] = function()
  local history = live_transcript()
  local height = vim.api.nvim_win_get_height(history.window) - 1
  local exact = {}
  for row = 1, height - 2 do exact[row] = "Response line " .. row end
  history.begin_response("exact-fit", exact)
  history.finish_response()
  history.expect_revealed("exact-height response did not fit")
  history.expect_prompt_at_top(history.second_window, "small sibling window did not reveal its prompt")

  exact[#exact + 1] = "One row beyond the available height"
  history.begin_response("one-row-over", exact)
  history.finish_response()
  history.expect_prompt_at_top(history.window, "exchange one row taller than the window hid its prompt")
end

T["long_completions_reveal_the_prompt_once_in_each_window"] = function()
  local history = live_transcript()
  local long_response = {}
  for row = 1, 100 do long_response[row] = "Response line " .. row end
  vim.wo[history.window].scrolloff = 3
  history.begin_response("long", long_response)
  history.finish_response()
  history.expect_prompt_at_top(history.window, "100-line response did not start at its prompt")
  history.expect_prompt_at_top(history.second_window, "100-line response did not respect sibling geometry")
  vim.api.nvim_win_set_cursor(history.window, { 12, 4 })
  history.refresh()
  history.expect_position(history.window, { 12, 4 }, "repeated long completion replayed reveal")
end

T["a_steered_completion_reveals_the_new_reply_instead_of_the_original_prompt"] = function()
  local history = live_transcript()
  local long_response = {}
  for row = 1, 100 do long_response[row] = "Response line " .. row end
  history.begin_response("steered", long_response)
  local steering_row = #history.lines + 1 + 1 + #long_response + 1
  table.insert(history.blocks, { id = "steered:steering", text = { "make it short" }, metadata = {
    target = {}, decoration = {}, editable_region = {},
    node = { id = "steered:steering", kind = "message", lifecycle = "settled", display = "full",
      default_display = "full", generation = 1, more = false, content_revision = 1,
      loaded_rows = 1, loaded_bytes = 13, order = 2 },
    layout = { indent = 2, marker = { text = "*", capture = "ForgeHarnessPrompt" } },
  } })
  table.insert(history.blocks, { id = "steered:reply", text = { "Short reply" }, metadata = {
    target = {}, decoration = {}, editable_region = {},
    node = { id = "steered:reply", kind = "message", lifecycle = "settled", display = "full",
      default_display = "full", generation = 1, more = false, content_revision = 1,
      loaded_rows = 1, loaded_bytes = 11, order = 3 },
    layout = { indent = 2, marker = { text = "*", capture = "ForgeHarnessResponse" } },
  } })
  history.finish_response()
  vim.cmd("redraw")
  vim.api.nvim_win_call(history.window, function()
    assert(vim.fn.line("w0") <= steering_row and vim.fn.line("w$") == vim.api.nvim_buf_line_count(history.transcript),
      "steered completion hid the reply to the steering: " .. vim.inspect(vim.fn.winsaveview()))
  end)
end

T["wrapped_responses_that_overflow_start_at_the_prompt"] = function()
  local history = live_transcript()
  local height = vim.api.nvim_win_get_height(history.window) - 1
  history.begin_response("too-tall", { string.rep("wrapped response ", vim.api.nvim_win_get_width(history.window) * height) })
  history.finish_response()
  history.expect_prompt_at_top(history.window, "oversized wrapped response did not start at its prompt")
end

T["folded_previews_do_not_trigger_a_completion_reveal"] = function()
  local history = live_transcript()
  history.begin_response("folded", { "Preview of a longer response" })
  history.blocks[3].metadata.node.display = "preview"
  history.blocks[3].metadata.node.more = true
  history.finish_response()
  history.expect_position(history.window, { 12, 4 }, "folded response was mistaken for a complete response")
end

T["metadata_only_completion_reveals_the_streamed_answer"] = function()
  local history = live_transcript()
  history.begin_response("metadata-only", { "Response was already streamed" })
  history.blocks[2].metadata.node.lifecycle = "settled"
  local pending = history.take_refresh()
  history.revision = history.revision + 1
  local count = vim.api.nvim_buf_line_count(history.transcript)
  pending.callback({ patch = { {
    document = history.owner.document, base = history.revision - 1, next = history.revision,
    base_rows = count, next_rows = count, base_blocks = #history.lines + 3, next_blocks = #history.lines + 3,
    block_edit = {}, removed_block = {}, text_edit = {},
    metadata_edit = { { block = history.blocks[2].id, row_count = 1, metadata = history.blocks[2].metadata } },
  } } })
  history.await_publication()
  history.expect_revealed("metadata-only completion did not reveal the streamed answer")
end

T["switching_timelines_cannot_replay_old_completions"] = function()
  local history = live_transcript()
  history.begin_response("switched", { "Historical response in another timeline" })
  history.owner.select_agent("child")
  wait_until(function()
    local request = history.request_list[#history.request_list]
    if request and request.params.operation == "select_agent" then return true end
    if request and request.params.operation == "sync" then
      table.remove(history.request_list).callback({ patch = {} })
    end
    return false
  end, "missing timeline selection")
  local selection_request = table.remove(history.request_list)
  eq(selection_request.params.operation, "select_agent")
  selection_request.callback({})
  history.finish_response()
  history.expect_position(history.window, { 12, 4 }, "switching timelines replayed historical completion")
  history.refresh()
  history.expect_position(history.window, { 12, 4 }, "switched history was not baselined")

  vim.api.nvim_win_close(history.second_window, true)
  assert(history.owner.close())
end

local function scheduled_transcript()
  local client = require("forge.client")
  local perf = require("forge.infra.perf")
  local fixture = {}
  perf.enabled = function(scope) return scope == "harness" end
  perf.event = function(_, event, fields)
    if event == "ui.buffer.patch" then fixture.measured_patch = perf.payload(fields) end
  end
  local requests, notices = {}, {}
  client.host_is_accepting = function() return true end
  client.request = function(request_specification, callback)
    local params = request_specification.params or {}

    callback = dofile("nvim/lua/forge/tests/support/presentation_status.lua")(params, callback)
    requests[#requests + 1] = { params = params, callback = callback }
  end
  local owner
  fixture.publications = 0
  local transcript, composer = buffer.scratch(), buffer.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, transcript)
  owner = require("forge.views.harness.presentation").open({ session_id = "scheduled",
    transcript_buffer = transcript, composer_buffer = composer, transcript_window = window,
    is_alive = function() return true end, notice = function(message) notices[#notices + 1] = message end,
    on_update = function() fixture.publications = fixture.publications + 1 end,
  }, function(value, failure) assert(value and not failure, failure) end)
  requests[#requests].callback({ transcript = { document = owner.document, revision = 0,
    block = { { id = "body", text = { "initial" },
      metadata = { target = {}, decoration = {}, editable_region = {} } } } } })
  local function refresh()
    local count = #requests
    owner.sync()
    wait_until(function()
      return #requests > count and requests[#requests].params.operation == "sync"
    end, "refresh did not dispatch after its publication interval")
    return requests[#requests]
  end
  local function snapshot(revision)
    local block = {}
    for index = 1, 2048 do
      block[index] = { id = "body:" .. index, text = { "prepared " .. index },
        metadata = { target = {}, decoration = {}, editable_region = {} } }
    end
    return { document = owner.document, revision = revision, block = block }
  end
  local function patch(base)
    return { document = owner.document, base = base, next = base + 1,
      base_rows = 1, next_rows = 1, base_blocks = 1, next_blocks = 1,
      text_edit = { { start_row = 0, removed_rows = 1, text = { "update " .. (base + 1) } } },
      block_edit = {}, removed_block = {}, metadata_edit = {} }
  end
  fixture.requests, fixture.notices, fixture.owner = requests, notices, owner
  fixture.refresh, fixture.snapshot, fixture.patch = refresh, snapshot, patch
  MiniTest.finally(function() if not owner.closed then pcall(owner.close) end end)
  return fixture
end

T["entering_a_hidden_transcript_cancels_its_delayed_sync"] = function()
  local fixture = scheduled_transcript()
  local owner, requests, refresh = fixture.owner, fixture.requests, fixture.refresh
  refresh().callback({ patch = {} })
  wait_until(function() return not owner.syncing end, "the settling refresh did not complete")
  local defer, delays, timers = vim.defer_fn, {}, {}
  vim.defer_fn = function(callback, delay)
    delays[#delays + 1] = delay
    local timer = { callback = callback }
    function timer.is_closing() return timer.closed == true end
    function timer.stop() timer.stopped = true end
    function timer.close() timer.closed = true end
    if delay == 1000 then timers[#timers + 1] = timer end
    return timer
  end
  local transcript_tabpage = vim.api.nvim_get_current_tabpage()
  vim.cmd.tabnew()
  local hidden_count = #requests
  owner.sync()
  assert(delays[#delays] == 1000 and #requests == hidden_count, "a hidden transcript kept the displayed pace")
  local entered_timer = timers[#timers]
  vim.api.nvim_set_current_tabpage(transcript_tabpage)
  wait_until(function() return #requests > hidden_count and requests[#requests].params.operation == "sync" end,
    "entering the transcript's tab page did not synchronize it")
  assert(entered_timer.stopped and entered_timer.closed, "entering the tab page left the hidden timer armed")
  requests[#requests].callback({ patch = {} })
  -- A wake that reaches a displayed transcript before the tab-entry callback runs synchronizes at
  -- once and retires the hidden timer itself.
  vim.cmd.tabnext()
  hidden_count = #requests
  owner.sync()
  assert(#requests == hidden_count, "a hidden transcript synchronized before its interval")
  local displayed_timer = timers[#timers]
  vim.api.nvim_set_current_tabpage(transcript_tabpage)
  owner.sync()
  assert(#requests == hidden_count + 1 and requests[#requests].params.operation == "sync",
    "a displayed transcript waited on the hidden interval")
  assert(displayed_timer.stopped and displayed_timer.closed, "a displayed refresh left the hidden timer armed")
  vim.defer_fn = defer
  requests[#requests].callback({ patch = {} })
  vim.cmd.tabonly()
  owner.close()
end

T["snapshot_preparation_yields_before_one_atomic_publication"] = function()
  local fixture = scheduled_transcript()
  local owner, requests, refresh, snapshot = fixture.owner, fixture.requests, fixture.refresh, fixture.snapshot
  local pending = refresh()
  local observed_revision
  vim.schedule(function()
    observed_revision = owner.transcript.revision
    assert(buffer.line(owner.transcript.buffer, 1) == "initial",
      "preparation exposed an unfinished publication")
  end)
  pending.callback({ snapshot = snapshot(50) })
  assert(owner.transcript.revision == 0 and owner.transcript.update_pending and owner.syncing,
    "large snapshot preparation did not yield before publication")
  local count = #requests
  local completed = {}
  for index = 1, 10 do
    owner.sync(function() completed[#completed + 1] = index end)
  end
  assert(#requests == count, "a second sync overtook pending buffer updates")
  wait_until(function() return owner.transcript.revision == 50 end, "snapshot preparation stalled", { timeout_ms = 3000 })
  assert(observed_revision == 0, "queued editor work waited for preparation to finish")
  assert(fixture.publications == 1, "preparation notified before its atomic publication")
  local timing = owner.transcript.update_timing
  assert(timing.slices > 1, "snapshot preparation used one unbounded callback")
  assert(timing.maximum_prepare_ms < 50, "snapshot preparation exceeded the per-slice budget")
  assert(timing.maximum_commit_ms < 250, "atomic snapshot publication exceeded the commit budget")
  wait_until(function() return requests[#requests].params.revision == 50 end, "trailing refresh did not dispatch")
  assert(requests[#requests].params.revision == 50, "follow-up sync used an intermediate revision")
  MiniTest.expect.equality(#requests, count + 1)
  MiniTest.expect.equality(completed, {})
  requests[#requests].callback({ patch = {} })
  MiniTest.expect.equality(completed, { 1, 2, 3, 4, 5, 6, 7, 8, 9, 10 })
  assert(not owner.syncing and not owner.applying)
  owner.close()
end

T["closing_a_view_cancels_pending_snapshot_preparation"] = function()
  local fixture = scheduled_transcript()
  local owner, requests, refresh, snapshot = fixture.owner, fixture.requests, fixture.refresh, fixture.snapshot
  refresh().callback({ snapshot = snapshot(50) })
  assert(owner.transcript.update_pending and owner.transcript.revision == 0)
  local closed = owner
  local closed_revision = owner.transcript.revision
  owner.close()
  wait_until(function() return not closed.transcript.update_pending end, "closed view retained an update job")
  assert(closed.transcript.revision == closed_revision, "preparation published after its view closed")
  assert(requests[#requests].params.operation == "close", "closing remained blocked behind buffer updates")
end

T["snapshot_preparation_cannot_publish_across_host_replacement"] = function()
  local client = require("forge.client")
  local fixture = scheduled_transcript()
  local owner, refresh, snapshot = fixture.owner, fixture.refresh, fixture.snapshot
  refresh().callback({ snapshot = snapshot(50) })
  assert(owner.transcript.update_pending and owner.transcript.revision == 0)
  local replaced_revision, previous_generation = owner.transcript.revision, client.host_get_generation
  local replaced_generation = client.host_get_generation() + 1
  client.host_get_generation = function() return replaced_generation end
  wait_until(function() return not owner.transcript.update_pending end, "replaced host retained an update job")
  assert(owner.transcript.revision == replaced_revision, "old host preparation reached the replacement view")
  assert(buffer.line(owner.transcript.buffer, 1) == "initial",
    "host replacement changed the last committed text")
  owner.close()
  client.host_get_generation = previous_generation
end

T["a_bad_patch_preserves_steering_state_until_snapshot_recovery"] = function()
  local fixture = scheduled_transcript()
  local owner, requests, notices = fixture.owner, fixture.requests, fixture.notices
  local refresh, patch = fixture.refresh, fixture.patch
  refresh().callback({ patch = { patch(0) } })
  for _, name in ipairs({ "preflight_ms", "text_ms", "metadata_ms", "view_capture_ms", "view_restore_ms" }) do
    assert(type(fixture.measured_patch[name]) == "number", "patch diagnostics omitted " .. name)
  end
  local status_id = owner.document .. ":status"
  refresh().callback({ patch = {}, can_interrupt_steering = true,
    status = { document = status_id, revision = 1, block = {
      { id = "harness:staging", text = { "Steering active turn", "• recovered" },
        metadata = { target = {}, decoration = {}, editable_region = {} } },
    } } })
  local failed_request, previous_notices = refresh(), #notices
  local invalid = patch(1)
  invalid.base = 99
  local consumed = { document = status_id, revision = 2, block = {} }
  failed_request.callback({ patch = { invalid, patch(2) }, status = consumed })
  wait_until(function() return not owner.applying end, "failed patch retained an update job")
  assert(owner.transcript.status == "Desynchronized" and #notices == previous_notices + 1, "failed patch was not surfaced")
  eq(requests[#requests].params.operation, "open")
  eq(requests[#requests].params.view, owner.view.id)
  eq(owner.status_view.snapshot.revision, 1)
  eq(owner.can_interrupt_steering, true)
  requests[#requests].callback({ transcript = { document = owner.document, revision = 3,
    block = { { id = "body", text = { "recovered" },
      metadata = { target = {}, decoration = {}, editable_region = {} } } } },
    status = consumed })
  eq(owner.status_view.snapshot.revision, 2)
  eq(owner.can_interrupt_steering, false)
  assert(owner.transcript.status == "Applied" and owner.transcript.revision == 3,
    "snapshot recovery did not restore the committed document")
  owner.close()
end

-- The elapsed label follows the clock, not the transcript: a synchronization arms the next
-- label refresh when its result arrives and shows its status while a large transcript update,
-- such as the reflow every resize causes, is still being applied.
T["status_label_does_not_wait_for_the_transcript_update"] = function()
  local client = require("forge.client")
  local requests = {}
  client.host_is_accepting = function() return true end
  client.request = function(request_specification, callback)
    local params = request_specification.params or {}
    callback = dofile("nvim/lua/forge/tests/support/presentation_status.lua")(params, callback)
    requests[#requests + 1] = { params = params, callback = callback }
  end
  local transcript, composer = buffer.scratch(), buffer.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, transcript)
  local owner = require("forge.views.harness.presentation").open({ session_id = "label-clock",
    transcript_buffer = transcript, composer_buffer = composer, transcript_window = window,
    is_alive = function() return true end, notice = function() end, refresh = function() end,
  }, function(value, failure) assert(value and not failure, failure) end)
  MiniTest.finally(function() pcall(owner.close) end)
  requests[#requests].callback({ transcript = { document = owner.document, revision = 0,
    block = { { id = "body", text = { "initial" },
      metadata = { target = {}, decoration = {}, editable_region = {} } } } } })
  wait_until(function() return owner.ready end, "the presentation did not open")
  local count = #requests
  owner.sync()
  wait_until(function() return #requests > count and requests[#requests].params.operation == "sync" end,
    "the refresh did not dispatch")
  local block = {}
  for index = 1, 2048 do
    block[index] = { id = "body:" .. index, text = { "reflowed " .. index },
      metadata = { target = {}, decoration = {}, editable_region = {} } }
  end
  local transcript_revision_at_label
  local render = owner.status_view.render
  owner.status_view.render = function(view, ...)
    if view.snapshot and view.snapshot.revision == 1 and not transcript_revision_at_label then
      transcript_revision_at_label = owner.transcript.revision
    end
    return render(view, ...)
  end
  requests[#requests].callback({
    snapshot = { document = owner.document, revision = 50, block = block },
    status = { document = owner.document .. ":status", revision = 1, block = { { id = "status",
      text = { "Working · 3s" }, metadata = { target = {}, decoration = {}, editable_region = {} } } } },
    activity_due_in_ms = 1000,
  })
  assert(owner.transcript.update_pending, "the transcript update did not yield")
  assert(owner.status_view.label_timer ~= nil, "the label refresh waited for the transcript update")
  wait_until(function() return owner.transcript.revision == 50 end, "the transcript update stalled", { timeout_ms = 3000 })
  eq(transcript_revision_at_label, 0)
end

-- A presentation's documents live in the host session owner that opened them. Reopening a session
-- whose owner failed replaces that owner inside the same host, which the view learns from the
-- session's new runtime epoch. A presentation opened under the failed owner stayed ready then, so
-- the composer accepted prompts for a transcript that could no longer be read, and every read was
-- retried against the replacement owner, which never held the document.
T["presentation_ends_with_the_host_owner_that_opened_it"] = function()
  local client = require("forge.client")
  local requests, notices = {}, {}
  local transcript, composer = buffer.scratch(), buffer.scratch()
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, transcript)
  client.host_is_accepting = function() return true end
  client.request = function(request_specification, callback)
    local params = request_specification.params or {}
    callback = dofile("nvim/lua/forge/tests/support/presentation_status.lua")(params, callback)
    requests[#requests + 1] = params
    if params.operation == "background_terminals" then callback({ supported = false })
    elseif params.operation == "open" then
      vim.schedule(function()
        callback({ transcript = { document = params.document, revision = 0, block = { { id = "body",
          text = { "transcript" }, metadata = { target = {}, decoration = {}, editable_region = {} } } } } })
      end)
    elseif params.operation == "sync" then callback({ patch = {} })
    else callback({}) end
  end
  local runtime_epoch = "failed-owner"
  local owner = require("forge.views.harness.presentation").open({
    session_id = "reopened", transcript_buffer = transcript, composer_buffer = composer,
    transcript_window = window, is_alive = function() return true end,
    runtime_epoch = function() return runtime_epoch end,
    notice = function(message) notices[#notices + 1] = message end,
  }, function() end)
  MiniTest.finally(function() pcall(owner.close, { preserve_buffer = true }) end)
  wait_until(function() return owner.ready end, "the presentation did not become ready",
    { context = function() return table.concat(notices, "\n") end })
  eq(owner.runtime_epoch, "failed-owner")
  assert(owner.capture_prompt(), "a ready presentation refused the composer's prompt")

  runtime_epoch = "replacement-owner"
  local context, failure = owner.capture_prompt()
  eq(context, nil)
  eq(failure, "Harness documents are not ready")
  -- Neither a read nor the close reaches the replacement owner, which would refuse both.
  local sent = #requests
  owner.sync()
  assert(owner.close({ preserve_buffer = true }))
  eq(#requests, sent)
  eq(notices, {})
  assert(vim.api.nvim_buf_is_valid(transcript) and vim.api.nvim_buf_is_valid(composer),
    "closing a presentation whose owner was replaced deleted the view's buffers")
end

return T
