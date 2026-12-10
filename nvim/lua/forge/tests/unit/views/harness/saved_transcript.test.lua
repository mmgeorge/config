local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function block(id, text, metadata)
  return { id = id, text = { text }, metadata = vim.tbl_extend("force", {
    decoration = {}, target = {}, editable_region = {},
  }, metadata or {}) }
end

local function saved(blocks, target)
  return {
    session = { id = "saved", name = "Saved", provider = "codex", workspace = vim.fn.getcwd() },
    block = blocks,
    target = target or {},
    show_transcript_guides = true,
  }
end

local function show(snapshot)
  local module = require("forge.views.harness.saved_transcript")
  local view
  require("forge.session").activate_session("live", "fixture")
  module.prepare(snapshot, function() return true end, function(prepared) view = prepared end)
  wait_until(function() return view end, "saved transcript did not render")
  MiniTest.finally(function() pcall(module.release, view) end)
  require("forge.views.harness.saved_navigation").attach(view, vim.api.nvim_get_current_win())
  return view
end

T["retry_of_a_lease_conflict_refreshes_the_same_buffer_and_cursor_block"] = function()
  local requests = mock_client.record()
  local view = show(saved({ block("first", "first"), block("anchor", "anchor") }))
  local destination = view.destination
  vim.api.nvim_win_set_cursor(destination.window, { 2, 1 })
  require("forge.views.harness.saved_navigation").retry(view)
  eq(requests[1].spec, { method = "session.resume", session_id = "saved", params = { session_id = "saved" } })
  requests[1].callback(nil, "lease conflict", { code = "session_lease_conflict", data = { session_id = "saved" } })
  eq(requests[2].spec.session_id, "saved")
  eq(requests[2].spec.method, "session.transcript.get")
  local before = vim.api.nvim_get_current_win()
  vim.cmd("tabnew")
  local other_window = vim.api.nvim_get_current_win()
  requests[2].callback(saved({ block("new", "added"), block("first", "first"), block("anchor", "anchor") }))
  wait_until(function() return view.transcript.sequence:count() == 3 end, "retry did not refresh saved rows")
  eq(vim.api.nvim_get_current_win(), other_window)
  eq(vim.api.nvim_win_get_buf(before), destination.buffer)
  eq(vim.api.nvim_win_get_cursor(before), { 3, 1 })
  eq(require("forge.session").active_session_id(), "live")
  eq(#vim.api.nvim_tabpage_list_wins(destination.tab), 1)
  eq(#requests, 2)
end

T["discussion navigation retries a lease conflict and reuses the saved timeline"] = function()
  local requests = mock_client.record()
  local client = require("forge.client")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local generation = 0
  stub(client, "host_is_accepting", function() return generation > 0 end)
  stub(client, "host_get_generation", function() return generation end)
  local source = vim.api.nvim_get_current_win()
  local session = require("forge.session")
  session.activate_session("origin", "fixture")
  local navigation = require("forge.views.harness.saved_navigation")
  local source_buffer = vim.api.nvim_get_current_buf()
  vim.api.nvim_buf_set_lines(source_buffer, 0, -1, false, { "Discussion", "Answer in Status" })
  vim.api.nvim_win_set_cursor(source, { 2, 4 })
  local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
  local function conflict(request_index, exchange_id, stream_id)
    navigation.open_message({ session_id = "saved", exchange_id = exchange_id, stream_id = stream_id }, source)
    eq(requests[request_index].spec, { method = "session.resume", session_id = "saved", params = { session_id = "saved" } })
    generation = 1
    requests[request_index].callback(nil, "lease conflict", { code = "session_lease_conflict", data = { session_id = "saved" } })
    local read = requests[request_index + 1]
    eq(read.spec.method, "session.transcript.get")
    eq(read.spec.session_id, "saved")
    eq(read.spec.params.focus, { exchange_id = exchange_id, stream_id = stream_id })
    return read.callback
  end
  local snapshot = saved({ block("prompt", "Prompt"), block("response", "Answer"), block("later", "Later") })
  snapshot.focus_block = "response"
  conflict(1, "42", "response")(snapshot)
  wait_until(function() return vim.api.nvim_get_current_win() ~= source end, "addressed timeline did not open")
  eq(vim.api.nvim_win_get_cursor(0), { 2, 0 })
  eq(vim.api.nvim_get_current_line(), "Answer")
  local timeline_window = vim.api.nvim_get_current_win()
  local timeline_buffer = vim.api.nvim_get_current_buf()
  keymap.invoke(",", { buffer = timeline_buffer })
  eq(vim.api.nvim_get_current_win(), source)
  eq(vim.api.nvim_win_get_cursor(source), { 2, 4 })

  local refreshed = saved({ block("prompt", "Prompt"), block("response", "Answer"), block("newest", "New answer") })
  refreshed.focus_block = "newest"
  conflict(3, "43", "newest")(refreshed)
  wait_until(function() return vim.api.nvim_get_current_line() == "New answer" end, "saved timeline did not refresh")
  eq(vim.api.nvim_get_current_win(), timeline_window)
  eq(vim.api.nvim_get_current_buf(), timeline_buffer)
  eq(session.active_session_id(), "origin")
  eq(#requests, 4)
  vim.api.nvim_buf_set_lines(source_buffer, 0, 0, false, { "New row above the discussion" })
  vim.api.nvim_win_set_cursor(source, { 3, 4 })
  keymap.invoke(",", { buffer = timeline_buffer })
  eq(vim.api.nvim_get_current_win(), source)
  eq(vim.api.nvim_win_get_cursor(source), { 3, 4 })
end

T["collapsed_section_and_its_reopened_request_ignore_the_old_reply"] = function()
  local requests = mock_client.record()
  local target = { block_id = "heading", version = "version", kind = "section", fold_id = "section",
    owner = { kind = "exchange", id = "10" }, thought_child = false }
  local view = show(saved({ block("heading", "heading"), block("other", "other") }, { target }))
  local function detail(text)
    return { status = "ok", block_id = "heading", target = {},
      block = { block("heading", "heading", { fold = { {
        id = "section", closed = false, start = { row = 0, column = 0 },
        ["end"] = { block = "body", position = { row = 1, column = 0 } },
      } } }), block("body", text) } }
  end
  view.details.activate()
  view.details.activate()
  view.details.activate()
  eq(#requests, 2)
  eq(requests[2].spec.params.target, target)
  requests[1].callback(detail("stale"))
  requests[2].callback(detail("current"))
  local function rows() return vim.api.nvim_buf_get_lines(view.destination.buffer, 0, -1, false) end
  wait_until(function() return rows()[2] == "current" end, "detail did not replace the heading scope")
  view.details.collapse()
  wait_until(function() return rows()[2] == "other" end, "collapse did not restore saved heading")
  eq(rows(), { "heading", "other" })
end

T["failed_retry_keeps_saved_rows_and_wrong_id_conflicts_do_not_read"] = function()
  local requests = mock_client.record()
  local notices = dofile("nvim/lua/forge/tests/support/notify.lua").capture({ notifications = true })
  local view = show(saved({ block("first", "readable") }))
  local navigation = require("forge.views.harness.saved_navigation")
  navigation.retry(view)
  requests[1].callback(nil, "unrelated lease", { code = "session_lease_conflict", data = { session_id = "other" } })
  eq(#requests, 1)
  eq(vim.tbl_contains(notices:messages(), "unrelated lease"), true)
  navigation.retry(view)
  requests[2].callback(nil, "lease conflict", { code = "session_lease_conflict", data = { session_id = "saved" } })
  requests[3].callback(nil, "history read failed")
  eq(vim.tbl_contains(notices:messages(), "history read failed"), true)
  eq(vim.api.nvim_buf_get_lines(view.destination.buffer, 0, -1, false), { "readable" })
end

T["successful_retry_after_repurposing_the_window_does_not_activate_or_stop"] = function()
  local requests = mock_client.record()
  local view = show(saved({ block("first", "readable") }))
  local navigation = require("forge.views.harness.saved_navigation")
  navigation.retry(view)
  local replacement = vim.api.nvim_create_buf(false, true)
  vim.api.nvim_win_set_buf(view.destination.window, replacement)
  requests[1].callback({ session = { id = "saved" } })
  eq(vim.api.nvim_win_get_buf(view.destination.window), replacement)
  eq(#requests, 1)
end

return T
