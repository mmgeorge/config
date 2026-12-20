local MiniTest = require("mini.test")
local eq = MiniTest.expect.equality
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local notify = dofile("nvim/plugins/forge/tests/support/notify.lua")
local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function inbox()
  stub(require("github.repo_cache"), "hostname", function() return "github.com" end)
  vim.o.columns, vim.o.lines = 150, 46
  local directory = temp.directory("notification-picker")
  local original = vim.fn.stdpath
  stub(vim.fn, "stdpath", function(kind)
    if kind == "state" or kind == "data" then return directory end
    return original(kind)
  end)
  stub(require("github.repo_cache"), "completion_repo", function() return "owner/repo" end)
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close, false) end)
  local host, github = mock_client.new(), require("forge.rpc").github
  local page = mock_client.recording("notification.json")
  local writes, opened = {}, {}
  host:defer(github.notification_list)
  host:defer(github.issue_document)
  host:defer(github.review_document_open)
  host:defer(require("forge.rpc").markdown_preview)
  host:handle(github.notification_action, function(request)
    if request.spec.params.action == "count" then request:reply({ comments = 17 }) return end
    writes[#writes + 1] = request.spec.params
  end)
  stub(require("github.subject"), "open", function(item, _, background)
    opened[#opened + 1] = { item.kind, item.number, background, picker.is_open() }
  end)
  require("github.notifications").open()
  local list = vim.api.nvim_get_current_buf()
  local initial = host:take(github.notification_list)
  eq(initial.spec.params.request, { repository = page.record[1].repository, archived = false })
  return { picker = picker, host = host, github = github, initial = initial, page = page,
    list = list, writes = writes, opened = opened }
end

local function show(state)
  state.initial:reply(state.page)
  wait_until(function() return buffer.text(state.list):match("Mentioned%s+17") end, "comment count missing")
end

T["notification rows and tabs use the shared picker highlights"] = function()
  local state = inbox()
  show(state)
  local namespace = assert(vim.api.nvim_get_namespaces().ForgePicker)
  local window = vim.api.nvim_get_current_win()
  local function check_style(title, active, inactive)
    local tabs = {}
    for _, chunk in ipairs(vim.api.nvim_win_get_config(window).title) do
      tabs[chunk[1]] = chunk[2]
    end
    eq(tabs[active], "ForgePickerSelected")
    eq(tabs[inactive], "ForgePickerHint")
    local row = assert(buffer.find_row(state.list, title)) - 1
    local groups = {}
    for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(state.list, namespace, { row, 0 }, { row, -1 }, { details = true })) do
      local style = mark[4]
      eq(style.line_hl_group, nil)
      if style.hl_group then groups[style.hl_group] = true end
    end
    eq(groups, { ForgePickerSelected = true, ForgeStatusDate = true })
  end
  check_style("Fix cursor position", "Issues", "Pull Requests")
  keymap.invoke("<Tab>")
  check_style("Review this change", "Pull Requests", "Issues")
  keymap.invoke("<S-Tab>")
  check_style("Fix cursor position", "Issues", "Pull Requests")
  keymap.invoke("/")
  keymap.invoke("<S-Tab>", { mode = "i" })
  check_style("Review this change", "Pull Requests", "Issues")
  keymap.invoke("<Tab>", { mode = "i" })
  check_style("Fix cursor position", "Issues", "Pull Requests")
end

T["notification tabs preview the subject without reading and route both open commands"] = function()
  local state = inbox()
  show(state)
  local snapshot = mock_client.recording("issue-preview.json")
  local preview = state.host:take(state.github.issue_document)
  eq(preview.spec.params.operation, "preview")
  snapshot.document = preview.spec.params.document
  preview:reply(snapshot)
  eq(state.host:take(require("forge.rpc").markdown_preview).spec.params.source, "exact\r\nbody\n")
  for _, call in ipairs(state.host.requests) do
    assert(call.spec.params.operation ~= "projects", "issue preview fetched project fields")
  end
  eq(buffer.text(state.list):match("●.-#7%s+Fix cursor position%s+Mentioned%s+17") ~= nil, true)
  eq(buffer.find_row(state.list, "Review this change"), nil)
  keymap.invoke("<S-CR>")
  keymap.invoke("]")
  eq(buffer.text(state.list):match("○.-#9%s+Review this change%s+Review requested") ~= nil, true)
  keymap.invoke("<CR>")
  eq(state.opened, { { "issue", 7, true, true }, { "pr", 9, false, false } })
  eq(state.writes, {})
end

T["Space waits for GitHub read confirmation and restores a local unread override"] = function()
  local state = inbox()
  show(state)
  keymap.invoke("<Space>")
  local read = state.host:take(state.github.notification_action)
  eq(read.spec.params.action, "read")
  eq(read.spec.params.id, "9007199254740993")
  eq(buffer.find_row(state.list, "●") ~= nil, true)
  read:reply({})
  wait_until(function() return buffer.find_row(state.list, "○") end, "read state missing")
  keymap.invoke("<Space>")
  eq(buffer.find_row(state.list, "●") ~= nil, true)
  state.page.record[1].unread = false
  keymap.invoke("R")
  state.host:take(state.github.notification_list):reply(state.page)
  local sync = false
  vim.schedule(function() sync = true end)
  wait_until(function() return sync end, "refresh did not finish")
  eq(buffer.find_row(state.list, "●") ~= nil, true)
  keymap.invoke("<Space>")
  eq(buffer.find_row(state.list, "○") ~= nil, true)
  eq(#state.writes, 1)
end

T["pin follows thread identity through ordering and reopening without a remote write"] = function()
  local state = inbox()
  local second = vim.tbl_extend("force", state.page.record[1], {
    id = "30", number = 15, title = "Older thread", updated_at = "2025-01-01T00:00:00Z",
  })
  table.insert(state.page.record, second)
  show(state)
  keymap.invoke("<Down>")
  keymap.invoke("p")
  eq(buffer.find_row(state.list, "Older thread") < buffer.find_row(state.list, "Fix cursor"), true)
  keymap.invoke("q")
  require("github.notifications").open()
  state.list, state.initial = vim.api.nvim_get_current_buf(), state.host:take(state.github.notification_list)
  show(state)
  eq(buffer.find_row(state.list, "Older thread") < buffer.find_row(state.list, "Fix cursor"), true)
  keymap.invoke("p")
  eq(buffer.find_row(state.list, "Older thread") > buffer.find_row(state.list, "Fix cursor"), true)
  eq(state.writes, {})
end

T["unsubscribe leaves the row in place and archive moves it into GitHub Done"] = function()
  local state = inbox()
  show(state)
  keymap.invoke("U")
  local unsubscribe = state.host:take(state.github.notification_action)
  eq(unsubscribe.spec.params.action, "unsubscribe")
  unsubscribe:reply({})
  wait_until(function() return buffer.find_row(state.list, "Unsubscribed") end, "subscription not updated")
  keymap.invoke("a")
  local archive = state.host:take(state.github.notification_action)
  eq(archive.spec.params.action, "done")
  eq(buffer.find_row(state.list, "Fix cursor") ~= nil, true)
  archive:reply({})
  wait_until(function() return not buffer.find_row(state.list, "Fix cursor") end, "Done row still visible")
  keymap.invoke("A")
  local archived = state.host:take(state.github.notification_list)
  eq(archived.spec.params.request.archived, true)
  archived:reply(state.page)
  wait_until(function() return buffer.find_row(state.list, "Fix cursor") end, "archive not visible")
  keymap.invoke("A")
  eq(state.host:take(state.github.notification_list).spec.params.request.archived, false)
end

T["an unconfirmed action keeps the notification and its read marker"] = function()
  local state = inbox()
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  show(state)
  keymap.invoke("a")
  keymap.invoke("a")
  state.host:take(state.github.notification_action):fail("unknown notification response")
  wait_until(function() return #errors > 0 end, "missing action error")
  eq(errors:messages(), { "unknown notification response" })
  eq(#state.writes, 1)
  eq(buffer.text(state.list):match("●.-#7%s+Fix cursor position") ~= nil, true)
end

T["a late inbox page cannot replace the archive or reopen a dismissed picker"] = function()
  local state = inbox()
  state.initial:reply({ record = {}, complete = false, next_cursor = 2 })
  local next_page = state.host:take(state.github.notification_list)
  eq(next_page.spec.params.request.cursor, 2)
  keymap.invoke("A")
  local archived = state.host:take(state.github.notification_list)
  next_page:reply(state.page)
  archived:reply({ record = {}, complete = true })
  wait_until(function() return buffer.find_row(state.list, "No matching notifications") end, "archive did not settle")
  eq(buffer.find_row(state.list, "Fix cursor"), nil)
  keymap.invoke("R")
  local refresh = state.host:take(state.github.notification_list)
  keymap.invoke("q")
  refresh:reply(state.page)
  local settled = false
  vim.schedule(function() settled = true end)
  wait_until(function() return settled end, "late reply did not settle")
  eq(state.picker.is_open(), false)
end

return T
