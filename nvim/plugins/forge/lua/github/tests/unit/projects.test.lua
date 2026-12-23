local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local eq = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function project_picker()
  local projects = require("github.projects")
  local editor = require("github.field_editor")
  local operation = require("forge.rpc").github.issue_document
  local host = mock_client.new()
  host:defer(operation)
  local notices = {}
  local document = {
    active = true, number = 7, repository = { hostname = "github.com", owner = "sample", name = "repo" },
    replica = { editable = { native = {}, region = {} } },
    notice = function(message) notices[#notices + 1] = message end,
  }
  local function request() return host:take(operation) end
  projects.load(document, function() end)
  request():reply({ content_id = "subject", projects = {
    { id = "team", title = "Team", item_id = "item", fields = {
      { id = "note", name = "Note", kind = "text" },
      { id = "date", name = "Date", kind = "date" },
    } },
    { id = "plan", title = "Plan", fields = {} },
    { id = "board", title = "Board", fields = {} },
  } })
  local apply
  stub(require("forge.shared.input_picker"), "open", function(options) apply = options.apply end)
  local function choose(id, values)
    apply = nil
    document.project_rows = { [vim.fn.line(".") - 1] = { id = id, column = 0 } }
    editor.pick(document)
    if apply then apply(values) end
  end
  return document, choose, request, notices, host
end

T["accepting a project field skips rejected edits until explicit sync"] = function()
  local document, choose, request, notices, host = project_picker()
  choose("project:team:note", { "Keep for retry" })
  request():fail("Note rejected", { code = "project_change_not_started" })
  eq(notices[1], "Note rejected")
  choose("project:team:date", { "2026-12-15" })
  local date = request()
  eq(date.spec.params.change.field_id, "date")
  choose("project:team:note", { "Overlapping edit" })
  eq(#host.requests, 3)
  date:reply({ item_id = "item" })
  eq(#host.requests, 3)
  require("github.field_editor").save_projects(document, function() end)
  local retry = request()
  eq(retry.spec.params.change.value, "Keep for retry")
  retry:reply({ item_id = "item" })
  eq(require("github.projects").dirty(document), false)
end

T["applying membership saves only the projects toggled in that picker"] = function()
  local document, choose, request, _, host = project_picker()
  choose("projects", { "team", "plan" })
  request():fail("Plan rejected", { code = "project_change_not_started" })
  choose("projects", { "team", "plan", "board" })
  local board = request()
  eq(board.spec.params.change.project_id, "board")
  board:reply({ item_id = "board-item" })
  choose("projects", { "board", "team", "plan" })
  eq(#host.requests, 3)
  require("github.field_editor").save_projects(document, function() end)
  local retry = request()
  eq(retry.spec.params.change.project_id, "plan")
  retry:reply({ item_id = "plan-item" })
  eq(require("github.projects").dirty(document), false)
end

return T
