local MiniTest = require("mini.test")
local T = MiniTest.new_set()
local eq = MiniTest.expect.equality

T["explicit issue types override conflicting labels even when unsupported"] = function()
  local resolve = require("github.issue_filters").resolve_type
  eq(resolve("Feature", "bug"), "feat")
  eq(resolve("Bug", "feature"), "bug")
  eq(resolve("Task", "bug"), "")
  eq(resolve("", "BUG-report, new-Feature"), "feat")
  eq(resolve("", "UI-Bug"), "bug")
  eq(resolve("", "enhancement"), "")
end

T["filters match any line and preserve quoted milestone punctuation"] = function()
  local filters = require("github.issue_filters")
  local rules = assert(filters.parse({
    "project:orchard/7", "assignee:robin", 'milestone:"Harvest (fall)"', "type:bug",
  }))
  local fields = { milestone = "", assignees = {}, projects = {}, issue_type = "" }
  eq(filters.matches(rules, fields, "feat"), false)
  eq(filters.matches(rules, fields, "bug"), true)
  fields.projects = { "Orchard/7" }
  eq(filters.matches(rules, fields, ""), true)
  fields.projects, fields.assignees = {}, { "jay", "Robin" }
  eq(filters.matches(rules, fields, ""), true)
  fields.assignees, fields.milestone = {}, "Harvest (fall)"
  eq(filters.matches(rules, fields, ""), true)
  eq(filters.parse({ "type:task" }), nil)
end

return T
