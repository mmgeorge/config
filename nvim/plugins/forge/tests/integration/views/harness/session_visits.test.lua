local MiniTest = require("mini.test")
local eq = MiniTest.expect.equality
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["startup on the same session retains the previous distinct visit per workspace"] = function()
  local visits = require("forge.views.harness.session_visits")
  local first = { workspace = "project", id = "first" }
  local foo = { workspace = "project", id = "foo" }
  local other = { workspace = "other", id = "other" }
  visits.record(first)
  visits.record(foo)
  visits.record(other)
  package.loaded["forge.views.harness.session_visits"] = nil
  visits = require("forge.views.harness.session_visits")
  visits.record(foo)
  eq(visits.previous(foo), "first")
  eq(visits.previous(other), nil)
  visits.forget("first")
  eq(visits.previous(foo), nil)
  visits.forget(foo.id)
  package.loaded["forge.views.harness.session_visits"] = nil
  eq(require("forge.views.harness.session_visits").previous(first), nil)
end

return T
