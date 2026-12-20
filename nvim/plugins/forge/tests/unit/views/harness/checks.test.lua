local MiniTest = require("mini.test")
local support = "nvim/plugins/forge/tests/support/"
local T = MiniTest.new_set({ hooks = dofile(support .. "isolation.lua").hooks() })

T["configured checks show their builtin or command category"] = function()
  local host = dofile(support .. "mock_client.lua").new()
  local rpc = require("forge.rpc")
  host:respond(rpc.active.check_list, {
    configured = true,
    definitions = {
      { name = "compile", builtin = "rust-build" },
      { name = "types", builtin = "rust-check" },
      { name = "clippy", builtin = "rust-clippy" },
      { name = "unit", builtin = "rust-nextest" },
      { name = "web", builtin = "vitest" },
      { name = "style", command = { type = "format" } },
    },
    history = {},
  })
  local stub = dofile(support .. "stub.lua")
  local picker = require("forge.views.picker")
  local categories = {}
  stub(picker, "is_open", function() return false end)
  stub(picker, "open", function(spec)
    for _, row in ipairs(spec.page_list[1].option_list) do
      categories[row.id] = row.columns[2]
    end
  end)
  require("forge.views.harness.checks").open({ session = { id = "session" } })
  MiniTest.expect.equality(categories, {
    compile = "build", types = "typecheck", clippy = "lint",
    unit = "test", web = "test", style = "format",
  })
end

return T
