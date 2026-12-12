local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local host = dofile("nvim/lua/forge/tests/support/host.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })

-- requires-forge-host
T["cache counts are available before opening a session"] = function()
  host.start({ config = true })
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  local id = require("forge.views.cache").open()
  wait_until(function()
    return buffer.text(id):find("Root trees", 1, true) ~= nil
  end, "missing host cache counts", { errors = errors })
  MiniTest.expect.equality(buffer.text(id):match("Presentations%s+(%d+)"), "0")
  MiniTest.expect.equality(buffer.text(id):match("Repositories%s+(%d+)"), "0")
end

return T
