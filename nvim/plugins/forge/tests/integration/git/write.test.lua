local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })
local eq = MiniTest.expect.equality
local method = "repository.write"

local function chunk(sequence, text)
  return { operation_id = 7, stream = "stdout", sequence = sequence, bytes = vim.base64.encode(text) }
end

T["a progress display failure cancels the running write once and reports the failure"] = function()
  local host = mock_client.new()
  host:defer(method)
  local result
  require("forge.git.write").execute("D:/orchard", { kind = "pull" }, function(value) result = value end,
    function() error("console closed") end)
  local run = host:take(method)
  eq(run.spec.params, { operation = "run", workspace = "D:/orchard", action = { kind = "pull" } })

  run:progress(chunk(0, "first\n"))
  run:progress(chunk(1, "second\n"))
  local cancel = host:take(method)
  eq(cancel.spec.params, { operation = "cancel", operation_id = 7 })
  cancel:reply({ cancellation_requested = true })
  eq(#host.requests, 2)
  eq(result, nil)

  run:reply({ operation_id = 7, success = true, target = { { completion = "completed" } } })
  eq({ result.ok, result.code, result.operation_id }, { false, 1, 7 })
  eq(result.output:find("console closed", 1, true) ~= nil, true)
end

return T
