local MiniTest = require("mini.test")
local eq = MiniTest.expect.equality
local deferred = dofile("nvim/plugins/forge/tests/support/deferred.lua")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["completed restore refreshes the session even after a failed state read"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  local timers = deferred.install({ 1000 })
  local state = require("forge.session").harness
  state.session = { id = "orchard" }
  state.restore_recovery = { pending = true, applying = false, applied = 1, files = 2 }
  host:handle(rpc.active.exchange_recovery, function(request)
    if request.spec.params.action == "continue" then request:reply({ restored = true })
    else request:reply(state.restore_recovery) end
  end)
  host:defer(rpc.active.state_get)
  stub(require("forge.views.harness.picker_host"), "choose", function(_, _, _, _, choose)
    choose("continue")
  end)

  require("forge.views.harness.rollback").open_undo_picker()
  host:take(rpc.active.state_get):fail("Session state temporarily unavailable")
  eq(timers.fire(1000), 1)
  host:take(rpc.active.state_get):reply({ session = state.session, status = { kind = "idle" } })
  eq(state.restore_recovery, nil)
end

return T
