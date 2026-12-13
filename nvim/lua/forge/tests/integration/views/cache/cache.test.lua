local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["cache_refresh_ignores_replies_after_refresh_or_close"] = function()
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
  local notices = notify.capture()
  local id = require("forge.views.cache").open()
  local path = "nvim/lua/forge/tests/fixtures/protocol/cache-usage.json"
  keymap.invoke("r", { buffer = id })
  requests[2].callback(vim.json.decode(table.concat(vim.fn.readfile(path), "\n")))
  requests[1].callback(nil, "obsolete")
  MiniTest.expect.equality(buffer.find_row(id, "Root trees") ~= nil, true)
  keymap.invoke("r", { buffer = id })
  keymap.invoke("q", { buffer = id })
  requests[3].callback(nil, "closed")
  MiniTest.expect.equality(vim.api.nvim_buf_is_valid(id), false)
  notices:assert_none()
end

T["refresh restores the cache view after a host disconnect"] = function()
  local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
  local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  local notices = notify.capture()
  host:defer(rpc.cache_usage)
  local id = require("forge.views.cache").open()
  host:disconnect("Connection lost")
  MiniTest.expect.equality(notices:messages(), { "Connection lost" })
  MiniTest.expect.equality(buffer.line(id, 1), "Cache request failed. Press r to retry.")

  host:reconnect()
  host:respond(rpc.cache_usage, mock_client.recording("cache-usage.json"))
  keymap.invoke("r", { buffer = id })
  MiniTest.expect.equality(buffer.find_row(id, "Root trees") ~= nil, true)
  MiniTest.expect.equality(vim.bo[id].readonly, true)
end

return T
