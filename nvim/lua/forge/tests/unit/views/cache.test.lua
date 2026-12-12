local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local eq = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["ForgeCache shows every category and ignores stale and closed requests"] = function()
  package.loaded["forge"] = { setup = function() end }
  package.loaded["forge.revisions"] = { setup = function() end, values = function() return {} end }
  local pending = mock_client.record()
  local notices = notify.capture()
  local specification = dofile("nvim/lua/plugins/forge.lua")[1]
  eq(vim.tbl_contains(specification.cmd, "ForgeCache"), true)
  specification.config(nil, {})
  vim.cmd("ForgeCache")
  local id = vim.api.nvim_get_current_buf()
  eq(pending[1].spec.method, "cache.usage")
  local snapshot = vim.json.decode(table.concat(vim.fn.readfile(
    "nvim/lua/forge/tests/fixtures/protocol/cache-usage.json"), "\n"))
  keymap.invoke("r", { buffer = id })
  pending[2].callback(snapshot)
  pending[1].callback(nil, "obsolete")
  eq(vim.bo[id].modifiable, false)
  eq(vim.bo[id].readonly, true)
  local text = buffer.text(id)
  for _, label in ipairs({ "Root trees", "Outlines", "Analyses", "Line counts", "Presentations" }) do
    eq(text:match(label .. "%s+(%d+)"), "0")
  end
  keymap.invoke("r", { buffer = id })
  keymap.invoke("q", { buffer = id })
  pending[3].callback(nil, "closed")
  eq(vim.api.nvim_buf_is_valid(id), false)
  notices:assert_none()
end

T["cache request errors remain visible"] = function()
  local pending = mock_client.record()
  local notices = notify.capture()
  local id = require("forge.views.cache").open()
  pending[1].callback(nil, "host unavailable")
  eq(notices:messages(), { "host unavailable" })
  eq(buffer.text(id):match("host unavailable"), "host unavailable")
  keymap.invoke("q", { buffer = id })
end

return T
