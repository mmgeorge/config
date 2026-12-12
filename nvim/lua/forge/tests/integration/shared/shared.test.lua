local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local host = dofile("nvim/lua/forge/tests/support/host.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local temp = dofile("nvim/lua/forge/tests/support/temp.lua")
local equal = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

-- requires-forge-host
T["prompt deletion uses native character deletion outside an accepted path"] = function()
  local workspace = temp.directory("prompt-deletion")
  host.start({ config = true })
  require("forge").setup({
    harness = { provider = "mock" },
    keymaps = { harness = { delete_completed_path = "q" } },
  })
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(workspace)
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  wait_until(function() return state.ready and state.session and state.presentation and state.presentation.ready end,
    "Harness did not start", { timeout_ms = 4000 })
  vim.api.nvim_set_current_win(state.composer_win)
  vim.api.nvim_buf_set_lines(state.composer_buf, 0, -1, false, { "café!" })
  vim.api.nvim_win_set_cursor(0, { 1, 3 })
  keymap.feed("<Esc>q")
  equal(vim.api.nvim_get_current_line(), "caf!")
  keymap.feed('0"a2q')
  equal(vim.api.nvim_get_current_line(), "f!")
  equal(vim.fn.getreg("a"), "ca")
end

return T
