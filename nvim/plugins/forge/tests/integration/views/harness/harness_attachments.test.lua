local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["submit_leaves_insert_mode"] = function()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  state.session = { id = "composer-submit", provider = "mock" }
  state.capability = {}
  state.composer_win = vim.api.nvim_get_current_win()
  state.composer_buf = vim.api.nvim_get_current_buf()
  state.presentation = { capture_prompt = function()
    return { buffer = state.composer_buf, document = "composer", is_current = function() return true end }
  end }
  controller.refresh_winbar = function() end
  require("forge.views.harness.prompt_history").record = function() end
  local host = dofile("nvim/plugins/forge/tests/support/mock_client.lua").new()
  local rpc = require("forge.rpc")
  host:respond(rpc.active.input_get, { revision = 0, messages = {}, suspended = false, execution_busy = false })
  host:defer(rpc.active.input_apply)
  require("forge.views.harness.input_state").attach(state, function() end)
  require("forge.shared.keymap_setup").setup_view_keymaps(state.composer_buf, "harness", controller.command_set())

  -- The ! flag prevents feedkeys from forcing Escape when its typeahead runs out.
  local stalled = false
  local guard = vim.defer_fn(function()
    stalled = true
    vim.api.nvim_input("<Esc>")
  end, 1000)
  dofile("nvim/plugins/forge/tests/support/keymap.lua").feed("iSend now<C-s>", "xt!")
  if not guard:is_closing() then guard:stop() guard:close() end
  assert(not stalled, "Submit left the composer in Insert mode")
  local submission = host:take(rpc.active.input_apply)
  MiniTest.expect.equality(submission.spec.params.action.message.text, "Send now")
  MiniTest.expect.equality(vim.api.nvim_get_mode().mode, "n")
  MiniTest.expect.equality(vim.api.nvim_get_current_win(), state.composer_win)
end

return T
