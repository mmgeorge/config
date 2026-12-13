local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["submit_leaves_insert_mode"] = function()
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE", "-i", "NONE", "--noplugin" })
  MiniTest.finally(function() pcall(child.stop) end)
  local composer = child.lua([[
    vim.opt.runtimepath:prepend(vim.fn.getcwd() .. "/nvim")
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
    local host = dofile("nvim/lua/forge/tests/support/input.lua").new(state)
    require("forge.client").request = function(spec, callback)
      assert(host.request(spec.method, spec.params, callback), spec.method)
    end
    require("forge.views.harness.input_state").attach(state, function() end)
    _G.submission_requests = host.requests
    vim.api.nvim_buf_set_lines(state.composer_buf, 0, -1, false, { "Send now" })
    require("forge.shared.keymaps").setup_view_keymaps(state.composer_buf, "harness", controller.command_set())
    return state.composer_win
  ]])
  child.type_keys("A")
  MiniTest.expect.equality(child.api.nvim_get_mode().mode, "i")
  child.type_keys("<C-s>")
  dofile("nvim/lua/forge/tests/support/wait.lua")(function()
    return child.lua_get("#_G.submission_requests") == 1
  end, "the composer did not submit")
  MiniTest.expect.equality(child.lua_get("_G.submission_requests[1].parameters.action.message.text"), "Send now")
  MiniTest.expect.equality({ child.api.nvim_get_mode().mode, child.api.nvim_get_current_win() }, { "n", composer })
end

return T
