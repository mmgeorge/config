local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local host = dofile("nvim/lua/forge/tests/support/host.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local harper_server = dofile("nvim/lua/forge/tests/support/harper_server.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local equal = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["native code actions encode the cursor and execute the selected spelling command"] = function()
  local buffer = vim.api.nvim_get_current_buf()
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { "é teh" })
  vim.api.nvim_win_set_cursor(0, { 1, 3 })
  local executed
  local client = {
    id = 1, name = "harper_ls", offset_encoding = "utf-16",
    exec_cmd = function(_, command, context)
      executed = { command.command, context.bufnr, vim.api.nvim_get_current_buf() }
    end,
  }
  stub(vim.lsp, "get_clients", function() return { client } end)
  stub(vim.lsp, "get_client_by_id", function() return client end)
  stub(vim.lsp, "buf_request_all", function(target, method, parameters, receive)
    equal(method, "textDocument/codeAction")
    equal(parameters(client).range.start, { line = 0, character = 2 })
    receive({ {
      context = { bufnr = target, client_id = client.id },
      result = {
        { title = "Replace with the", command = "replace" },
        { title = "Add to dictionary", command = "add" },
      },
    } })
  end)
  require("cursor_picker").setup()
  vim.lsp.buf.code_action({ context = { diagnostics = {} } })
  keymap.invoke("r")
  equal(executed, { "replace", buffer, buffer })
end

-- requires-forge-host
T["Harper applies a suggestion after the picker returns to the Harness composer"] = function()
  local workspace = host.start({ config = true }).data
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  harper_server.install()
  stub(require("forge.text.wordlist"), "harper_dictionary", function(_, callback)
    callback(workspace .. "/dictionary.txt")
  end)
  require("cursor_picker").setup()
  require("forge").setup({
    harness = { provider = "mock" },
    text_correction = { enabled = false },
    harper = { enabled = true, cmd = { vim.v.progpath }, disabled_rules = false },
  })
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(workspace)
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  wait_until(function() return state.ready and state.session and state.presentation and state.presentation.ready end,
    "Harness did not start", { timeout_ms = 4000 })
  vim.api.nvim_set_current_win(state.composer_win)
  local buffer = state.composer_buf
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { "Fix the the typo." })
  vim.api.nvim_win_set_cursor(0, { 1, 5 })
  wait_until(function() return #vim.diagnostic.get(buffer) > 0 end, "Missing Harper diagnostic")
  vim.lsp.buf.code_action()
  wait_until(function() return vim.bo.filetype == "CursorPicker" end, "Missing action picker")
  keymap.invoke("<CR>")
  equal(vim.api.nvim_buf_get_lines(buffer, 0, -1, false), { "Fix the typo." },
    { fail_reason = vim.inspect(errors:messages()) })
end

return T
