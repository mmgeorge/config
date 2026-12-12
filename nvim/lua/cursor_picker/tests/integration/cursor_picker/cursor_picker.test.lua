local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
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
  require("cursor_picker").setup(function() error("unexpected fallback") end)
  vim.lsp.buf.code_action({ context = { diagnostics = {} } })
  keymap.invoke("r")
  equal(executed, { "replace", buffer, buffer })
end

return T
