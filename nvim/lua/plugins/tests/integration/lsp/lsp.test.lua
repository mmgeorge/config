local MiniTest = require("mini.test")
local eq = MiniTest.expect.equality
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local T = MiniTest.new_set()

T["review comment shortcut offers a dictionary action at a UTF-16 position"] = function()
  local lsp = vim.iter(require("plugins.lsp")):find(function(spec) return spec[1] == "neovim/nvim-lspconfig" end)
  lsp.init()

  local prefix = vim.fn.nr2char(0x1f642) .. " "
  local comment = buffer.scratch({ prefix .. "teh" }, { name = "forge://test/review-comment" })
  vim.api.nvim_set_current_buf(comment)
  vim.api.nvim_win_set_cursor(0, { 1, #prefix })

  local title = 'Add "teh" to the global dictionary'
  local command = "test.addToDictionary"
  local requested_range
  local id = assert(vim.lsp.start({
    name = "review-spell-fixture",
    cmd = function()
      local request_id = 0
      return {
        request = function(method, params, callback)
          request_id = request_id + 1
          local result
          if method == "initialize" then
            result = { capabilities = { positionEncoding = "utf-16", codeActionProvider = true } }
          elseif method == "textDocument/codeAction" then
            requested_range = params.range
            result = { { title = title, kind = "quickfix",
              command = { title = title, command = command, arguments = { "teh" } } } }
          end
          vim.schedule(function() callback(nil, result) end)
          return true, request_id
        end,
        notify = function() return true end,
        is_closing = function() return false end,
        terminate = function() end,
      }
    end,
  }, { bufnr = comment }))
  MiniTest.finally(function()
    local client = vim.lsp.get_client_by_id(id)
    if client then pcall(client.stop, client, true) end
  end)
  wait_until(function() return vim.lsp.get_clients({ bufnr = comment, id = id })[1] end,
    "Spell client did not initialize")

  local selection, choose, added
  stub(vim.ui, "select", function(items, opts, on_choice)
    selection = { kind = opts.kind, titles = vim.tbl_map(opts.format_item, items) }
    choose = function() on_choice(items[1], 1) end
  end)
  stub(vim.lsp.commands, command, function(action) added = action.arguments end)
  local shortcut = (vim.g.mapleader or "\\") .. require("keyboard_layout").key("a")
  eq(keymap.get(shortcut, { buffer = comment }).buffer, 1)
  eq(keymap.get(shortcut, { buffer = comment, mode = "x" }).buffer, 1)
  keymap.invoke(shortcut, { buffer = comment })

  wait_until(function() return selection end, "The code-action picker did not open")
  eq(requested_range, { start = { line = 0, character = 3 }, ["end"] = { line = 0, character = 3 } })
  eq(selection, { kind = "codeaction", titles = { title } })
  eq(added, nil)
  choose()
  eq(added, { "teh" })
end

return T
