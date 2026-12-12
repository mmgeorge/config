local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local equal = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function action(title, client_id)
  return { action = { title = title }, ctx = { client_id = client_id } }
end

T["duplicate actions keep their original client and index and reserve later initials"] = function()
  local origin = vim.api.nvim_get_current_win()
  local items = { action("Replace", 1), action("Replace", 2), action("Add", 1) }
  stub(vim.lsp, "get_client_by_id", function(id)
    return { name = id == 1 and "harper_ls" or "other" }
  end)
  require("cursor_picker").setup(function() error("unexpected fallback") end)
  local calls = {}
  vim.ui.select(items, { kind = "codeaction" }, function(item, index)
    calls[#calls + 1] = { item == items[2], index, vim.api.nvim_get_current_win() }
  end)
  equal(vim.api.nvim_buf_get_lines(0, 1, 4, false), {
    "  [r]  Replace  [harper_ls]",
    "  [b]  Replace  [other]",
    "  [a]  Add  [harper_ls]",
  })
  keymap.invoke("b")
  equal(calls, { { true, 2, origin } })
end

T["q and Escape cancel once even when an action starts with q"] = function()
  stub(vim.lsp, "get_client_by_id", function() return nil end)
  require("cursor_picker").setup(function() error("unexpected fallback") end)
  for _, key in ipairs({ "q", "<Esc>" }) do
    local calls = {}
    vim.ui.select({ action("Quick fix", 1) }, { kind = "codeaction" }, function(item, index)
      calls[#calls + 1] = { item, index }
    end)
    equal(vim.api.nvim_buf_get_lines(0, 1, 2, false), { "  [a]  Quick fix" })
    keymap.invoke(key)
    equal(calls, { {} })
  end
end

T["ordinary selections and oversized action lists reach the fallback unchanged"] = function()
  stub(vim.lsp, "get_client_by_id", function() return nil end)
  local items, options, callback
  require("cursor_picker").setup(function(values, settings, choose)
    items, options, callback = values, settings, choose
  end)
  local function receive() end
  local choices = { "one", "two" }
  vim.ui.select(choices, nil, receive)
  equal(items == choices and options == nil and callback == receive, true)
  local actions = {}
  for index = 1, 52 do actions[index] = action("Action " .. index, 1) end
  local settings = { kind = "codeaction" }
  vim.ui.select(actions, settings, receive)
  equal(items == actions and options == settings and callback == receive, true)
end

return T
