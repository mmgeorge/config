local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local equal = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function action(title, client_id)
  return { action = { title = title }, ctx = { client_id = client_id } }
end

T["duplicate actions keep their original client and index in display order"] = function()
  local origin = vim.api.nvim_get_current_win()
  local items = { action("Replace", 1), action("Replace", 2), action("Add", 1) }
  stub(vim.lsp, "get_client_by_id", function(id)
    return { name = id == 1 and "harper_ls" or "other" }
  end)
  require("cursor_picker").setup()
  local previous_cursor = "n:block-Cursor,i:ver25"
  vim.o.guicursor = previous_cursor
  local calls = {}
  vim.ui.select(items, { kind = "codeaction" }, function(item, index)
    calls[#calls + 1] = { item == items[2], index, vim.api.nvim_get_current_win() }
  end)
  equal(vim.api.nvim_win_get_width(0) + 2, 56)
  equal(vim.api.nvim_win_get_config(0).title_pos, "center")
  equal(vim.api.nvim_win_get_config(0).row, 1)
  equal(vim.api.nvim_win_get_config(0).col, 1)
  equal(vim.o.guicursor, "n:block-ForgeHiddenCursor")
  equal(vim.api.nvim_buf_get_lines(0, 0, -1, false), {
    " r  Replace" .. string.rep(" ", 33) .. "harper_ls",
    " h  Replace" .. string.rep(" ", 33) .. "other",
    " n  Add" .. string.rep(" ", 37) .. "harper_ls",
  })
  keymap.invoke("h")
  equal(vim.o.guicursor, previous_cursor)
  equal(calls, { { true, 2, origin } })
end

T["a selects the dictionary action even after other Add actions"] = function()
  require("cursor_picker").setup()
  local items = {
    action("Add missing imports", 1), action("Replace", 1), action("Ignore", 1),
    action("Rename", 1), action("Extract", 1), action('Add "fernleaf" to the global dictionary', 1),
  }
  local selected
  vim.ui.select(items, { kind = "codeaction" }, function(_, index) selected = index end)
  local lines = vim.api.nvim_buf_get_lines(0, 0, -1, false)
  keymap.invoke("a")
  equal(selected, 6)
  equal(lines[5]:sub(1, 4), " i  ")
  equal(lines[6]:sub(1, 4), " a  ")
end

T["Escape cancels once and q has no picker binding"] = function()
  vim.o.guicursor = ""
  stub(vim.lsp, "get_client_by_id", function() return nil end)
  require("cursor_picker").setup()
  local calls = {}
  vim.ui.select({ action("Quick fix", 1) }, { kind = "codeaction" }, function(item, index)
    calls[#calls + 1] = { item, index }
  end)
  equal(vim.api.nvim_buf_get_lines(0, 0, -1, false), { " r  Quick fix" })
  equal(keymap.find("q", { buffer = 0 }), nil)
  equal(vim.o.guicursor, "n:block-ForgeHiddenCursor")
  keymap.invoke("<Esc>")
  equal(vim.o.guicursor, "a:block-Cursor")
  equal(calls, { {} })
end

T["closing the picker window restores a visible cursor"] = function()
  vim.o.guicursor = ""
  local picker = require("cursor_picker")
  equal(picker.open("Actions", { { label = "Replace" } }, function() end), true)
  equal(vim.o.guicursor, "n:block-ForgeHiddenCursor")
  vim.api.nvim_win_close(0, true)
  equal(vim.o.guicursor, "a:block-Cursor")
end

T["arrows move the Forge highlight by whole action and Enter confirms"] = function()
  local picker = require("cursor_picker")
  picker.setup({ width = 40 })
  local choice
  equal(picker.open("Actions", {
    { label = "Replace", source = "harper_ls" },
    { label = "Disable Harper rule globally", source = "harper_ls" },
    { label = "Ignore", source = "harper_ls" },
  }, function(index) choice = index end), true)
  local function selected_lines()
    local lines = {}
    local namespace = vim.api.nvim_get_namespaces().ForgePicker
    for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(0, namespace, 0, -1, { details = true })) do
      equal(mark[4].line_hl_group, nil)
      if mark[4].hl_group == "ForgeHarnessPickerSelected" then
        local text = vim.api.nvim_buf_get_text(0, mark[2], mark[3], mark[2], mark[4].end_col, {})
        lines[#lines + 1] = text[1]
      end
    end
    return lines
  end
  equal(selected_lines(), { "Replace" })
  keymap.invoke("t")
  equal(selected_lines(), { "Disable Harper rule", "globally" })
  keymap.invoke("s")
  equal(selected_lines(), { "Replace" })
  keymap.invoke("<Up>")
  equal(selected_lines(), { "Ignore" })
  equal(vim.api.nvim_win_get_cursor(0), { 4, 0 })
  keymap.invoke("<Down>")
  equal(selected_lines(), { "Replace" })
  keymap.invoke("<Down>")
  equal(selected_lines(), { "Disable Harper rule", "globally" })
  equal(vim.api.nvim_win_get_cursor(0), { 2, 0 })
  equal(choice, nil)
  keymap.invoke("<CR>")
  equal(choice, 2)
end

T["custom navigation and confirmation keys take priority over shortcuts"] = function()
  local picker = require("cursor_picker")
  picker.setup({ keymaps = { previous = "r", next = "s", confirm = "t" } })
  local choice
  equal(picker.open("Actions", { { label = "First" }, { label = "Second" } },
    function(index) choice = index end), true)
  equal(vim.api.nvim_buf_get_lines(0, 0, -1, false), { " h  First", " n  Second" })
  keymap.invoke("s")
  keymap.invoke("r")
  keymap.invoke("t")
  equal(choice, 1)
end

T["ordinary selections and oversized action lists use Neovim's numbered prompt"] = function()
  stub(vim.lsp, "get_client_by_id", function() return nil end)
  local prompt, choice, selected
  stub(vim.fn, "inputlist", function(lines)
    prompt = lines
    return #lines - 1
  end)
  local picker = require("cursor_picker")
  picker.setup()
  picker.setup()
  local function receive(item, index) choice, selected = item, index end
  vim.ui.select({ "one", "two" }, { prompt = "Choose" }, receive)
  equal(prompt, { "Choose", "1: one", "2: two" })
  equal({ choice, selected }, { "two", 2 })
  local actions = {}
  for index = 1, 52 do actions[index] = action("Action " .. index, 1) end
  local settings = { kind = "codeaction", format_item = function(item) return item.action.title end }
  vim.ui.select(actions, settings, receive)
  equal(prompt[53], "52: Action 52")
  equal(choice == actions[52] and selected == 52, true)
end

T["preferred letters precede unused letters and skip duplicates and q"] = function()
  local picker = require("cursor_picker")
  local rows = {}
  for index = 1, 9 do rows[index] = { label = "Replace" } end
  for _, example in ipairs({ { {}, "rhneaibcd" }, { { shortcuts = "zqz yst" }, "zyabcdefg" } }) do
    picker.setup(example[1])
    local selected
    equal(picker.open("Actions", rows, function(index) selected = index end), true)
    local keys = {}
    for index, line in ipairs(vim.api.nvim_buf_get_lines(0, 0, 9, false)) do
      keys[index] = line:sub(2, 2)
    end
    equal(table.concat(keys), example[2])
    keymap.invoke(keys[9])
    equal(selected, 9)
  end
end

T["wrapped actions end one row above the cursor and fit against the right edge"] = function()
  local picker = require("cursor_picker")
  picker.setup({ width = 40, shortcuts = "d" })
  stub(vim.fn, "screenpos", function() return { row = 10, col = vim.o.columns } end)
  local choice
  equal(picker.open("Code actions", {
    { label = "Disable Harper rule globally", source = "harper_ls" },
  }, function(index) choice = index end), true)
  equal(vim.api.nvim_win_get_width(0) + 2, 40)
  equal(vim.api.nvim_win_get_config(0).row, -4)
  equal(vim.api.nvim_win_get_config(0).col, -40)
  equal(vim.api.nvim_buf_get_lines(0, 0, -1, false), {
    " d  Disable Harper rule     harper_ls",
    "    globally",
  })
  keymap.invoke("d")
  equal(choice, 1)
end

return T
