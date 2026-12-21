local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local eq = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["local plugin configures the global mapping on startup"] = function()
  local spec = require("plugins.keyhelp")[1]
  eq(spec.main, "keyhelp")
  eq(spec.event, "VimEnter")
  assert(vim.uv.fs_stat(vim.fs.joinpath(spec.dir, "lua", spec.main, "init.lua")))
  require(spec.main).setup(spec.opts)
  eq(keymap.get("?").buffer, 0)
  eq(keymap.get("?").desc, "Keyhelp")
end

T["editor mappings keep chord prefixes separate from standalone actions"] = function()
  require("keymap")
  local mappings = require("keyhelp.mappings")
  local normal = mappings.collect(0, "n")
  for _, prefix in ipairs({ "g", "o", "z" }) do
    eq(normal[prefix], nil)
    assert(next(mappings.children(normal, prefix)))
  end
  eq(normal.gsa.desc, "Split Window")
  eq(normal.ol.desc, "Show Hover")
  eq(keymap.get("g", { mode = "x" }).rhs, "w")
  eq(keymap.get("g", { mode = "o" }).rhs, "w")
  eq(keymap.get("<C-d>").desc, "Next Error")
  eq(keymap.get("<Leader>l").desc, "Copy to Clipboard")
end

T["layout validates positions and shifted punctuation"] = function()
  local mappings = require("keyhelp.mappings")
  for _, layout in ipairs({ "qwerty", "apt3", "colemak", "dvorak" }) do
    eq(#mappings.layout(layout), 3)
  end
  eq(mappings.layout("apt3")[3], "cmpvxz;,./")
  eq(mappings.key(";", "Leader", true), ":")
  eq(mappings.key("s", "Ctrl", false), vim.keycode("<C-s>"))
  eq(mappings.key("s", "Meta", false), vim.keycode("<M-s>"))
  local custom = { "poiuytrewq", "asdfghjkl;", "zxcvbnm,./" }
  eq(mappings.layout(custom), custom)
  custom[1] = "aaaaaaaaaa"
  eq(pcall(function() mappings.layout(custom) end) == false, true)
end

T["built-in names follow the mode and only describe literal nonrecursive commands"] = function()
  local mappings = require("keyhelp.mappings")
  vim.cmd.enew()
  vim.keymap.set({ "n", "x" }, "a", "r", { buffer = true })
  vim.keymap.set("n", "b", "gk", { buffer = true })
  vim.keymap.set("n", "d", "gg0", { buffer = true })
  vim.keymap.set("n", "e", "w", { buffer = true, remap = true })
  vim.keymap.set("n", "f", "<C-o>", { buffer = true })
  local normal = mappings.collect(0, "n")
  eq(normal.a.desc, "Replace Char")
  eq(mappings.collect(0, "x").a.desc, "Replace")
  eq(normal.b.desc, "Screen Up")
  eq(normal.d.desc, "gg0")
  eq(normal.e.desc, "w")
  eq(normal.f.desc, "Jump Back")
end

T["counted commands use the action name and preserve explicit descriptions"] = function()
  local mappings = require("keyhelp.mappings")
  vim.cmd.enew()
  vim.keymap.set({ "n", "x" }, "a", "12<C-e>", { buffer = true })
  vim.keymap.set({ "n", "x" }, "b", "12<C-U>", { buffer = true })
  vim.keymap.set("n", "c", "4dd", { buffer = true })
  vim.keymap.set("n", "d", "25%", { buffer = true })
  vim.keymap.set("n", "e", "0w", { buffer = true })
  vim.keymap.set("n", "f", "3j", { buffer = true, desc = "Advance" })
  for _, mode in ipairs({ "n", "x" }) do
    local maps = mappings.collect(0, mode)
    eq(maps.a.desc, "Scroll Down 12")
    eq(maps.b.desc, "Scroll Up 12")
  end
  local normal = mappings.collect(0, "n")
  eq(normal.c.desc, "Line Delete 4")
  eq(normal.d.desc, "File Percent 25")
  eq(normal.e.desc, "0w")
  eq(normal.f.desc, "Advance")
end

T["bottom dock fills the editor and groups keyboard rows by hand"] = function()
  vim.cmd.enew()
  require("keyhelp").setup({ layout = "apt3" })
  keymap.invoke("?")
  local config = vim.api.nvim_win_get_config(0)
  eq(config.width, vim.o.columns - 2)
  local lines = vim.api.nvim_buf_get_lines(0, 0, -1, false)
  eq(config.border, { "─", "─", "─", " ", " ", " ", " ", " " })
  eq(config.title[1][2], "KeyhelpSection")
  eq(config.title[3][2], "KeyhelpSelected")
  eq(config.footer[1][2], "KeyhelpHint")
  eq(#lines, 13)
  eq(lines[1], "")
  eq(lines[7], "")
  eq(lines[13], "")
  for _, line in ipairs(lines) do
    if line ~= "" then eq(vim.fn.strdisplaywidth(line), config.width) end
  end
  assert(lines[2]:match("^  w  .*  r  .*  c  "))
  assert(lines[8]:match("^  q  .*  j  .*  z  "))
  keymap.invoke("<Esc>")
end

T["bottom title follows chord and shift changes without moving the keyboard"] = function()
  vim.cmd.enew()
  vim.keymap.set("n", "fgR", function() end, { buffer = true, desc = "Review" })
  require("keyhelp").setup()
  keymap.invoke("?")
  local initial = vim.api.nvim_win_get_config(0)
  local function check_title(key, prefix)
    keymap.invoke(key)
    local config = vim.api.nvim_win_get_config(0)
    local title = table.concat(vim.tbl_map(function(chunk) return chunk[1] end, config.title))
    eq(vim.startswith(title, "  Normal " .. prefix .. "─"), true)
    eq(vim.fn.strdisplaywidth(title), initial.width)
    eq(config.height, initial.height)
  end
  check_title("f", "› f ")
  check_title("g", "› f › g ")
  check_title("<F2>", "› f › g ⇧ ")
  check_title("<BS>", "› f ⇧ ")
  check_title("<F2>", "› f ")
  check_title("<BS>", "")
  check_title("f", "› f ")
  check_title("g", "› f › g ")
  check_title("<Esc>", "› f ")
  check_title("<Esc>", "")
  local picker = vim.api.nvim_get_current_win()
  keymap.invoke("<Esc>")
  eq(vim.api.nvim_win_is_valid(picker), false)
end

T["bottom-right dock shows local overrides, nested Leader and shifted actions"] = function()
  local help = require("keyhelp")
  vim.cmd.enew()
  local source = vim.api.nvim_get_current_win()
  local function bind(lhs, desc)
    vim.keymap.set("n", lhs, function() end, { buffer = true, desc = desc })
  end
  bind("w", "Local action")
  bind("b", "Archive Documents")
  vim.keymap.set("n", "g", "u", { buffer = true })
  vim.keymap.set("n", "d", "u", { buffer = true, desc = "Undo Edit" })
  vim.keymap.set("n", "<Leader>gR", function() end, { desc = "Review changes" })
  bind("(", "Start Group")
  bind("<C-s>", "Submit draft")
  bind("<M-s>", "Edit queued")
  help.setup({
    layout = "apt3", dock = "bottom-right", auto = { enabled = false }, labels = { ["Local action"] = "Local" },
  })
  eq(keymap.get("?").buffer, 0)
  keymap.invoke("?")
  eq(vim.bo.filetype, "Keyhelp")
  local config = vim.api.nvim_win_get_config(0)
  eq(config.width, 40)
  local title = table.concat(vim.tbl_map(function(chunk) return chunk[1] end, config.title))
  eq(vim.fn.strdisplaywidth(title), config.width)
  eq(vim.startswith(title, " Normal "), true)
  eq(vim.endswith(title, " Base  Leader  Ctrl  Meta  Spc "), true)
  eq(buffer.find_row(0, "w Local "), 1)
  eq(buffer.find_row(0, "w Local action"), nil)
  local row = vim.api.nvim_buf_get_lines(0, 1, 2, false)[1]
  eq(vim.fn.strcharpart(row, 0, 20), " g Undo" .. string.rep(" ", 12) .. "›")
  eq(buffer.find_row(0, "b Archive Documen…"), 5)
  eq(vim.trim(config.footer[1][1]), "Tab Mode    ← → Layer")
  eq(buffer.find_row(0, "d Undo Edit"), 3)
  keymap.invoke("<Space>")
  keymap.invoke("g")
  keymap.invoke("<F2>")
  assert(buffer.find_row(0, "R Review changes"))
  keymap.invoke("<F2>")
  keymap.invoke("<Right>")
  assert(buffer.find_row(0, "s Submit draft"))
  keymap.invoke("<Right>")
  assert(buffer.find_row(0, "s Edit queued"))
  keymap.invoke("<Esc>")
  eq(vim.api.nvim_get_current_win(), source)
end

T["Tab cycles source buffer modes on the selected layer"] = function()
  vim.cmd.enew()
  vim.g.mapleader, vim.g.maplocalleader = " ", ","
  local modes = { n = "Normal", i = "Insert", x = "Visual", o = "Op-Pend" }
  for mode, name in pairs(modes) do
    vim.keymap.set(mode, "<Leader>w", function() end, { buffer = true, desc = name .. " action" })
  end
  require("keyhelp").setup({ auto = { enabled = false } })
  keymap.invoke("?")
  keymap.invoke("<Right>")
  for _, mode in ipairs({ "i", "x", "o", "n" }) do
    keymap.invoke("<Tab>")
    eq(vim.trim(vim.api.nvim_win_get_config(0).title[1][1]), modes[mode])
    assert(buffer.find_row(0, "w  " .. modes[mode] .. " action"))
  end
  keymap.invoke("<Esc>")
end

T["shared leaders combine bindings on Leader with local precedence"] = function()
  vim.cmd.enew()
  vim.g.mapleader, vim.g.maplocalleader = " ", " "
  vim.keymap.set("n", "<Leader>w", function() end, { desc = "Track bird" })
  vim.keymap.set("n", "<Leader>r", function() end, { desc = "Ring bird" })
  vim.keymap.set("n", "<LocalLeader>r", function() end, { buffer = true, desc = "Log sighting" })
  require("keyhelp").setup({ auto = { enabled = false } })
  keymap.invoke("?")
  keymap.invoke("<Space>")
  assert(buffer.find_row(0, "w  Track bird"))
  eq(buffer.find_row(0, "Ring bird"), nil)
  assert(buffer.find_row(0, "r  Log sighting"))
  local title = vim.api.nvim_win_get_config(0).title
  local tabs = table.concat(vim.tbl_map(function(chunk) return chunk[1] end, title))
  eq(tabs:find("Local", 1, true), nil)
  keymap.invoke("<Esc>")
end

T["mode changes skip unavailable Local and Spc tabs"] = function()
  vim.cmd.enew()
  vim.g.mapleader, vim.g.maplocalleader = " ", ","
  vim.cmd.imapclear()
  vim.keymap.set("n", "<LocalLeader>w", function() end, { buffer = true, desc = "Water rose" })
  vim.keymap.set("n", "(", function() end, { buffer = true, desc = "Open journal" })
  vim.keymap.set("i", "w", function() end, { buffer = true, desc = "Write note" })
  vim.keymap.set("i", "<C-r>", function() end, { buffer = true, desc = "Record note" })
  require("keyhelp").setup({ auto = { enabled = false } })
  keymap.invoke("?")
  keymap.invoke("<Space>")
  keymap.invoke("<Right>")
  assert(buffer.find_row(0, "w  Water rose"))
  keymap.invoke("<Tab>")
  local title = vim.api.nvim_win_get_config(0).title
  local tabs = table.concat(vim.tbl_map(function(chunk) return chunk[1] end, title))
  eq(vim.endswith(tabs, " Base  Leader  Ctrl  Meta "), true)
  assert(buffer.find_row(0, "w  Write note"))
  keymap.invoke("<Space>")
  keymap.invoke("<Right>")
  assert(buffer.find_row(0, "r  Record note"))
  keymap.invoke("<Esc>")
end

T["Spc gathers off-layout bindings and shows their complete chords"] = function()
  vim.cmd.enew()
  vim.g.mapleader, vim.g.maplocalleader = " ", ","
  local function bind(key, desc)
    vim.keymap.set("n", key, function() end, { buffer = true, desc = desc })
  end
  bind("(", "Start Group")
  bind(")", "End Group")
  bind("<C-_>", "Split Group")
  bind("<Leader>g1", "Group One")
  bind("<C-g>", "Grid Action")
  require("keyhelp").setup({ layout = "apt3", auto = { enabled = false } })
  keymap.invoke("?")
  eq(buffer.find_row(0, "Start Group"), nil)
  keymap.invoke("<Left>")
  assert(buffer.find_row(0, "(  Start Group"))
  assert(buffer.find_row(0, ")  End Group"))
  assert(buffer.find_row(0, "C-_  Split Group"))
  assert(buffer.find_row(0, "Leader g1  Group One"))
  eq(buffer.find_row(0, "Grid Action"), nil)
  keymap.invoke("<Right>")
  eq(buffer.find_row(0, "Start Group"), nil)
  keymap.invoke("<Esc>")
end

T["prefix dispatch respects immediate local leaves and cancellation"] = function()
  local invoked = {}
  local function bind(lhs)
    vim.keymap.set("n", lhs, function() table.insert(invoked, lhs) end, { buffer = true, nowait = true, desc = lhs })
  end
  bind("<Leader>t")
  bind("<Leader>gr")
  vim.keymap.set("n", "o", "<Nop>")
  bind("ok")
  require("keyhelp").setup({ auto = { delay = 5 } })
  eq(require("keyhelp.mappings").collect(0, "n").o, nil)
  keymap.feed("<Leader>t")
  isolation.drain_scheduled_work()
  keymap.feed("<Leader>gr")
  isolation.drain_scheduled_work()
  keymap.feed("o<Esc>")
  isolation.drain_scheduled_work()
  keymap.feed("ok")
  eq(invoked, { "<Leader>t", "<Leader>gr", "ok" })
end

T["automatic preview retains focus and replays the shifted Leader command once"] = function()
  vim.cmd.enew()
  local source = vim.api.nvim_get_current_win()
  local count = 0
  vim.keymap.set("n", "<Leader>gR", function() count = count + 1 end, { buffer = true, desc = "Run review" })
  require("keyhelp").setup()
  local seen
  local original = vim.fn.getcharstr
  local input = { "g", vim.keycode("<F2>"), "R" }
  MiniTest.finally(function() vim.fn.getcharstr = original end)
  vim.fn.getcharstr = function()
    for _, win in ipairs(vim.api.nvim_list_wins()) do
      local buf = vim.api.nvim_win_get_buf(win)
      if vim.bo[buf].filetype == "Keyhelp" then
        eq(vim.api.nvim_win_get_width(win), vim.o.columns - 2)
        eq(vim.api.nvim_win_get_config(win).footer, nil)
        eq(vim.api.nvim_get_current_win(), source)
        seen = buffer.find_row(buf, "R  Run review")
      end
    end
    return table.remove(input, 1)
  end
  keymap.invoke("<Leader>")
  keymap.feed("")
  eq(count, 1)
  assert(seen)
  eq(vim.api.nvim_get_current_win(), source)
end

return T
