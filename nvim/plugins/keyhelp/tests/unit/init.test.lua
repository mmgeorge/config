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
  eq(normal.a.desc, "Replace Character")
  eq(mappings.collect(0, "x").a.desc, "Replace Selection")
  eq(normal.b.desc, "Screen Line Up")
  eq(normal.d.desc, "gg0")
  eq(normal.e.desc, "w")
  eq(normal.f.desc, "Jump Back")
end

T["global help shows local overrides, nested Leader and shifted actions"] = function()
  local help = require("keyhelp")
  vim.cmd.enew()
  local source = vim.api.nvim_get_current_win()
  local function bind(lhs, desc)
    vim.keymap.set("n", lhs, function() end, { buffer = true, desc = desc })
  end
  bind("w", "Local action")
  vim.keymap.set("n", "g", "u", { buffer = true })
  vim.keymap.set("n", "d", "u", { buffer = true, desc = "Undo Edit" })
  bind("<leader>gR", "Review changes")
  bind("<C-s>", "Submit draft")
  bind("<M-s>", "Edit queued")
  help.setup({ layout = "apt3" })
  eq(keymap.get("?").buffer, 0)
  keymap.invoke("?")
  eq(vim.bo.filetype, "Keyhelp")
  local config = vim.api.nvim_win_get_config(0)
  local title = table.concat(vim.tbl_map(function(chunk) return chunk[1] end, config.title))
  eq(vim.fn.strdisplaywidth(title), config.width)
  eq(vim.startswith(title, " Normal "), true)
  eq(vim.endswith(title, " Base  Leader  Ctrl  Meta "), true)
  eq(buffer.find_row(0, "w Local action"), 1)
  local row = vim.api.nvim_buf_get_lines(0, 1, 2, false)[1]
  eq(vim.fn.strcharpart(row, 0, 24), " g Undo" .. string.rep(" ", 16) .. "›")
  local footer = config.footer
  eq(vim.startswith(footer[1][1], "› Chord"), true)
  eq(buffer.find_row(0, "d Undo Edit"), 3)
  keymap.invoke("<Tab>")
  keymap.invoke("g")
  keymap.invoke("<F2>")
  assert(buffer.find_row(0, "R Review changes"))
  keymap.invoke("<F2>")
  keymap.invoke("<Tab>")
  assert(buffer.find_row(0, "s Submit draft"))
  keymap.invoke("<Tab>")
  assert(buffer.find_row(0, "s Edit queued"))
  keymap.invoke("<Esc>")
  eq(vim.api.nvim_get_current_win(), source)
end

T["prefix dispatch respects immediate local leaves and cancellation"] = function()
  local invoked = {}
  local function bind(lhs)
    vim.keymap.set("n", lhs, function() table.insert(invoked, lhs) end, { buffer = true, nowait = true, desc = lhs })
  end
  bind("<Leader>t")
  bind("<Leader>gr")
  bind("ok")
  require("keyhelp").setup({ delay = 5 })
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
        eq(vim.api.nvim_get_current_win(), source)
        seen = buffer.find_row(buf, "R Run review")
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
