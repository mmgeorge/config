local k = require("keyboard_layout")
local utils = require("utils")

-- Unmaps -
vim.keymap.set({ 'n', 'x' }, 'B', '<Nop>', {})
vim.keymap.set({ 'n', 'x' }, 'o', '<Nop>', {})
vim.keymap.set({ 'n', 'x' }, 'q', '<Nop>', {})
vim.keymap.set({ 'n', 'x' }, 'x', '<Nop>', {})
vim.keymap.set({ 'n', 'x' }, 'b', '<Nop>', {})
vim.keymap.set({ 'n', 'x' }, 'w', '<Nop>', {})
vim.keymap.set({ 'n', 'x', 'i' }, '<C-z>', '<Nop>', {})

vim.keymap.del("n", 'gri', {})
vim.keymap.del("n", 'grr', {})
vim.keymap.del({ "n", "x" }, 'gra', {})
vim.keymap.del("n", 'grn', {})

vim.api.nvim_command(":unmap w")
vim.api.nvim_command(":unmap b")

local se = "<cmd>lua require('spider').motion('e')<CR>"
local sb = "<cmd>lua require('spider').motion('b')<CR>"
local up = '10<C-U>'
local down = '10<C-e>'
local forward = '<C-i>'
local back = '<C-o>'

for i, v in ipairs(k.keys) do
  if v ~= '' then
    k.uremap(k.qwerty[i], v)
  end
end

vim.keymap.del("v", 'T', {}) -- IMPORTANT! Was accidently triggering a full copy of everything?
vim.keymap.del("n", 'T', {}) -- Bound to GJ?
vim.keymap.del("v", 'p', {})
vim.keymap.del("v", 'P', {})
vim.keymap.del("n", "<C-w><C-d>")
vim.keymap.del("n", "<C-w>d")

vim.keymap.set("v", 'p', function() require("treesitter_smart_select").select_parent() end, { desc = "Expand Selection" })
vim.keymap.set("v", 'P', function() require("treesitter_smart_select").undo_select_parent() end, { desc = "Shrink Selection" })

vim.keymap.set({ 'n', 'x' }, '<iw>', '<Nop>', {})
vim.keymap.set({ 'n', 'x' }, 'S', '<Nop>', {})

-- Semantic keymaps
vim.keymap.set({ 'n', 'x' }, '<C-a>', 'ggVG', { desc = "Select All" })

vim.keymap.set({ 'n', 'x' }, '<Tab>', '==', {})
vim.keymap.set({ 'i' }, '<Tab>', '<C-f>', {})

vim.keymap.set({ 'n', 'x' }, '<C-p>', '<C-v>')

k.keymap('n', ',', back)
k.keymap('n', '<', forward)
k.keymap({ 'n', 'x' }, 'k', up)
k.keymap({ 'n', 'x' }, 'l', down)

vim.api.nvim_command(":nnoremap " .. '(' .. ' ' .. '%')
vim.api.nvim_command(":xnoremap " .. '(' .. ' ' .. '%')
vim.api.nvim_command(":onoremap " .. '(' .. ' ' .. '%')
vim.keymap.set({ 'n', 'x' }, '(', '%')

vim.api.nvim_command(":nnoremap " .. ')' .. ' ' .. '%')
vim.api.nvim_command(":xnoremap " .. ')' .. ' ' .. '%')
vim.api.nvim_command(":onoremap " .. ')' .. ' ' .. '%')

k.remap('f', se, "End of Subword")
k.remap('a', sb, "Previous Subword")
k.remap('j', 'h') -- Left
k.remap(';', 'l') -- Right
vim.keymap.set('x', k.key(';'), 'l', { nowait = true, silent = false }) -- Avoid waiting on default `in` textobject.

k.keymap({ 'n' }, 'c/', 'cc')
k.keymap({ 'n' }, 'cc', 'ciw', "Change Inner Word")
k.keymap({ 'n', 'v' }, 'm', 'g^')
k.keymap({ 'n', 'v' }, '/', 'g$')


k.keymap({ 'n', 'x' }, 'gg', 'gg')
k.keymap({ 'n', 'x' }, 'G', 'G')

----Enter Modes
k.keymap('n', 'K', 'O') -- Enter insert above
k.keymap('n', 'L', 'o') -- Enter insert below

vim.keymap.set('i', '<C-j>', '<CR>', { desc = 'Insert newline', silent = true })
k.keymap({ 'n', 'x' }, 'Z', '<C-r>') -- Redo

k.keymap({ 'n' }, 'I', 'O<ESC>', "Blank Line Above")
k.keymap({ 'n' }, 'O', 'o<ESC>', "Blank Line Below")

-- Move text up or down
k.keymap({ 'x' }, 'L', "<CMD>m '<+1<CR>gv=gv", "Move Selection Down")
k.keymap({ 'x' }, 'K', "<CMD>m '>-2<CR>gv=gv", "Move Selection Up")

k.keymap({ 'n', 'x' }, 'p', 'P')               -- P will paste before cursor & over in x without yanking
k.keymap({ 'i' }, '<C-p>', '<C-o>P', "Paste Before")
k.keymap({ 'x' }, 'u', 'ygv<Esc>', "Copy Selection")
vim.keymap.set({ 'n' }, "G",
  function() require('treesj').toggle() end, { nowait = true, silent = false, desc = "Toggle Split or Join" })
vim.keymap.set({ 'x', 'n' }, "C", "J", { nowait = true, silent = false })       -- Join lines

-- Surround
vim.keymap.set({ 'x' }, "'", "qqc''<Esc>Pq", { nowait = true, silent = false, desc = "Wrap in ' '" })
vim.keymap.set({ 'x' }, '"', 'qqc""<Esc>Pq', { nowait = true, silent = false, desc = "Wrap in \" \"" })
vim.keymap.set({ 'x' }, '(', 'qqc()<Esc>Pq', { nowait = true, silent = false, desc = "Wrap in Parentheses" })
vim.keymap.set({ 'x' }, '<', 'qqc<><Esc>Pq', { nowait = true, silent = false, desc = "Wrap in < >" })
vim.keymap.set({ 'x' }, '[', 'qqc[]<Esc>Pq', { nowait = true, silent = false, desc = "Wrap in Brackets" })
vim.keymap.set({ 'x' }, '{', 'qqc{}<Esc>Pq', { nowait = true, silent = false, desc = "Wrap in Braces" })

vim.keymap.set({ 'n' }, 'zz', 'zf', { nowait = true, silent = false }) -- Add spell check word

-- Commands
k.keymap_leader({ 'x', 'n' }, 'u', "\"+y", "Copy to Clipboard")
k.keymap_leader({ 'x', 'n' }, 'U', "\"+Y", "Copy Lines")
k.keymap_leader({ 'x', 'n' }, 'p', "\"+P", "Paste from Clipboard")

vim.keymap.set("n", "<leader>f", function()
  return ":IncRename " .. vim.fn.expand("<cword>")
end, { expr = true, desc = "Rename Symbol" })

-- Window
vim.keymap.set('n', '<Left>', '<Cmd>tabprevious<CR>', { desc = 'Previous tab' })
vim.keymap.set('n', '<Right>', '<Cmd>tabnext<CR>', { desc = 'Next tab' })
vim.keymap.set('n', 'gn', '<Cmd>tabnew<CR>', { desc = 'New tab' })
vim.keymap.set('n', 'gj', '<Cmd>tabclose<CR>', { desc = 'Close current tab' })
vim.keymap.set('n', '<A-r>', '<Cmd>tabmove -1<CR>', { desc = 'Move current tab left' })
vim.keymap.set('n', '<A-h>', '<Cmd>tabmove +1<CR>', { desc = 'Move current tab right' })

vim.api.nvim_create_autocmd('CmdlineLeave', {
  group = vim.api.nvim_create_augroup('TabCloseAlias', { clear = true }),
  pattern = ':',
  desc = 'Close the current tab with :tc',
  callback = function()
    -- Blink's Enter mapping bypasses command-line abbreviations.
    if not vim.v.event.abort and vim.fn.getcmdline() == 'tc' then
      vim.fn.setcmdline('tabclose')
    end
  end,
})

k.keymap('n', 'wsl', '<CMD>split<CR>', "Split Window")
k.keymap('n', 'wo', '<C-w>W', "Previous Window")
vim.keymap.set({ 'n' }, 'gko', '<CMD>only<CR>', { desc = "Close Other Windows" })
vim.keymap.set({ 'n' }, 'gks', '<CMD>close!<CR>', { desc = "Force Close Window" })
vim.keymap.set({ 'n' }, 'gkb', '<CMD>bd<CR>', { desc = "Delete Buffer" })

k.keymap('n', 'wq', function() require("trouble").toggle("quickfix") end, "Toggle Quickfix")

k.keymap('n', '=', 'g;') -- Jump back to last change
k.keymap('n', '{', 'g,') -- Jump recent change
k.keymap({ 'n', 'v' }, '<Tab>', '==', "Reindent Lines")
vim.keymap.set({ 'n' }, '<CR>', 'i<CR><ESC>', { desc = "Split Line" })

k.keymap('n', '.', function()
  Snacks.picker.lsp_definitions({
    on_show = function()
      vim.api.nvim_command('stopinsert')
    end,
    formatters = {
      file = {
        truncate = 40
      }
    }
  })
end, "Go to Definition")

k.keymap({ 'n', 'x' }, 'ou', function() vim.diagnostic.open_float(nil, { focus = false }) end, "Show Diagnostics")
k.keymap('n', 'ou', vim.lsp.buf.hover, "Show Hover")
k.keymap('n', 'oe', function()
      vim.diagnostic.open_float({ bufnr = 0 })
end, "Show Diagnostics")

-- Common
k.keymap({ 'i', 'v', 'c', 't', 's', 'o', 'x', 't' }, '<C-o>', '<Esc>', "Cancel")
vim.api.nvim_command(":tnoremap <ESC> <C-\\><C-n>")

-- windows:
k.keymap('n', '<C-_>', '<Plug>(comment_toggle_linewise_current)j', "Toggle Line Comment")
-- macos:
k.keymap('n', '<C-/>', '<Plug>(comment_toggle_linewise_current)j', "Toggle Line Comment")

k.keymap('n', '<C-e>',
  function()
    vim.diagnostic.jump({
      count = 1,
      severity = {
        vim.diagnostic.severity.ERROR,
      },
      wrap = true
    })
  end, "Next Error")

vim.keymap.set({ 'n' }, '<C-w>', '<CMD>qa!<CR>', { desc = "Quit Without Saving" })
k.keymap('n', '<C-s>', '<CMD>w<CR>', "Save File")
k.keymap('i', '<C-s>', '<C-o>:w<CR>', "Save File")


vim.keymap.set({ 'n', 'x' }, 'B', function() require "dap".toggle_breakpoint() end, { desc = "Toggle Breakpoint" })

-- Custom Motions

-- Select token
vim.keymap.set({ 'n' }, 'pt', 'viw', { desc = "Select Inner Word" })
vim.keymap.set({ 'n' }, 'lt', 'yiw', { desc = "Copy Inner Word" })
vim.keymap.set({ 'n' }, 'jt', 'diw', { desc = "Delete Inner Word" })
vim.keymap.set({ 'n' }, 'mt', 'ciw', { desc = "Change Inner Word" })

-- Select "
vim.keymap.set({ 'n' }, 'po"', 'va"', { desc = "Select Around \"\"" })
vim.keymap.set({ 'n' }, 'lo"', 'ya"', { desc = "Copy Around \"\"" })
vim.keymap.set({ 'n' }, 'jo"', 'da"', { desc = "Delete Around \"\"" })
vim.keymap.set({ 'n' }, 'mo"', 'ca"', { desc = "Change Around \"\"" })

-- Select '
vim.keymap.set({ 'n' }, 'po\'', 'va\'', { desc = "Select Around ''" })
vim.keymap.set({ 'n' }, 'lo\'', 'ya\'', { desc = "Copy Around ''" })
vim.keymap.set({ 'n' }, 'jo\'', 'da\'', { desc = "Delete Around ''" })
vim.keymap.set({ 'n' }, 'mo\'', 'ca\'', { desc = "Change Around ''" })

-- Select parens
vim.keymap.set({ 'n' }, 'pua', 'vi(', { desc = "Select Inside ()" })
vim.keymap.set({ 'n' }, 'poa', 'va(', { desc = "Select Around ()" })
vim.keymap.set({ 'n' }, 'lua', 'yi(', { desc = "Copy Inside ()" })
vim.keymap.set({ 'n' }, 'loa', 'ya(', { desc = "Copy Around ()" })
vim.keymap.set({ 'n' }, 'jua', 'di(', { desc = "Delete Inside ()" })
vim.keymap.set({ 'n' }, 'joa', 'da(', { desc = "Delete Around ()" })
vim.keymap.set({ 'n' }, 'mua', 'ci(', { desc = "Change Inside ()" })
vim.keymap.set({ 'n' }, 'moa', 'ca(', { desc = "Change Around ()" })

-- Select {
vim.keymap.set({ 'n' }, 'pu.', 'vi{', { desc = "Select Inside {}" })
vim.keymap.set({ 'n' }, 'po.', 'va{', { desc = "Select Around {}" })
vim.keymap.set({ 'n' }, 'lu.', 'yi{', { desc = "Copy Inside {}" })
vim.keymap.set({ 'n' }, 'lo.', 'ya{', { desc = "Copy Around {}" })
vim.keymap.set({ 'n' }, 'ju.', 'di{', { desc = "Delete Inside {}" })
vim.keymap.set({ 'n' }, 'jo.', 'da{', { desc = "Delete Around {}" })
vim.keymap.set({ 'n' }, 'mu.', 'ci{', { desc = "Change Inside {}" })

vim.keymap.set({ 'n' }, 'pa', 'v%', { desc = "Select to Match" })
vim.keymap.set({ 'n' }, 'la', 'y%', { desc = "Copy to Match" })
vim.keymap.set({ 'n' }, 'ja', 'd%', { desc = "Delete to Match" })
vim.keymap.set({ 'n' }, 'ma', 'c%', { desc = "Change to Match" })
vim.keymap.set({ 'n' }, 'gca', 'gc%', { remap = true }, { desc = "Comment to Match" })

-- Select [
vim.keymap.set({ 'n' }, 'pu/', 'vi[', { desc = "Select Inside []" })
vim.keymap.set({ 'n' }, 'po/', 'va[', { desc = "Select Around []" })
vim.keymap.set({ 'n' }, 'lu/', 'yi[', { desc = "Copy Inside []" })
vim.keymap.set({ 'n' }, 'lo/', 'ya[', { desc = "Copy Around []" })
vim.keymap.set({ 'n' }, 'ju/', 'di[', { desc = "Delete Inside []" })
vim.keymap.set({ 'n' }, 'jo/', 'da[', { desc = "Delete Around []" })
vim.keymap.set({ 'n' }, 'mu/', 'ci[', { desc = "Change Inside []" })
vim.keymap.set({ 'n' }, 'mo/', 'ca[', { desc = "Change Around []" })

-- Select <
vim.keymap.set({ 'n' }, 'pu,', 'vi<', { desc = "Select Inside <>" })
vim.keymap.set({ 'n' }, 'po,', 'va<', { desc = "Select Around <>" })
vim.keymap.set({ 'n' }, 'lu,', 'yi<', { desc = "Copy Inside <>" })
vim.keymap.set({ 'n' }, 'lo,', 'ya<', { desc = "Copy Around <>" })
vim.keymap.set({ 'n' }, 'ju,', 'di<', { desc = "Delete Inside <>" })
vim.keymap.set({ 'n' }, 'jo,', 'da<', { desc = "Delete Around <>" })
vim.keymap.set({ 'n' }, 'mu,', 'ci<', { desc = "Change Inside <>" })
vim.keymap.set({ 'n' }, 'mo,', 'ca<', { desc = "Change Around <>" })

vim.keymap.set({ 'n', 'x' }, '<A-c>', function() require "dap".continue() end, { desc = "Continue Debugging" })
