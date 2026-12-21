local k = require("keyboard_layout")
local utils = require("utils")

-- Unmaps -
vim.keymap.set({ 'n', 'x' }, 'B', '<Nop>', {})
vim.keymap.set({ 'n', 'x' }, 'o', '<Nop>', {})
vim.keymap.set({ 'n', 'x' }, 'q', '<Nop>', {})
vim.keymap.set({ 'n', 'x' }, 'x', '<Nop>', {})
vim.keymap.set({ 'n', 'x' }, 'b', '<Nop>', {})
vim.keymap.set({ 'n', 'x' }, 'a%', '<Nop>', {})
vim.keymap.set({ 'n', 'x' }, 'w', '<Nop>', {})
vim.keymap.set({ 'n', 'x', 'i' }, '<C-z>', '<Nop>', {})

vim.keymap.del("n", 'gri', {})
vim.keymap.del("n", 'grr', {})
vim.keymap.del({ "n", "x" }, 'gra', {})
vim.keymap.del("n", 'grn', {})

vim.api.nvim_command(":unmap w")
vim.api.nvim_command(":unmap b")
vim.api.nvim_command(":unmap a%")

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

vim.keymap.set("v", 'p', function() require("treesitter_smart_select").select_parent() end)
vim.keymap.set("v", 'P', function() require("treesitter_smart_select").undo_select_parent() end)

vim.keymap.set({ 'n', 'x' }, '<iw>', '<Nop>', {})
vim.keymap.set({ 'n', 'x' }, 'S', '<Nop>', {})

-- Semantic keymaps
vim.keymap.set({ 'n', 'x' }, '<C-a>', 'ggVG', {})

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

k.remap('f', se)
k.remap('a', sb)
k.remap('j', 'h') -- Left
k.remap(';', 'l') -- Right
vim.keymap.set('x', k.key(';'), 'l', { nowait = true, silent = false }) -- Avoid waiting on default `in` textobject.

k.keymap({ 'n' }, 'c/', 'cc')
k.keymap({ 'n' }, 'cc', 'ciw')
k.keymap({ 'n', 'v' }, 'm', 'g^')
k.keymap({ 'n', 'v' }, '/', 'g$')


k.keymap({ 'n', 'x' }, 'gg', 'gg')
k.keymap({ 'n', 'x' }, 'G', 'G')

----Enter Modes
k.keymap('n', 'K', 'O') -- Enter insert above
k.keymap('n', 'L', 'o') -- Enter insert below

vim.keymap.set('i', '<C-j>', '<CR>', { desc = 'Insert newline', silent = true })
k.keymap({ 'n', 'x' }, 'Z', '<C-r>') -- Redo

k.keymap({ 'n' }, 'I', 'O<ESC>') -- Insert blank line below
k.keymap({ 'n' }, 'O', 'o<ESC>') -- Insert blank line above

-- Move text up or down
k.keymap({ 'x' }, 'L', "<CMD>m '<+1<CR>gv=gv") -- Kill
k.keymap({ 'x' }, 'K', "<CMD>m '>-2<CR>gv=gv") -- Kill

k.keymap({ 'n', 'x' }, 'p', 'P')               -- P will paste before cursor & over in x without yanking
k.keymap({ 'i' }, '<C-p>', '<C-o>P')           -- P will paste before cursor & over in x without yanking
k.keymap({ 'x' }, 'u', 'ygv<Esc>')             -- Yank selection and move to the end
vim.keymap.set({ 'n' }, "G",
  function() require('treesj').toggle() end, { nowait = true, silent = false }) -- Join lines
vim.keymap.set({ 'x', 'n' }, "C", "J", { nowait = true, silent = false })       -- Join lines

-- Surround
vim.keymap.set({ 'x' }, "'", "qqc''<Esc>Pq", { nowait = true, silent = false })
vim.keymap.set({ 'x' }, '"', 'qqc""<Esc>Pq', { nowait = true, silent = false })
vim.keymap.set({ 'x' }, '(', 'qqc()<Esc>Pq', { nowait = true, silent = false })
vim.keymap.set({ 'x' }, '<', 'qqc<><Esc>Pq', { nowait = true, silent = false })
vim.keymap.set({ 'x' }, '[', 'qqc[]<Esc>Pq', { nowait = true, silent = false })
vim.keymap.set({ 'x' }, '{', 'qqc{}<Esc>Pq', { nowait = true, silent = false })

vim.keymap.set({ 'n' }, 'zz', 'zf', { nowait = true, silent = false }) -- Add spell check word

-- Spellcheck
vim.keymap.set({ 'n' }, 'Sa', 'zg', { nowait = true, silent = false }) -- Add spell check word

-- Commands
k.keymap_leader({ 'x', 'n' }, 'u', "\"+y") -- Copy to clipboard
k.keymap_leader({ 'x', 'n' }, 'U', "\"+Y") -- Copy to clipboard
k.keymap_leader({ 'x', 'n' }, 'p', "\"+P") -- Paste to clipboard

vim.keymap.set("n", "<leader>f", function()
  return ":IncRename " .. vim.fn.expand("<cword>")
end, { expr = true })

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

k.keymap('n', 'wsl', '<CMD>split<CR>')
k.keymap('n', 'wo', '<C-w>W')
vim.keymap.set({ 'n' }, 'gko', '<CMD>only<CR>', {})
vim.keymap.set({ 'n' }, 'gks', '<CMD>close!<CR>', {})
vim.keymap.set({ 'n' }, 'gkb', '<CMD>bd<CR>', {})

k.keymap('n', 'wq', function() require("trouble").toggle("quickfix") end)

k.keymap('n', '=', 'g;') -- Jump back to last change
k.keymap('n', '{', 'g,') -- Jump recent change
k.keymap({ 'n', 'v' }, '<Tab>', '==')
vim.keymap.set({ 'n' }, '<CR>', 'i<CR><ESC>')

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
end)

k.keymap({ 'n', 'x' }, 'ou', function() vim.diagnostic.open_float(nil, { focus = false }) end)
k.keymap('n', 'ou', vim.lsp.buf.hover)
k.keymap('n', 'oe', function()
      vim.diagnostic.open_float({ bufnr = 0 })
end)

-- Common
k.keymap({ 'i', 'v', 'c', 't', 's', 'o', 'x', 't' }, '<C-o>', '<Esc>') -- Cancel
vim.api.nvim_command(":tnoremap <ESC> <C-\\><C-n>")

-- windows:
k.keymap('n', '<C-_>', '<Plug>(comment_toggle_linewise_current)j') -- Comment line, maps to C-/
-- macos:
k.keymap('n', '<C-/>', '<Plug>(comment_toggle_linewise_current)j') -- Comment line, maps to C-/

k.keymap('n', '<C-e>',
  function()
    vim.diagnostic.jump({
      count = 1,
      severity = {
        vim.diagnostic.severity.ERROR,
      },
      wrap = true
    })
  end)

vim.keymap.set({ 'n' }, '<C-w>', '<CMD>qa!<CR>')
k.keymap('n', '<C-s>', '<CMD>w<CR>')  -- Save file
k.keymap('i', '<C-s>', '<C-o>:w<CR>') -- Save file


vim.keymap.set({ 'n', 'x' }, 'B', function() require "dap".toggle_breakpoint() end, {})

-- Custom Motions

-- Select token
vim.keymap.set({ 'n' }, 'pt', 'viw', {})
vim.keymap.set({ 'n' }, 'lt', 'yiw', {})
vim.keymap.set({ 'n' }, 'jt', 'diw', {})
vim.keymap.set({ 'n' }, 'mt', 'ciw', {})

-- Select "
vim.keymap.set({ 'n' }, 'po"', 'va"', {})
vim.keymap.set({ 'n' }, 'lo"', 'ya"', {})
vim.keymap.set({ 'n' }, 'jo"', 'da"', {})
vim.keymap.set({ 'n' }, 'mo"', 'ca"', {})

-- Select '
vim.keymap.set({ 'n' }, 'po\'', 'va\'', {})
vim.keymap.set({ 'n' }, 'lo\'', 'ya\'', {})
vim.keymap.set({ 'n' }, 'jo\'', 'da\'', {})
vim.keymap.set({ 'n' }, 'mo\'', 'ca\'', {})

-- Select parens
vim.keymap.set({ 'n' }, 'pua', 'vi(', {})
vim.keymap.set({ 'n' }, 'poa', 'va(', {})
vim.keymap.set({ 'n' }, 'lua', 'yi(', {})
vim.keymap.set({ 'n' }, 'loa', 'ya(', {})
vim.keymap.set({ 'n' }, 'jua', 'di(', {})
vim.keymap.set({ 'n' }, 'joa', 'da(', {})
vim.keymap.set({ 'n' }, 'mua', 'ci(', {})
vim.keymap.set({ 'n' }, 'moa', 'ca(', {})

-- Select {
vim.keymap.set({ 'n' }, 'pu.', 'vi{', {})
vim.keymap.set({ 'n' }, 'po.', 'va{', {})
vim.keymap.set({ 'n' }, 'lu.', 'yi{', {})
vim.keymap.set({ 'n' }, 'lo.', 'ya{', {})
vim.keymap.set({ 'n' }, 'ju.', 'di{', {})
vim.keymap.set({ 'n' }, 'jo.', 'da{', {})
vim.keymap.set({ 'n' }, 'mu.', 'ci{', {})

vim.keymap.set({ 'n' }, 'pa', 'v%', {})
vim.keymap.set({ 'n' }, 'la', 'y%', {})
vim.keymap.set({ 'n' }, 'ja', 'd%', {})
vim.keymap.set({ 'n' }, 'ma', 'c%', {})
vim.keymap.set({ 'n' }, 'gca', 'gc%', { remap = true })

-- Select [
vim.keymap.set({ 'n' }, 'pu/', 'vi[', {})
vim.keymap.set({ 'n' }, 'po/', 'va[', {})
vim.keymap.set({ 'n' }, 'lu/', 'yi[', {})
vim.keymap.set({ 'n' }, 'lo/', 'ya[', {})
vim.keymap.set({ 'n' }, 'ju/', 'di[', {})
vim.keymap.set({ 'n' }, 'jo/', 'da[', {})
vim.keymap.set({ 'n' }, 'mu/', 'ci[', {})
vim.keymap.set({ 'n' }, 'mo/', 'ca[', {})

-- Select <
vim.keymap.set({ 'n' }, 'pu,', 'vi<', {})
vim.keymap.set({ 'n' }, 'po,', 'va<', {})
vim.keymap.set({ 'n' }, 'lu,', 'yi<', {})
vim.keymap.set({ 'n' }, 'lo,', 'ya<', {})
vim.keymap.set({ 'n' }, 'ju,', 'di<', {})
vim.keymap.set({ 'n' }, 'jo,', 'da<', {})
vim.keymap.set({ 'n' }, 'mu,', 'ci<', {})
vim.keymap.set({ 'n' }, 'mo,', 'ca<', {})

vim.keymap.set({ 'n', 'x' }, '<A-c>', function() require "dap".continue() end, {})
