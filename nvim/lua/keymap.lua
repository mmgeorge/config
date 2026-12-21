-- Prefixes and disabled defaults
vim.keymap.set({ 'n', 'x' }, 'o', '<Nop>')
vim.keymap.set({ 'n', 'x', 'i' }, '<C-z>', '<Nop>')
vim.keymap.del("n", 'gri')
vim.keymap.del("n", 'grr')
vim.keymap.del({ "n", "x" }, 'gra')
vim.keymap.del("n", 'grn')
vim.keymap.del("n", "<C-w><C-d>")
vim.keymap.del("n", "<C-w>d")

-- Literal keys in Normal, Visual and Operator-pending modes
local modes = { 'n', 'x', 'o' }
vim.keymap.set({ 'x', 'o' }, 'g', 'w')
vim.keymap.set({ 'x', 'o' }, 'G', 'W')
vim.keymap.set(modes, 'd', 'a')
vim.keymap.set(modes, 'D', 'A')
vim.keymap.set(modes, 's', 'gk')
vim.keymap.set('o', 'S', 'GK')
vim.keymap.set(modes, 't', 'gj')
vim.keymap.set('o', 'T', 'GJ')
vim.keymap.set(modes, 'k', 'g')
vim.keymap.set('o', 'K', 'G')
vim.keymap.set(modes, 'x', 'u')
vim.keymap.set('o', 'X', 'U')
vim.keymap.set(modes, 'c', 'r')
vim.keymap.set('o', 'C', 'R')
vim.keymap.set(modes, 'm', 'c')
vim.keymap.set(modes, 'M', 'C')
vim.keymap.set({ 'n', 'o' }, 'p', 'v')
vim.keymap.set({ 'n', 'o' }, 'P', 'V')
vim.keymap.set(modes, 'v', 'b')
vim.keymap.set(modes, 'V', 'B')
vim.keymap.set(modes, 'q', 'x')
vim.keymap.set(modes, 'Q', 'X')
vim.keymap.set({ 'n', 'o' }, 'l', 'y')
vim.keymap.set(modes, 'L', 'Y')
vim.keymap.set(modes, 'u', 'i')
vim.keymap.set({ 'x', 'o' }, 'U', 'I')
vim.keymap.set('o', 'y', 'p')
vim.keymap.set(modes, 'Y', 'P')
vim.keymap.set(modes, 'j', 'd')
vim.keymap.set(modes, 'J', 'D')
vim.keymap.set('o', ';', '^')
vim.keymap.set({ 'x', 'o' }, '.', ';')
vim.keymap.set('o', '/', '$')

vim.keymap.set("v", 'p', function() require("treesitter_smart_select").select_parent() end, { desc = "Expand Selection" })
vim.keymap.set("v", 'P', function() require("treesitter_smart_select").undo_select_parent() end, { desc = "Shrink Selection" })

vim.keymap.set({ 'n', 'x' }, '<iw>', '<Nop>', {})
vim.keymap.set({ 'n', 'x' }, 'S', '<Nop>', {})

-- Semantic keymaps
vim.keymap.set({ 'n', 'x' }, '<C-a>', 'ggVG', { desc = "Select All" })

vim.keymap.set({ 'i' }, '<Tab>', '<C-f>', {})

vim.keymap.set({ 'n', 'x' }, '<C-p>', '<C-v>')

vim.keymap.set('n', ',', '<C-o>', { nowait = true })
vim.keymap.set('n', '<', '<C-i>', { nowait = true })
vim.keymap.set({ 'n', 'x' }, 'e', '10<C-U>', { nowait = true })
vim.keymap.set({ 'n', 'x' }, 'a', '10<C-e>', { nowait = true })
vim.keymap.set({ 'n', 'o' }, '(', '%')
vim.keymap.set(modes, ')', '%')
vim.keymap.set(modes, 'h', "<cmd>lua require('spider').motion('e')<CR>", { desc = "End of Subword" })
vim.keymap.set(modes, 'r', "<cmd>lua require('spider').motion('b')<CR>", { desc = "Previous Subword" })
vim.keymap.set(modes, 'n', 'h')
vim.keymap.set({ 'n', 'o' }, 'i', 'l')
vim.keymap.set('x', 'i', 'l', { nowait = true })

vim.keymap.set('n', 'm/', 'cc', { nowait = true })
vim.keymap.set('n', 'mm', 'ciw', { nowait = true, desc = "Change Inner Word" })
vim.keymap.set({ 'n', 'v' }, ';', 'g^', { nowait = true })
vim.keymap.set({ 'n', 'v' }, '/', 'g$', { nowait = true })

vim.keymap.set({ 'n', 'x' }, 'kk', 'gg', { nowait = true })
vim.keymap.set({ 'n', 'x' }, 'K', 'G', { nowait = true })

-- Enter modes
vim.keymap.set('n', 'E', 'O', { nowait = true }) -- Enter insert above
vim.keymap.set('n', 'A', 'o', { nowait = true }) -- Enter insert below

vim.keymap.set('i', '<C-j>', '<CR>', { desc = 'Insert newline', silent = true })
vim.keymap.set({ 'n', 'x' }, 'X', '<C-r>', { nowait = true }) -- Redo

vim.keymap.set('n', 'U', 'O<ESC>', { nowait = true, desc = "Blank Line Above" })
vim.keymap.set('n', 'O', 'o<ESC>', { nowait = true, desc = "Blank Line Below" })

-- Move text up or down
vim.keymap.set('x', 'A', "<CMD>m '<+1<CR>gv=gv", { nowait = true, desc = "Move Selection Down" })
vim.keymap.set('x', 'E', "<CMD>m '>-2<CR>gv=gv", { nowait = true, desc = "Move Selection Up" })

vim.keymap.set({ 'n', 'x' }, 'y', 'P', { nowait = true })               -- P will paste before cursor & over in x without yanking
vim.keymap.set('i', '<C-y>', '<C-o>P', { nowait = true, desc = "Paste Before" })
vim.keymap.set('x', 'l', 'ygv<Esc>', { nowait = true, desc = "Copy Selection" })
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

vim.keymap.set({ 'n' }, 'zz', 'zf', { nowait = true, silent = false })

-- Commands
vim.keymap.set({ 'x', 'n' }, '<leader>l', "\"+y", { nowait = true, desc = "Copy to Clipboard" })
vim.keymap.set({ 'x', 'n' }, '<leader>L', "\"+Y", { nowait = true, desc = "Copy Lines" })
vim.keymap.set({ 'x', 'n' }, '<leader>y', "\"+P", { nowait = true, desc = "Paste from Clipboard" })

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

vim.keymap.set('n', 'gsa', '<CMD>split<CR>', { nowait = true, desc = "Split Window" })
vim.keymap.set('n', 'go', '<C-w>W', { nowait = true, desc = "Previous Window" })
vim.keymap.set({ 'n' }, 'gko', '<CMD>only<CR>', { desc = "Close Other Windows" })
vim.keymap.set({ 'n' }, 'gks', '<CMD>close!<CR>', { desc = "Force Close Window" })
vim.keymap.set({ 'n' }, 'gkb', '<CMD>bd<CR>', { desc = "Delete Buffer" })

vim.keymap.set('n', 'gw', function() require("trouble").toggle("quickfix") end, { nowait = true, desc = "Toggle Quickfix" })

vim.keymap.set('n', '=', 'g;', { nowait = true }) -- Jump back to last change
vim.keymap.set('n', '{', 'g,', { nowait = true }) -- Jump recent change
vim.keymap.set({ 'n', 'v' }, '<Tab>', '==', { nowait = true, desc = "Reindent Lines" })
vim.keymap.set({ 'n' }, '<CR>', 'i<CR><ESC>', { desc = "Split Line" })

vim.keymap.set('n', '.', function()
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
end, { nowait = true, desc = "Go to Definition" })

vim.keymap.set('x', 'ol', function() vim.diagnostic.open_float(nil, { focus = false }) end, { nowait = true, desc = "Show Diagnostics" })
vim.keymap.set('n', 'ol', vim.lsp.buf.hover, { nowait = true, desc = "Show Hover" })
vim.keymap.set('n', 'od', function()
  vim.diagnostic.open_float({ bufnr = 0 })
end, { nowait = true, desc = "Show Diagnostics" })

-- Common
vim.keymap.set({ 'i', 'v', 'c', 't', 'o' }, '<C-o>', '<Esc>', { nowait = true, desc = "Cancel" })
vim.api.nvim_command(":tnoremap <ESC> <C-\\><C-n>")

-- windows:
vim.keymap.set('n', '<C-_>', '<Plug>(comment_toggle_linewise_current)j', { nowait = true, desc = "Toggle Line Comment" })
-- macos:
vim.keymap.set('n', '<C-/>', '<Plug>(comment_toggle_linewise_current)j', { nowait = true, desc = "Toggle Line Comment" })

vim.keymap.set('n', '<C-d>',
  function()
    vim.diagnostic.jump({
      count = 1,
      severity = {
        vim.diagnostic.severity.ERROR,
      },
      wrap = true
    })
  end, { nowait = true, desc = "Next Error" })

vim.keymap.set({ 'n' }, '<C-w>', '<CMD>qa!<CR>', { desc = "Quit Without Saving" })
vim.keymap.set('n', '<C-s>', '<CMD>w<CR>', { nowait = true, desc = "Save File" })
vim.keymap.set('i', '<C-s>', '<C-o>:w<CR>', { nowait = true, desc = "Save File" })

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
