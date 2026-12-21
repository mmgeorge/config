vim.g._ts_force_sync_parsing = true

-- "yes" means overwrite the file in place (preserves inode)
-- "auto", the default can have issues with some file watcher
-- implementations
vim.opt.backupcopy = "yes"

vim.o.expandtab = true;
vim.o.cindent = false
vim.o.autoindent = false
vim.o.smartindent = true
vim.o.tabstop = 2
vim.o.shiftwidth = 2
vim.o.timeoutlen = 1500
vim.o.ttimeoutlen = 0
vim.o.guicursor = ""
vim.o.number = true
vim.o.laststatus = 3
vim.o.showtabline = 2
vim.opt.statuscolumn = "%l %=%s" -- %= means right align
vim.opt.signcolumn = 'yes'
vim.o.scrolloff = 0
vim.o.swapfile = false
vim.o.backup = false
vim.o.writebackup = false
vim.o.splitbelow = true
vim.opt.spell = false
vim.opt.spelllang = { "en_us" }
vim.opt.spelloptions = "camel"
vim.opt.ignorecase = true
vim.opt.smartcase = true
vim.opt.numberwidth = 1

vim.opt.foldcolumn = '1' -- '0' is not bad
vim.opt.foldlevel = 99   -- Using ufo provider need a large value, feel free to decrease the value
vim.opt.foldlevelstart = 99
vim.opt.foldmethod = "expr"
vim.opt.foldexpr = "v:lua.vim.treesitter.foldexpr()"
vim.opt.foldenable = true
vim.opt.foldopen:remove("hor")

vim.cmd('set mps +=<:>')           -- Add <> to matchpairs (% command)

vim.g.rust_recommended_style = '0' -- Otherwise will override indentation settings

local function rustfmt_indent_settings(bufnr)
  local bufname = vim.api.nvim_buf_get_name(bufnr)
  if bufname == "" then
    return { tab_spaces = 4, hard_tabs = false }
  end

  local rustfmt_path = vim.fs.find({ "rustfmt.toml", ".rustfmt.toml" }, {
    upward = true,
    path = vim.fs.dirname(bufname),
  })[1]

  if not rustfmt_path then
    return { tab_spaces = 4, hard_tabs = false }
  end

  local tab_spaces
  local hard_tabs
  for _, line in ipairs(vim.fn.readfile(rustfmt_path)) do
    if not tab_spaces then
      tab_spaces = tonumber(line:match("^%s*tab_spaces%s*=%s*(%d+)"))
    end
    if hard_tabs == nil then
      local raw = line:match("^%s*hard_tabs%s*=%s*([%a]+)")
      if raw ~= nil then
        hard_tabs = raw == "true"
      end
    end
    if tab_spaces and hard_tabs ~= nil then
      break
    end
  end

  return {
    tab_spaces = tab_spaces or 4,
    hard_tabs = hard_tabs or false,
  }
end

vim.api.nvim_create_autocmd("FileType", {
  pattern = "rust",
  callback = function(args)
    local settings = rustfmt_indent_settings(args.buf)
    vim.bo[args.buf].shiftwidth = settings.tab_spaces
    vim.bo[args.buf].tabstop = settings.tab_spaces
    vim.bo[args.buf].softtabstop = settings.tab_spaces
    vim.bo[args.buf].expandtab = not settings.hard_tabs
  end,
})

vim.api.nvim_create_autocmd({ "FileType", "BufWinEnter" }, {
  group = vim.api.nvim_create_augroup("MarkdownWrap", { clear = true }),
  pattern = "*",
  callback = function(args)
    if vim.bo[args.buf].filetype == "markdown" then
      local window = vim.api.nvim_get_current_win()
      if vim.api.nvim_win_get_buf(window) == args.buf then
        vim.wo[window].wrap = true
        vim.wo[window].linebreak = true
      end
    end
  end,
})

-- Slang support
vim.filetype.add({
  extension = {
    slang = "slang",
  },
})

function is_special()
  return vim.bo.buftype ~= '' or vim.bo.filetype == 'oil'
end

vim.api.nvim_create_autocmd({ 'BufRead', 'BufNewFile' }, {
  pattern = '*',
  callback = function()
    if not is_special() and vim.bo.modifiable then
      -- r = Continue comment o~n enter
      -- o = Continue comment on o
      vim.bo.formatoptions = 'roj'
      vim.bo.fileformat = 'unix'
    end
  end
})

vim.api.nvim_create_autocmd({ 'BufEnter' }, {
  pattern = '*',
  callback = function()
    if not is_special() and vim.bo.modifiable then
      -- r = Continue comment on enter
      -- o = Continue comment on o
      vim.bo.formatoptions = 'roj'
      vim.bo.fileformat = 'unix'
    end
  end
})

vim.api.nvim_create_autocmd({ 'FocusGained', 'CursorHold' }, {
  pattern = '*',
  callback = function()
    if vim.bo.modifiable then
      vim.cmd('checktime')
    end
  end
})

vim.api.nvim_create_autocmd("FileType", {
  pattern = "slang",
  callback = function()
    vim.bo.commentstring = "// %s"
  end
})

vim.api.nvim_create_autocmd({ 'VimLeavePre' }, {
    group = vim.api.nvim_create_augroup('KillShada', { clear = true }),
    pattern = { '*' },
    callback = function()
        local status = 0
        for _, f in ipairs(vim.fn.globpath(vim.fn.stdpath('data') .. '/shada', '*tmp*', false, true)) do
            if vim.tbl_isempty(vim.fn.readfile(f)) then
                status = status + vim.fn.delete(f)
            end
        end
        if status ~= 0 then
            vim.notify('Could not delete empty temporary ShaDa files.', vim.log.levels.ERROR)
            vim.fn.getchar()
        end
    end,
    desc = "Delete empty temp ShaDa files"
})

-- Set working directory on bufenter to the git root of that file.
