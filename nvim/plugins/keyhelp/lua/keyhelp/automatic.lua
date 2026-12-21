local api = vim.api
local mappings = require("keyhelp.mappings")
local window = require("keyhelp.window")
local M = {}
local current

local function read_key(exact)
  if not exact or not vim.o.timeout then return vim.fn.getcharstr() end
  -- A complete mapping can also start a chord. Keep its normal timeout.
  local key = vim.fn.getcharstr(0)
  if key == "" then
    vim.wait(vim.o.timeoutlen, function()
      key = vim.fn.getcharstr(0)
      return key ~= ""
    end, 10)
  end
  return key
end

local function show(query)
  local opts = query.opts
  window.close(query.preview)
  opts.path = query.sequence:sub(query.skip + 1)
  query.preview = window.open(opts)
  vim.cmd.redraw()
end

local function stop_timer(query)
  if query.pending and not query.pending:is_closing() then query.pending:close() end
  query.pending = nil
end

local function advance(query, delay)
  local maps, history = query.opts.maps, {}
  while next(mappings.children(maps, query.sequence)) do
    local exact = maps[query.sequence]
    if exact and exact.nowait and exact.local_map then break end
    if query.preview or delay == 0 then
      show(query)
    else
      local timer
      timer = vim.defer_fn(function()
        if query.pending == timer then show(query) end
      end, delay)
      query.pending = timer
    end
    local key = read_key(exact)
    stop_timer(query)
    if key == vim.keycode("<Esc>") or key == vim.keycode("<C-c>") then return end
    if key == "" or (key == "\r" and exact and not maps[query.sequence .. key]) then
      -- Terminate native mapping resolution without waiting a second timeout.
      return query.sequence .. vim.keycode("<Ignore>")
    end
    if key == vim.keycode("<BS>") then
      query.sequence = table.remove(history)
      if not query.sequence then return end
    elseif key == vim.keycode("<F2>") and not maps[query.sequence .. key] then
      query.opts.shift = not query.opts.shift
      if not query.preview then show(query) end
    else
      history[#history+1] = query.sequence
      query.sequence = query.sequence .. key
    end
  end
  return query.sequence
end

local function dispatch(config, buf, mode, root)
  local count = vim.v.count > 0 and tostring(vim.v.count) or ""
  local opts = config.context(mode)
  opts.auto = true
  if root == vim.keycode("<Leader>") then opts.layer = "Leader"
  elseif root == vim.keycode("<LocalLeader>") then opts.layer = "Local" end
  local query = { opts = opts, sequence = root, skip = opts.layer and #root or 0 }
  local ok, sequence = pcall(advance, query, config.delay)
  stop_timer(query)
  window.close(query.preview)
  if not ok then error(sequence) end
  if sequence and api.nvim_get_current_buf() == buf then
    api.nvim_feedkeys(count .. sequence, "mi", false)
  end
end

local function install(config, buf, mode, root)
  local lhs = vim.fn.keytrans(root)
  local function query()
    -- Replay through Neovim so lazy mappings and operators keep their behavior.
    vim.keymap.del(mode, lhs, { buffer = buf })
    config.busy = true
    local ok, err = pcall(dispatch, config, buf, mode, root)
    vim.schedule(function()
      config.busy = false
      if current ~= config or not api.nvim_buf_is_loaded(buf) then return end
      local local_map = api.nvim_buf_call(buf, function() return vim.fn.maparg(lhs, mode, false, true).buffer end)
      if local_map ~= 1 then install(config, buf, mode, root) end
    end)
    if not ok then error(err) end
  end
  vim.keymap.set(mode, lhs, mappings.trigger(query, root),
    { buffer = buf, nowait = true, silent = true, desc = "Show prefix keys" })
end

local function discover(buf, mode, excluded)
  local roots = {}
  for _, entry in pairs(mappings.collect(buf, mode)) do
    local root = mappings.first_key(entry.lhs)
    if #root < #entry.lhs and not excluded[root] then roots[root] = true end
  end
  return roots
end

local function refresh_mode(config, buf, mode)
  local roots = config and discover(buf, mode, config.excluded) or {}
  for _, map in ipairs(api.nvim_buf_get_keymap(buf, mode)) do
    local root = mappings.trigger_key(map.callback)
    if root and not roots[root] then vim.keymap.del(mode, map.lhs, { buffer = buf }) end
    -- Never replace a buffer-local action, even if it has longer descendants.
    roots[root or vim.keycode(map.lhs)] = nil
  end
  for root in pairs(roots) do install(config, buf, mode, root) end
end

local function attach(config, buf)
  if current ~= config or config.busy or not api.nvim_buf_is_loaded(buf) then return end
  if vim.bo[buf].filetype == "Keyhelp" or vim.bo[buf].buftype == "terminal" then return end
  for _, mode in ipairs(config.modes) do refresh_mode(config, buf, mode) end
end

function M.setup(opts, context)
  local group = api.nvim_create_augroup("Keyhelp", { clear = true })
  if current then
    for _, buf in ipairs(api.nvim_list_bufs()) do
      if api.nvim_buf_is_loaded(buf) then
        for _, mode in ipairs(current.modes) do refresh_mode(nil, buf, mode) end
      end
    end
  end
  current = nil
  if opts.enabled == false then return end
  -- Ctrl-C interrupts getcharstr before a second Ctrl-C can complete a chord.
  local excluded = { [vim.keycode("<C-c>")] = true }
  local config = { context = context, modes = opts.modes or { "n", "x" }, delay = opts.delay or 500, excluded = excluded }
  for _, key in ipairs(opts.exclude or {}) do config.excluded[vim.keycode(key)] = true end
  current = config
  api.nvim_create_autocmd({ "BufEnter", "FileType", "LspAttach" }, { group = group, callback = function(event)
    vim.schedule(function() attach(config, event.buf) end)
  end })
  attach(config, api.nvim_get_current_buf())
end

return M
