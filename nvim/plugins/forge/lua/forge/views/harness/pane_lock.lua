local M = {}

local locks_by_view = {}
local protected_command = {
  close = true, only = true, bdelete = true, bwipeout = true, bunload = true,
  quit = true, wq = true, exit = true, tabonly = true,
}

local function blocked(command)
  local ok, parsed = pcall(vim.api.nvim_parse_cmd, command, {})
  return ok and protected_command[parsed.cmd] == true
end

local function notice()
  vim.api.nvim_echo({ { "Harness panes are locked. Use :tabclose to close the Harness tab.", "WarningMsg" } }, false, {})
end

---@param state ForgeHarnessViewState
function M.release(state)
  local locks = locks_by_view[state]
  if not locks then return end
  locks_by_view[state] = nil
  vim.api.nvim_del_augroup_by_id(locks.group)
  for window, previous in pairs(locks.window) do
    if vim.api.nvim_win_is_valid(window) then vim.wo[window].winfixbuf = previous end
  end
  for buffer, mappings in pairs(locks.mapping) do
    if vim.api.nvim_buf_is_valid(buffer) then
      vim.api.nvim_buf_call(buffer, function()
        for key, previous in pairs(mappings) do
          pcall(vim.keymap.del, "n", key, { buffer = buffer })
          if previous.buffer == 1 then vim.fn.mapset("n", false, previous) end
        end
      end)
    end
  end
end

---Release the view's locks and transcript while retaining the session buffers.
---@param state ForgeHarnessViewState
---@return boolean closed
---@return string? failure
function M.detach(state)
  M.release(state)
  local transcript_view = state.transcript_view
  if not transcript_view then return true end
  local ok, closed = pcall(transcript_view.close, { preserve_buffer = true })
  if not ok then return false, tostring(closed) end
  if not closed then return false end
  if state.transcript_view == transcript_view then state.transcript_view = nil end
  return true
end

---@param state ForgeHarnessViewState
function M.attach(state)
  if locks_by_view[state] then return end
  local locks = { window = {}, mapping = {} }
  locks.group = vim.api.nvim_create_augroup("ForgeHarnessPaneLocks" .. state.transcript_buf, { clear = true })
  locks_by_view[state] = locks
  local keys = vim.deepcopy(require("forge.shared.keymaps").controls.protected_quit)
  for _, mapping in ipairs(vim.api.nvim_get_keymap("n")) do
    local command = (mapping.rhs or ""):match("^<[Cc][Mm][Dd]>(.-)<[Cc][Rr]>$")
    if command and blocked(command) then keys[#keys + 1] = mapping.lhs end
  end
  for _, window in ipairs({ state.transcript_win, state.composer_win }) do
    if window and vim.api.nvim_win_is_valid(window) then
      locks.window[window] = vim.wo[window].winfixbuf
      vim.wo[window].winfixbuf = true
    end
  end
  for _, buffer in ipairs({ state.transcript_buf, state.composer_buf }) do
    locks.mapping[buffer] = {}
    for _, key in ipairs(keys) do
      if locks.mapping[buffer][key] == nil then
        vim.api.nvim_buf_call(buffer, function()
          locks.mapping[buffer][key] = vim.fn.maparg(key, "n", false, true)
        end)
      end
      vim.keymap.set("n", key, notice, { buffer = buffer, silent = true, desc = "Keep Harness panes open" })
    end
    vim.api.nvim_create_autocmd({ "BufUnload", "BufWipeout" }, {
      group = locks.group, buffer = buffer,
      callback = function()
        if locks.exiting then return end
        error("Harness buffer is locked. Use :tabclose to close the Harness tab.", 0)
      end,
    })
  end
  vim.api.nvim_create_autocmd("CmdlineLeave", {
    group = locks.group,
    callback = function()
      if vim.fn.getcmdtype() ~= ":" or vim.v.event.abort then return end
      local window = state.transcript_win
      if not window or not vim.api.nvim_win_is_valid(window)
        or vim.api.nvim_get_current_tabpage() ~= vim.api.nvim_win_get_tabpage(window) then return end
      if blocked(vim.fn.getcmdline()) then
        vim.cmd("let v:event.abort = v:true")
        vim.schedule(notice)
      end
    end,
  })
  vim.api.nvim_create_autocmd("ExitPre", {
    group = locks.group,
    callback = function()
      locks.exiting = true
      vim.schedule(function()
        if locks_by_view[state] == locks then locks.exiting = false end
      end)
    end,
  })
  vim.api.nvim_create_autocmd("VimLeavePre", {
    group = locks.group, callback = function() M.release(state) end,
  })
  -- Neovim's :windo, :bufdo, and related commands split a 'winfixbuf' window whose previous window
  -- is also pinned, and leave the duplicate pane focused. Netrw runs :windo from a non-nested VimEnter
  -- handler, which suppresses WinNew, so opening Harness from a startup command otherwise leaves a
  -- second composer window current. SafeState runs after every command and handler returns, when
  -- :new or :split {file} has already replaced the copied buffer, so only Harness duplicates remain.
  vim.api.nvim_create_autocmd("SafeState", {
    group = locks.group,
    callback = function() M.close_duplicate_panes(state) end,
  })
  vim.api.nvim_create_autocmd("WinClosed", {
    group = locks.group,
    callback = function()
      vim.schedule(function()
        if locks_by_view[state] ~= locks then return end
        for window in pairs(locks.window) do
          if vim.api.nvim_win_is_valid(window) then return end
        end
        local _, failure = M.detach(state)
        if failure then vim.notify(failure, vim.log.levels.ERROR, { title = "ForgeHarness" }) end
      end)
    end,
  })
end

---Close splits in the Harness tab that display a pane buffer without being that pane, and return
---focus from a closed split to the pane whose buffer it displayed.
---@param state ForgeHarnessViewState
function M.close_duplicate_panes(state)
  local locks = locks_by_view[state]
  local transcript_win = state.transcript_win
  if not locks or not transcript_win or not vim.api.nvim_win_is_valid(transcript_win) then return end
  for _, window in ipairs(vim.api.nvim_tabpage_list_wins(vim.api.nvim_win_get_tabpage(transcript_win))) do
    local displayed = vim.api.nvim_win_get_buf(window)
    local pane = (displayed == state.composer_buf and state.composer_win)
      or (displayed == state.transcript_buf and state.transcript_win) or nil
    if pane and pane ~= window and locks.window[window] == nil
      and vim.api.nvim_win_get_config(window).relative == "" then
      local focused = vim.api.nvim_get_current_win() == window
      local closed, failure = pcall(vim.api.nvim_win_close, window, true)
      if not closed then
        vim.notify("Harness could not close a duplicate split of its pane: " .. tostring(failure), vim.log.levels.ERROR)
      elseif focused and vim.api.nvim_win_is_valid(pane) then
        vim.api.nvim_set_current_win(pane)
      end
    end
  end
end

---@param window integer
---@param buffer integer
function M.set_buffer(window, buffer)
  local pinned = vim.wo[window].winfixbuf
  vim.wo[window].winfixbuf = false
  local ok, failure = pcall(vim.api.nvim_win_set_buf, window, buffer)
  if vim.api.nvim_win_is_valid(window) then vim.wo[window].winfixbuf = pinned end
  if not ok then error(failure, 0) end
end

return M
