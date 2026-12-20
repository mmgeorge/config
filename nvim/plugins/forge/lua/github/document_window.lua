local M = {}

---@param state table
---@param window integer
---@param background? boolean Open the ready document in a new tab without entering it.
function M.mount(state, window, background)
  local document_buffer = state.replica.buffer
  if background then
    local tab = vim.api.nvim_open_tabpage(document_buffer, false, { after = #vim.api.nvim_list_tabpages() })
    state.created_tab = tab
    state.window = vim.api.nvim_tabpage_get_win(tab)
    vim.wo[state.window].winfixbuf = false
    return
  end
  if vim.api.nvim_win_get_buf(window) ~= document_buffer then
    local created_tab
    if vim.wo[window].winfixbuf then
      if state.created_tab and vim.api.nvim_win_is_valid(state.window)
        and vim.api.nvim_win_get_tabpage(state.window) == state.created_tab
        and vim.api.nvim_win_get_buf(state.window) == document_buffer then
        vim.api.nvim_set_current_win(state.window)
        return
      end
      window = vim.api.nvim_win_call(window, function()
        vim.cmd.tabnew()
        return vim.api.nvim_get_current_win()
      end)
      vim.api.nvim_set_current_win(window)
      vim.wo[window].winfixbuf = false
      created_tab = vim.api.nvim_win_get_tabpage(window)
    end
    state.origin = vim.api.nvim_win_get_buf(window)
    state.created_tab = created_tab
    state.window = window
    vim.api.nvim_win_set_buf(window, document_buffer)
  else
    state.window = window
  end
end

---@param state table
---@param window? integer
function M.unmount(state, window)
  require("github.sidebar").close(state)
  window = window or state.window
  local tab = state.created_tab
  if window == state.window then state.created_tab = nil end
  if state.unloading or not vim.api.nvim_win_is_valid(window)
    or vim.api.nvim_win_get_buf(window) ~= state.replica.buffer then return end
  if window == state.window and tab == vim.api.nvim_win_get_tabpage(window) and #vim.api.nvim_tabpage_list_wins(tab) == 1
    and #vim.api.nvim_list_tabpages() > 1 then
    vim.api.nvim_win_close(window, true)
  elseif vim.api.nvim_buf_is_valid(state.origin) then
    vim.api.nvim_win_set_buf(window, state.origin)
  end
end

return M
