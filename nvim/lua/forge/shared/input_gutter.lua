local M = {}

local presentation = {
  number = false,
  relativenumber = false,
  signcolumn = "no",
  foldcolumn = "2",
}
local function statuscolumn(group_name)
  return "%#" .. group_name .. "#%{v:lnum == 1 && v:virtnum == 0 ? '❯ ' : '  '}%*"
end
local input_state = {}
local group

local function release(state, window)
  local previous = state.window[window]
  if previous and vim.api.nvim_win_is_valid(window) then
    for option, value in pairs(previous) do
      local applied = option == "statuscolumn" and state.statuscolumn or presentation[option]
      if vim.wo[window][option] == applied then vim.wo[window][0][option] = value end
    end
  end
  state.window[window] = nil
end

local function attach(state, window)
  if state.window[window] then return end
  local previous = {}
  for option, value in pairs(presentation) do
    local current = vim.wo[window][option]
    previous[option] = current
    if current == value and state.baseline then previous[option] = state.baseline[option] end
    vim.wo[window][0][option] = value
  end
  local current = vim.wo[window].statuscolumn
  previous.statuscolumn = current == state.statuscolumn and state.baseline and state.baseline.statuscolumn or current
  vim.wo[window][0].statuscolumn = state.statuscolumn
  state.baseline = state.baseline or previous
  state.window[window] = previous
end

---@param window integer
---@param highlight? string Highlight for the prompt glyph. Defaults to the Harness prompt.
function M.apply(window, highlight)
  if window == 0 then window = vim.api.nvim_get_current_win() end
  local buffer = vim.api.nvim_win_get_buf(window)
  local column = statuscolumn(highlight or "ForgeHarnessPrompt")
  local state = input_state[buffer]
  if not state then
    state = { window = {}, statuscolumn = column }
    input_state[buffer] = state
  elseif state.statuscolumn ~= column then
    state.statuscolumn = column
    for displayed in pairs(state.window) do
      if vim.api.nvim_win_is_valid(displayed) and vim.api.nvim_win_get_buf(displayed) == buffer then
        vim.wo[displayed][0].statuscolumn = column
      end
    end
  end
  if not group then
    group = vim.api.nvim_create_augroup("ForgeInputGutter", { clear = true })
    vim.api.nvim_create_autocmd({ "BufEnter", "BufWinEnter", "WinEnter" }, {
      group = group, callback = function()
        for input_buffer, owner in pairs(input_state) do
          for displayed in pairs(owner.window) do
            if not vim.api.nvim_win_is_valid(displayed)
              or vim.api.nvim_win_get_buf(displayed) ~= input_buffer then release(owner, displayed) end
          end
        end
        for input_buffer, owner in pairs(input_state) do
          for _, displayed in ipairs(vim.fn.win_findbuf(input_buffer)) do attach(owner, displayed) end
        end
      end,
    })
    vim.api.nvim_create_autocmd("BufWinLeave", {
      group = group, callback = function(event)
        local owner = input_state[event.buf]
        if owner then release(owner, vim.api.nvim_get_current_win()) end
      end,
    })
    vim.api.nvim_create_autocmd("WinClosed", {
      group = group, callback = function(event)
        for _, owner in pairs(input_state) do owner.window[tonumber(event.match)] = nil end
      end,
    })
    vim.api.nvim_create_autocmd("BufWipeout", {
      group = group, callback = function(event)
        local owner = input_state[event.buf]
        if not owner then return end
        for displayed in pairs(owner.window) do release(owner, displayed) end
        input_state[event.buf] = nil
      end,
    })
  end
  attach(state, window)
end

return M
