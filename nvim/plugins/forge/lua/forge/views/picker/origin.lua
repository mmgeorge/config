local M = {}

---@type { origin: ForgePopupOrigin, prompt?: integer }?
local active

---Get the origin and prompt of the current picker presentation.
---@return ForgePopupOrigin?, integer?
function M.current()
  if active then return active.origin, active.prompt end
end

---Run a presentation with the origin restored when the picker closes.
---@param origin ForgePopupOrigin
---@param present fun()
---@param prompt? integer
function M.present_from(origin, present, prompt)
  local previous = active
  active = { origin = origin, prompt = prompt }
  local presented, failure = pcall(present)
  active = previous
  if not presented then error(failure, 0) end
end

---Retain the prompt window and mode while presenting a picker.
---@param buffer integer
---@param present fun()
function M.present_from_prompt(buffer, present)
  M.present_from({
    win = vim.fn.bufwinid(buffer),
    mode = vim.api.nvim_get_current_buf() == buffer and vim.fn.mode(1) or "n",
  }, present, buffer)
end

return M
