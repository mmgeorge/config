--- Loaded-buffer lookup and filetype resolution.
local M = {}

---@param filename string
---@return number?
local function loaded_file_buffer(filename)
  local buf = vim.fn.bufnr(filename)
  if buf == -1 or not vim.api.nvim_buf_is_loaded(buf) then return nil end
  return buf
end
---@param filename string
---@param contents? string[]
---@return string
local function detect_filetype(filename, contents)
  local args = {
    filename = filename,
  }
  local buf = loaded_file_buffer(filename)
  if buf then args.buf = buf end
  if contents then
    args.contents = contents
  end
  return vim.filetype.match(args) or ""
end

M.loaded_file_buffer = loaded_file_buffer
M.detect_filetype = detect_filetype

return M
