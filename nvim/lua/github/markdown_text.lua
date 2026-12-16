local M = {}

---Get the logical Markdown text shown in a Neovim buffer.
---@param text string
---@return string
function M.display(text)
  return (text:gsub("\r\n", "\n"))
end

---Preserve unchanged drafts byte-for-byte and keep a uniform CRLF style on edit.
---@param previous string
---@param text string
---@return string
function M.authored(previous, text)
  if not previous:find("\r\n", 1, true) then return text end
  local display = M.display(previous)
  if text == display then return previous end
  if not previous:gsub("\r\n", ""):find("\n", 1, true) then
    return (M.display(text):gsub("\n", "\r\n"))
  end
  return text
end

return M
