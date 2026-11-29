local M = {}

local function escape(text)
  return (text:gsub("[&<>\"]", { ["&"] = "&amp;", ["<"] = "&lt;", [">"] = "&gt;", ['"'] = "&quot;" }))
end

--- Open a local copy of the diagram in the default browser. The page fits the window by default.
---@param title string Flow heading as authored
---@param png string Rendered diagram bytes
---@return string? error Export or launch error
function M.open(title, png)
  title = escape(title)
  local path = vim.fn.tempname() .. ".html"
  local page = {
    '<!doctype html><html lang="en"><head><meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    '<title>' .. title .. '</title>',
    '<style>',
    ':root { color-scheme: dark; background: #000; color: #eee; font: 16px system-ui, sans-serif }',
    'body { margin: 1.25rem }',
    'h1 { font-size: 1.25rem; margin: 0 0 .75rem }',
    'img { display: block; margin: 1rem 0; max-width: 100%; height: auto }',
    '#natural:checked ~ img { max-width: none }',
    '</style></head><body>',
    '<h1>' .. title .. '</h1>',
    '<input type="checkbox" id="natural"> <label for="natural">Actual size</label>',
    '<img alt="' .. title .. '" src="data:image/png;base64,' .. vim.base64.encode(png) .. '">',
    '</body></html>',
  }
  local ok, result = pcall(vim.fn.writefile, page, path)
  if not ok or result ~= 0 then return "Could not write the flow diagram preview" end
  local _, failure = vim.ui.open(vim.uri_from_fname(path))
  return failure
end

return M
