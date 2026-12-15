---Repository-scoped Blink completion for structured GitHub header values.
local rpc = require("forge.rpc")
local editor = require("github.field_editor")
local M = {}
local supported = { status = true, labels = true, milestone = true, base = true }

---Find the token at the cursor without splitting quoted label names.
local function token(line, column, field)
  if field ~= "labels" then return 0, #line end
  local first, last, quoted = 0, #line, false
  for index = 1, #line do
    local char = line:sub(index, index)
    if char == '"' then quoted = not quoted end
    if char == "," and not quoted then
      if index > column then last = index - 1 break end
      first = index
    end
  end
  while first < column and line:sub(first + 1, first + 1) == " " do first = first + 1 end
  return first, last
end

local function choices(document, field, callback)
  if field == "status" then
    callback(document.mode and { "Open", "Draft", "Closed" } or { "Open", "Closed" })
    return
  end
  if not document.repository then callback({}) return end
  local cache = document.field_choices or {}
  document.field_choices = cache
  local entry = cache[field]
  if entry then
    if entry.values then callback(entry.values)
    else table.insert(entry.waiters, callback) end
    return
  end
  entry = { waiters = { callback } }
  cache[field] = entry
  rpc.github.issue_document({ operation = "choices", repository = document.repository, field = field },
    function(values, failure)
      if failure or type(values) ~= "table" then
        cache[field] = nil
        if document.active then document.notice(failure or "Missing GitHub field choices") end
        values = {}
      else entry.values = values end
      for _, waiter in ipairs(entry.waiters) do waiter(values) end
      entry.waiters = nil
    end)
end

---@return table
function M.new() return setmetatable({}, { __index = M }) end

---@return boolean
function M:enabled()
  local _, field = editor.focus()
  return supported[field] == true
end

---@return string[]
function M:get_trigger_characters() return { ",", " " } end

---@param context {bufnr: integer}
---@param callback fun(result: table)
function M:get_completions(context, callback)
  local document, field = editor.focus()
  if not document or not supported[field] then callback({ items = {} }) return end
  local window, tick = vim.api.nvim_get_current_win(), vim.b.changedtick
  local cursor, line = vim.api.nvim_win_get_cursor(window), vim.api.nvim_get_current_line()
  local first, last = token(line, cursor[2], field)
  local function valid()
    local active, current = editor.focus()
    return active == document and current == field and document.active
      and vim.api.nvim_get_current_win() == window and vim.api.nvim_get_current_buf() == context.bufnr
      and vim.b.changedtick == tick and vim.deep_equal(cursor, vim.api.nvim_win_get_cursor(window))
  end
  choices(document, field, function(values)
    local items = {}
    if valid() then
      for _, value in ipairs(values) do
        local text = value
        if field == "labels" and (text:find('[,"]') or vim.trim(text) ~= text) then
          text = '"' .. text:gsub('"', '""') .. '"'
        end
        items[#items + 1] = { label = value, detail = field, kind = vim.lsp.protocol.CompletionItemKind.Value,
          data = { field = field, tick = tick, window = window, cursor = cursor, buffer = context.bufnr },
          textEdit = { newText = text, range = {
            start = { line = cursor[1] - 1, character = first },
            ["end"] = { line = cursor[1] - 1, character = last },
          } } }
      end
    end
    callback({ items = items, is_incomplete_forward = true, is_incomplete_backward = true })
  end)
end

---@param context {bufnr: integer}
---@param item table
---@param callback function
---@param default_implementation function
function M:execute(context, item, callback, default_implementation)
  local _, field = editor.focus()
  if item.data.buffer == context.bufnr and vim.deep_equal(item.data.cursor, vim.api.nvim_win_get_cursor(0))
    and field == item.data.field and item.data.tick == vim.b.changedtick
    and item.data.window == vim.api.nvim_get_current_win() and context.bufnr == vim.api.nvim_get_current_buf() then
    default_implementation()
  end
  callback()
end

return M
