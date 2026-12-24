local M = {}
local api = vim.api
local namespace = api.nvim_create_namespace("ForgeMarkdownCodeDiagnostics")

---@class ForgeEmbeddedMarkdownDocument
---@field buffer integer
---@field language string
---@field row table<integer, {column: integer, text: string, fence: table}>

---@class ForgeEmbeddedMarkdown
---@field buffer integer
---@field directory string
---@field document table<string, ForgeEmbeddedMarkdownDocument>
---@field tick integer
---@field closed boolean
---@field group integer
---@field client? integer

local function byte_rows(source)
  local start, row = { 0 }, 1
  for offset in source:gmatch("()\n") do
    row = row + 1
    start[row] = offset
  end
  return start
end

local function source_position(start, offset)
  local low, high = 1, #start
  while low < high do
    local middle = math.floor((low + high + 1) / 2)
    if start[middle] <= offset then low = middle else high = middle - 1 end
  end
  return low - 1, offset - start[low]
end

local function mapped_rows(result, source, anchor)
  local positions = {}
  for _, segment in ipairs(result.block.metadata.markdown_segment or {}) do
    local first, last = segment.display.start, segment.display["end"]
    local raw = segment.source
    if raw["end"] - raw.start == last.column - first.column then
      positions[first.row] = positions[first.row] or {}
      positions[first.row][first.column] = raw.start
    end
  end
  local start = byte_rows(source)
  local map = {}
  for _, fence in ipairs(result.code or {}) do
    local language = require("markdown_code").language(fence.language)
    if language ~= "" and language ~= "markdown" then
      local rows = map[language] or {}
      for _, code in ipairs(fence.row) do
        local by_column = positions[code.position.row]
        local offset = by_column and by_column[code.position.column]
        if offset and source:sub(offset + 1, offset + #code.text) == code.text then
          local row, column = source_position(start, offset)
          rows[anchor.start.row + row] = { column = column + (row == 0 and anchor.start.column or 0),
            text = code.text, fence = fence }
        end
      end
      if next(rows) ~= nil then map[language] = rows end
    end
  end
  return map
end

local function parent_position(document, position, encoding)
  local line = document.row[position.line]
  if not line then return end
  local byte = vim.str_byteindex(line.text, encoding, position.character, false)
  return { line = position.line, character = line.column + byte }, line.fence
end

local function parent_edit(document, edit, encoding)
  local function range(value)
    local first, fence = parent_position(document, value.start, encoding)
    local finish, last = parent_position(document, value["end"], encoding)
    if first and finish and fence == last then return { start = first, ["end"] = finish } end
  end
  if edit.range then
    local translated = range(edit.range)
    if translated then return { range = translated, newText = edit.newText } end
  elseif edit.insert and edit.replace then
    local insert, replace = range(edit.insert), range(edit.replace)
    if insert and replace then return { insert = insert, replace = replace, newText = edit.newText } end
  end
end

local function translate_suggestions(document, result, encoding)
  if not result then return nil end
  local items = {}
  for _, suggestion in ipairs(result.items or result) do
    local item = vim.deepcopy(suggestion)
    local had_edit = item.textEdit ~= nil
    if had_edit then item.textEdit = parent_edit(document, item.textEdit, encoding) end
    if not had_edit or item.textEdit then
      local edits = {}
      local valid = true
      for _, edit in ipairs(item.additionalTextEdits or {}) do
        local replacement = parent_edit(document, edit, encoding)
        if not replacement then valid = false break end
        edits[#edits + 1] = replacement
      end
      if valid then
        item.additionalTextEdits = #edits > 0 and edits or nil
        -- A command returned by the shadow server refers to its private document.
        item.command = nil
        items[#items + 1] = item
      end
    end
  end
  local response = { isIncomplete = result.isIncomplete or false, items = items }
  if result.itemDefaults then
    local defaults = vim.deepcopy(result.itemDefaults)
    if defaults.editRange then
      local edit_range = defaults.editRange
      local edit = parent_edit(document, edit_range.start and { range = edit_range } or edit_range, encoding)
      defaults.editRange = edit and (edit.range or { insert = edit.insert, replace = edit.replace }) or nil
    end
    response.itemDefaults = defaults
  end
  return response
end

local function active(owner, tick)
  return not owner.closed and api.nvim_buf_is_valid(owner.buffer)
    and api.nvim_buf_get_changedtick(owner.buffer) == tick and owner.tick == tick
end

local function diagnostics(owner)
  if not active(owner, owner.tick) then return end
  local result = {}
  for _, document in pairs(owner.document) do
    for _, diagnostic in ipairs(vim.diagnostic.get(document.buffer)) do
      local first = document.row[diagnostic.lnum]
      local last = document.row[diagnostic.end_lnum or diagnostic.lnum]
      if first and last and first.fence == last.fence then
        result[#result + 1] = {
          lnum = diagnostic.lnum, col = first.column + diagnostic.col,
          end_lnum = diagnostic.end_lnum or diagnostic.lnum,
          end_col = last.column + (diagnostic.end_col or diagnostic.col),
          message = diagnostic.message, severity = diagnostic.severity, source = diagnostic.source,
          code = diagnostic.code,
        }
      end
    end
  end
  vim.diagnostic.set(namespace, owner.buffer, result)
end

local function request_suggestions(owner, params, callback)
  local tick = owner.tick
  if not params or not params.position or not active(owner, tick) then callback(nil, nil) return end
  local position = params.position
  for _, document in pairs(owner.document) do
    local line = document.row[position.line]
    if line and position.character >= line.column and position.character <= line.column + #line.text then
      local server = vim.lsp.get_clients({ bufnr = document.buffer, method = "textDocument/completion" })[1]
      if not server then break end
      local encoding = server.offset_encoding or "utf-16"
      local request = {
        textDocument = { uri = vim.uri_from_bufnr(document.buffer) },
        position = { line = position.line,
          character = vim.str_utfindex(line.text, encoding, position.character - line.column, false) },
        context = params.context,
      }
      local ok = server:request("textDocument/completion", request, function(err, result)
        if err or not active(owner, tick) or owner.document[document.language] ~= document then
          callback(err, nil)
        else
          callback(nil, translate_suggestions(document, result, encoding))
        end
      end, document.buffer)
      if ok then return end
      break
    end
  end
  callback(nil, nil)
end

local function start_suggestion_client(owner)
  owner.client = vim.lsp.start({
    name = "forge-markdown-code",
    cmd = function()
      local count, closed = 0, false
      return {
        request = function(method, params, reply)
          count = count + 1
          vim.schedule(function()
            if method == "initialize" then
              reply(nil, { capabilities = { positionEncoding = "utf-8", completionProvider = {} } })
            elseif method == "textDocument/completion" then
              request_suggestions(owner, params, reply)
            else
              reply(nil, nil)
            end
          end)
          return true, count
        end,
        notify = function() return true end,
        is_closing = function() return closed end,
        terminate = function() closed = true end,
      }
    end,
  }, { bufnr = owner.buffer, reuse_client = function() return false end })
end

---Own language mirrors for host-mapped code in an editable Markdown field.
---@param buffer integer
---@param directory string
---@return ForgeEmbeddedMarkdown
function M.open(buffer, directory)
  local owner = { buffer = buffer, directory = directory, document = {}, tick = -1, closed = false }
  owner.group = api.nvim_create_augroup("ForgeEmbeddedMarkdown" .. buffer, { clear = true })
  return owner
end

---Replace the code mirrors from one preview of the active field.
---@param owner ForgeEmbeddedMarkdown
---@param tick integer
---@param source string
---@param anchor table
---@param result ForgeMarkdownPreview
function M.apply(owner, tick, source, anchor, result)
  if owner.closed or not api.nvim_buf_is_valid(owner.buffer)
    or api.nvim_buf_get_changedtick(owner.buffer) ~= tick then return end
  local map = mapped_rows(result, source, anchor)
  owner.tick = -1
  for language, document in pairs(owner.document) do
    if not map[language] then
      api.nvim_buf_delete(document.buffer, { force = true })
      owner.document[language] = nil
    end
  end
  for language, row in pairs(map) do
    if next(row) ~= nil then
      local document = owner.document[language]
      if not document then
        local mirror = api.nvim_create_buf(false, true)
        api.nvim_buf_set_name(mirror, vim.fs.joinpath(owner.directory,
          (".forge-issue-%d-code-%s"):format(owner.buffer, language)))
        vim.b[mirror].forge_native_document = true
        document = { buffer = mirror, language = language, row = {} }
        owner.document[language] = document
        api.nvim_create_autocmd("DiagnosticChanged", { group = owner.group, buffer = mirror,
          callback = function() diagnostics(owner) end,
        })
      end
      vim.diagnostic.reset(nil, document.buffer)
      document.row = row
      local lines = {}
      for index = 0, api.nvim_buf_line_count(owner.buffer) - 1 do
        lines[index + 1] = row[index] and row[index].text or ""
      end
      api.nvim_buf_set_lines(document.buffer, 0, -1, false, lines)
      if vim.bo[document.buffer].filetype ~= language then vim.bo[document.buffer].filetype = language end
    end
  end
  owner.tick = tick
  if next(owner.document) ~= nil and not owner.client then start_suggestion_client(owner) end
  diagnostics(owner)
end

---Invalidate diagnostics from older field text before requesting its new mapping.
---@param owner ForgeEmbeddedMarkdown
function M.invalidate(owner)
  owner.tick = -1
  if api.nvim_buf_is_valid(owner.buffer) then vim.diagnostic.reset(namespace, owner.buffer) end
end

---Release this issue's language documents.
---@param owner ForgeEmbeddedMarkdown
function M.close(owner)
  if owner.closed then return end
  owner.closed = true
  if owner.client then
    local client = vim.lsp.get_client_by_id(owner.client)
    if client then client:stop(true) end
  end
  for _, document in pairs(owner.document) do
    if api.nvim_buf_is_valid(document.buffer) then api.nvim_buf_delete(document.buffer, { force = true }) end
  end
  api.nvim_del_augroup_by_id(owner.group)
  M.invalidate(owner)
end

return M
