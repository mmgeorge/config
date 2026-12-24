local rpc = require("forge.rpc")
--- Draws an editable Markdown description as rendered text, the way
--- render-markdown.nvim does, while the buffer keeps the authored source.
---
--- The host computes rendered-mode marks for the description source through
--- `markdown.source_style`. This module draws them with a decoration provider,
--- one row at a time, and only on rows whose current text still equals the
--- styled text. An edited row therefore shows its source until the restyle for
--- the new text arrives, and an unchanged row stays rendered. With
--- `reveal_cursor`, the row under each window's cursor, and the selected rows in
--- Visual mode, always show their source.
local M = {}

local decorations = require("forge.decorations")

local notifications = require("forge.infra.notifications")

---Namespace of the ephemeral description marks.
local namespace = vim.api.nvim_create_namespace("ForgeDescriptionMarkdown")

---Active attachments by buffer. The decoration provider registered below draws
---`M.marks` for the attachment of the drawn buffer as ephemeral extmarks.
---@type table<integer, ForgeDescriptionMarkdown>
local attachments = {}

---Metadata lists of a style reply that hold rendered-mode marks.
local RENDER_MARK_KINDS = { "source_highlight", "conceal", "source_overlay" }

---@class ForgeDescriptionSurface
---@field buffer integer Buffer that holds the description.
---@field region string Editable region identity of the description, such as `"body"`.
---@field id string Host-visible identity of the styled source.
---@field reveal_cursor boolean Show source on the cursor row; the owner's windows use `conceallevel=2` and an empty `concealcursor`.

---@class ForgeDescriptionMarkdownOptions: ForgeDescriptionSurface
---@field editable table Editable state from `forge.editable` that owns the region anchors.

---@class ForgeDescriptionMarkdownStyle
---@field rows string[] Source rows the marks were computed for.
---@field row_marks table<integer, table> Source-row index to its `source_highlight`, `conceal`, and `source_overlay` entries.

---@class ForgeDescriptionMarkdown
---@field options ForgeDescriptionSurface|ForgeDescriptionMarkdownOptions
---@field anchor fun():ForgeEditableAnchor?
---@field active boolean False after detach.
---@field group integer Autocommand group that watches the buffer.
---@field generation integer Latest requested generation.
---@field requested string? Source of the latest request.
---@field style ForgeDescriptionMarkdownStyle? Latest adopted style.

---@class ForgeDescriptionSource
---@field text string Current region text with rows joined by `\n`.
---@field first_row integer Zero-based buffer row of the region's first row.

---@param handle ForgeDescriptionMarkdown
---@return {start: {row: integer, column: integer}, finish: {row: integer, column: integer}}?
local function region_anchor(handle)
  local anchor = handle.anchor()
  if not anchor or anchor.start.column ~= 0 or not vim.api.nvim_buf_is_valid(handle.options.buffer) then return nil end
  return anchor
end

---Report whether this window shows the row as source: its cursor row, or a
---Visual selection in the current window.
---@param window integer
---@param row integer
---@return boolean
local function revealed_row(window, row)
  if not vim.api.nvim_win_is_valid(window) then return false end
  local cursor = vim.api.nvim_win_get_cursor(window)[1] - 1
  if cursor == row then return true end
  if window ~= vim.api.nvim_get_current_win() then return false end
  local mode = vim.api.nvim_get_mode().mode:sub(1, 1)
  if mode ~= "v" and mode ~= "V" and mode ~= "\22" then return false end
  local anchor = vim.fn.line("v") - 1
  return row >= math.min(anchor, cursor) and row <= math.max(anchor, cursor)
end

---Redraw the description rows in every window that shows the buffer.
---@param handle ForgeDescriptionMarkdown
local function redraw(handle)
  local buffer = handle.options.buffer
  if not vim.api.nvim_buf_is_valid(buffer) then return end
  local anchor = region_anchor(handle)
  for _, window in ipairs(vim.fn.win_findbuf(buffer)) do
    if anchor then
      vim.api.nvim__redraw({ win = window, range = { anchor.start.row, anchor.finish.row + 1 }, valid = false })
    else
      vim.api.nvim__redraw({ win = window, valid = false })
    end
  end
end

---@param options ForgeDescriptionSurface
---@param anchor fun():ForgeEditableAnchor?
---@return ForgeDescriptionMarkdown
local function attach(options, anchor)
  local previous = attachments[options.buffer]
  if previous then M.detach(previous) end
  ---@type ForgeDescriptionMarkdown
  local handle = { options = options, anchor = anchor, active = true, generation = 0 }
  handle.group = vim.api.nvim_create_augroup("ForgeDescriptionMarkdown" .. options.buffer, { clear = true })
  vim.api.nvim_create_autocmd({ "TextChanged", "TextChangedI" }, {
    group = handle.group, buffer = options.buffer, callback = function() M.refresh(handle) end,
  })
  vim.api.nvim_create_autocmd({ "CursorMoved", "CursorMovedI", "ModeChanged" }, {
    group = handle.group, buffer = options.buffer, callback = function()
      if handle.active and handle.style and handle.options.reveal_cursor then redraw(handle) end
    end,
  })
  vim.api.nvim_create_autocmd("BufWipeout", {
    group = handle.group, buffer = options.buffer, callback = function() M.detach(handle) end,
  })
  attachments[options.buffer] = handle
  M.refresh(handle)
  return handle
end

---Follow local edits through the editor's live region anchors.
---@param options ForgeDescriptionMarkdownOptions
---@return ForgeDescriptionMarkdown
function M.attach(options)
  return attach(options, function()
    local native = options.editable.native
    return native and native.anchor and native.anchor[options.region]
  end)
end

---Style the committed description without attaching editing or text correction.
---@param replica table
---@return ForgeDescriptionMarkdown
function M.attach_snapshot(replica)
  local buffer = require("forge.buffer")
  return attach({
    buffer = replica.buffer, region = "body", id = replica.document .. ":description", reveal_cursor = false,
  }, function()
    local anchor = buffer.region_anchor(replica, "body")
    if not anchor then return end
    anchor.start.row = buffer.physical_row(replica, anchor.start.row)
    anchor.finish.row = buffer.physical_row(replica, anchor.finish.row)
    return anchor
  end)
end

---Request a new style when the description source changed since the last request.
---
---Each request supersedes the previous one, so a reply for an older generation
---is dropped. A nil handle or a released handle is ignored.
---@param handle ForgeDescriptionMarkdown?
function M.refresh(handle)
  if not handle or not handle.active then return end
  local region = M.source(handle)
  if not region or region.text == handle.requested then return end
  local source = region.text
  handle.generation = handle.generation + 1
  local generation = handle.generation
  handle.requested = source
  -- The owners refresh from their render paths, so a request that cannot be sent is reported
  -- here rather than raised into those paths.
  local sent, failure = pcall(rpc.markdown_source_style, {
    id = handle.options.id, generation = generation, source = source,
  }, function(result, failure)
    vim.schedule(function()
      if not handle.active or generation ~= handle.generation then return end
      if failure then
        handle.requested = nil
        notifications.error(tostring(failure), "Forge Markdown")
        return
      end
      local style = M.adopt(result, source)
      if not style then
        handle.requested = nil
        return
      end
      handle.style = style
      redraw(handle)
    end)
  end)
  if not sent then
    handle.requested = nil
    notifications.error(tostring(failure), "Forge Markdown")
  end
end

---Stop rendering, drop pending replies, and redraw the description as source.
---@param handle ForgeDescriptionMarkdown?
function M.detach(handle)
  if not handle or not handle.active then return end
  handle.active = false
  handle.style = nil
  pcall(vim.api.nvim_del_augroup_by_id, handle.group)
  if attachments[handle.options.buffer] == handle then attachments[handle.options.buffer] = nil end
  redraw(handle)
end

---Get the description source and its first buffer row from the region anchors.
---
---A region that is hidden, unanchored, or does not start at column zero has no
---source, so nothing is requested or drawn.
---@param handle ForgeDescriptionMarkdown
---@return ForgeDescriptionSource?
function M.source(handle)
  local anchor = region_anchor(handle)
  if not anchor then return nil end
  local ok, rows = pcall(vim.api.nvim_buf_get_text, handle.options.buffer, anchor.start.row, 0,
    anchor.finish.row, anchor.finish.column, {})
  if not ok then return nil end
  return { text = table.concat(rows, "\n"), first_row = anchor.start.row }
end

---Index a validated style reply by source row.
---
---The reply's rows must equal the requested source; otherwise the reply is
---rejected and the description keeps showing source.
---@param result {generation: integer, block: {text: string[], metadata: table}}
---@param source string
---@return ForgeDescriptionMarkdownStyle?
function M.adopt(result, source)
  if type(result) ~= "table" or type(result.block) ~= "table" or type(result.block.text) ~= "table"
    or type(result.block.metadata) ~= "table" or table.concat(result.block.text, "\n") ~= source then
    return nil
  end
  local style = { rows = result.block.text, row_marks = {} }
  for _, kind in ipairs(RENDER_MARK_KINDS) do
    local marks = result.block.metadata[kind]
    for _, mark in ipairs(type(marks) == "table" and marks or {}) do
      local row = mark.range.start.row
      style.row_marks[row] = style.row_marks[row] or { source_highlight = {}, conceal = {}, source_overlay = {} }
      table.insert(style.row_marks[row][kind], mark)
    end
  end
  return style
end

---Get the extmark specifications that draw one buffer row as rendered text.
---
---The list is empty when the row is outside the description, when its text
---differs from the styled text, or when `reveal_cursor` reveals it in this
---window. Highlights come from `decorations.build_row_mark`, conceal marks hide
---their source range, and overlays draw `decorations.overlay_chunks`.
---@param handle ForgeDescriptionMarkdown
---@param window integer
---@param row integer Zero-based buffer row.
---@return {column: integer, options: vim.api.keyset.set_extmark}[]
function M.marks(handle, window, row)
  local marks = {}
  if not handle.active or not handle.style then return marks end
  local anchor = region_anchor(handle)
  if not anchor or row < anchor.start.row or row > anchor.finish.row then return marks end
  local relative = row - anchor.start.row
  if relative >= #handle.style.rows then return marks end
  local text = vim.api.nvim_buf_get_lines(handle.options.buffer, row, row + 1, false)[1]
  if text ~= handle.style.rows[relative + 1] then return marks end
  if handle.options.reveal_cursor and revealed_row(window, row) then return marks end
  local entry = handle.style.row_marks[relative]
  if not entry then return marks end
  for _, highlight in ipairs(entry.source_highlight) do
    local mark, padding = decorations.build_row_mark(highlight, relative, row, #text, 0)
    if mark then marks[#marks + 1] = mark end
    if padding then marks[#marks + 1] = padding end
  end
  for _, conceal in ipairs(entry.conceal) do
    local first, last = conceal.range.start, conceal.range["end"]
    local finish = last.row > first.row and #text or math.min(last.column, #text)
    if finish > first.column then
      marks[#marks + 1] = { column = first.column, options = {
        end_row = row, end_col = finish, conceal = conceal.replacement, priority = conceal.priority,
      } }
    end
  end
  for _, overlay in ipairs(entry.source_overlay) do
    if overlay.range.start.column <= #text then
      marks[#marks + 1] = { column = overlay.range.start.column, options = {
        virt_text = decorations.overlay_chunks(overlay), virt_text_pos = "overlay",
        hl_mode = "combine", priority = overlay.priority,
      } }
    end
  end
  return marks
end

vim.api.nvim_set_decoration_provider(namespace, {
  on_win = function(_, _, buffer)
    local handle = attachments[buffer]
    return handle ~= nil and handle.style ~= nil
  end,
  on_line = function(_, window, buffer, row)
    local handle = attachments[buffer]
    if not handle then return end
    for _, mark in ipairs(M.marks(handle, window, row)) do
      local options = vim.tbl_extend("force", mark.options, { ephemeral = true })
      pcall(vim.api.nvim_buf_set_extmark, buffer, namespace, row, mark.column, options)
    end
  end,
})

return M
