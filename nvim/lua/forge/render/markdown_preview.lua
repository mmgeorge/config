local M = {}
local preview = require("forge.markdown_preview")
M.request = preview.request
M.invalidate = preview.invalidate

---@param result ForgeMarkdownPreview
---@param source_row integer
---@param row integer
---@param prefix integer
---@param fragment? ForgeRowFragment
---@return {column: integer, options: vim.api.keyset.set_extmark}[]
function M.marks(result, source_row, row, prefix, fragment)
  local marks = {}
  local text = result.block.text[source_row + 1]
  local metadata = result.block.metadata
  local project = require("forge.decorations").project_row
  local background, priority
  local function add_decorations(spans, capture_table)
    for _, decoration in ipairs(spans or {}) do
      local mark, padding = project(decoration, source_row, row, #text, prefix, fragment, capture_table)
      if mark then
        marks[#marks + 1] = mark
        local prio = type(decoration[1]) == "number" and decoration[6] or decoration.priority
        if mark.background and (not priority or prio > priority) then
          background, priority = mark.background, prio
        end
      end
      if padding then marks[#marks + 1] = padding end
    end
  end
  add_decorations(metadata.decoration)
  add_decorations(metadata.visible_decoration, metadata.capture_table)
  local continuation = fragment and fragment.offset > 0
  for _, fold in ipairs(metadata.fold or {}) do
    if not continuation and not result.suggestion and fold.heading_marker and fold.start.row == source_row then
      marks[#marks + 1] = { column = prefix, options = { priority = 200, virt_text_pos = "inline",
        virt_text = { { fold.closed and "▸ " or "▾ ", "Normal" } } } }
    end
  end
  if continuation and (fragment.gutter_width or 0) > 0 then
    local padding = { (" "):rep(fragment.gutter_width), background }
    marks[#marks + 1] = { column = prefix, options = { virt_text_pos = "inline", virt_text = { padding } } }
  end
  for _, gutter in ipairs(metadata.gutter or {}) do
    if not continuation and gutter.position.row == source_row then
      local chunks = {}
      for _, chunk in ipairs(gutter.chunk) do chunks[#chunks + 1] = { chunk.text, chunk.capture } end
      marks[#marks + 1] = { column = prefix + gutter.position.column,
        options = { virt_text = chunks, virt_text_pos = "inline", priority = gutter.priority } }
    end
  end
  local destination = {}
  for _, link in ipairs(result.link or {}) do destination[link.target] = link.destination end
  for _, target in ipairs(metadata.target or {}) do
    local url = destination[target.id]
    local first, last = target.range.start, target.range["end"]
    if url and first.row <= source_row and source_row <= last.row then
      local column = first.row == source_row and first.column or 0
      local finish = last.row == source_row and last.column or #text
      if fragment then
        column = math.max(0, column - fragment.offset)
        finish = math.min(fragment.length, finish - fragment.offset)
      end
      if column < finish then
        marks[#marks + 1] = { column = prefix + column, options = { end_col = prefix + finish, url = url } }
      end
    end
  end
  return marks
end

---@param result ForgeMarkdownPreview
---@param buf integer
---@param namespace integer
---@param first_row integer
function M.paint(result, buf, namespace, first_row)
  for index = 1, #result.block.text do
    local row = first_row + index - 1
    for _, mark in ipairs(M.marks(result, index - 1, row, 0)) do
      vim.api.nvim_buf_set_extmark(buf, namespace, row, mark.column, mark.options)
    end
  end
end

return M
