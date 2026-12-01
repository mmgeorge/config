local decorations = require("forge.decorations")
local M = {}

---Paint native source spans on source rows only. A comment can interrupt a multi-line span.
function M.source(buffer, namespace, source, projection)
  vim.api.nvim_buf_clear_namespace(buffer, namespace, 0, -1)
  for _, record in ipairs(projection.source_record_list) do
    local row = source[record.source_index]
    local metadata = row.metadata or {}
    for _, decoration in ipairs(metadata.decoration or {}) do
      local projected = decorations.project_row(decoration, row.position.row, record.row, #row.text, row.display_indent)
      if projected then
        vim.api.nvim_buf_set_extmark(buffer, namespace, record.row, projected.column, projected.options)
      end
    end
    for _, conceal in ipairs(metadata.conceal or {}) do
      local first, last = conceal.range.start, conceal.range["end"]
      local relative = row.position.row
      if relative >= first.row and (relative < last.row or relative == last.row and last.column > 0) then
        local column = relative == first.row and first.column or 0
        local finish = relative == last.row and math.min(last.column, #row.text) or #row.text
        local indent = row.display_indent or 0
        if column <= finish then
          vim.api.nvim_buf_set_extmark(buffer, namespace, record.row, indent + column, {
            end_row = record.row, end_col = indent + finish,
            conceal = conceal.replacement, priority = conceal.priority,
          })
        end
      end
    end
  end
end

---Keep each question and answer in its own Markdown region, excluding the frame and progress text.
---@param projection ForgeDraftCommentProjection
---@param ranges? ForgeMarkdownRange[]
---@return ForgeMarkdownRange[]
function M.ranges(projection, ranges)
  ranges = ranges or {}
  for _, region in ipairs(projection.markdown_regions or {}) do
    local first, after = region[1][1], region[#region][3]
    ranges[#ranges + 1] = { first0 = first, after0 = after, annotation = true,
      frame = projection.line_meta_list[first + 1].comment_frame,
      footer = projection.line_meta_list[after].comment_footer }
  end
  return ranges
end

return M
