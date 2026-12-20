local M = {}
local gutter = require("forge.gutter")
local sessions = setmetatable({}, { __mode = "v" })
local namespace = vim.api.nvim_create_namespace("forge.visible.decorations")
local code_info = {}
local visual_window, visual_first, visual_last
local win_mode, win_mode_lower, win_breakindent, win_breakindent_max
local win_conceallevel, win_concealcursor, win_cursor_row, win_is_current
local buffer_mod, content_layout_mod, nodes_mod

local function span_fields(span, capture_table)
  if type(span[1]) == "number" then
    return span[1], span[2], span[3], span[4], capture_table[span[5] + 1], span[6]
  end
  local range = span.range
  return range.start.row, range.start.column, range["end"].row, range["end"].column, span.capture, span.priority
end

local function span_start_row(span)
  if type(span[1]) == "number" then return span[1] end
  return span.range.start.row
end

local function span_end_row(span)
  if type(span[1]) == "number" then
    return span[3] - (span[4] == 0 and 1 or 0)
  end
  local finish = span.range["end"]
  return finish.row - (finish.column == 0 and 1 or 0)
end

---Identify background captures that fill the display row beyond its text.
---@param capture string
---@return boolean
function M.full_width(capture)
  return capture == "ForgeAddBg" or capture == "ForgeDeleteBg" or capture == "ForgeModifyBg" or capture == "ForgeDiffGap"
    or capture == "RenderMarkdownCode" or capture == "ForgeReviewCommentBox" or capture == "ForgeReviewCommentBoxHeader"
end

---Get the virtual space that extends a heading background past its text.
---@param capture string
---@param priority integer
---@return vim.api.keyset.set_extmark?
function M.heading_padding(capture, priority)
  if capture:match("^RenderMarkdownH[1-6]Bg$") then
    return { virt_text = { { " ", capture } }, virt_text_pos = "overlay", priority = priority }
  end
end

local function language_icon(language)
  if not code_info[language] then
    local icon, capture
    local loaded, devicons = pcall(require, "nvim-web-devicons")
    if loaded then icon, capture = devicons.get_icon_by_filetype(language, { default = true }) end
    code_info[language] = { icon or "", capture }
  end
  return code_info[language]
end

---Draw a filetype icon before a linked path or after an ordinary fence's language.
---@param capture string
---@param priority integer
---@return vim.api.keyset.set_extmark?
---@return boolean? before
function M.code_icon(capture, priority)
  local linked_language = capture:match("^ForgeMarkdownCodeLinkIcon:(.+)$")
  local language = linked_language or capture:match("^ForgeMarkdownCodeIcon:(.+)$")
  if not language then return nil end
  local icon = language_icon(require("markdown_code").language(language))
  local text = linked_language and icon[1] .. " " or " " .. icon[1]
  return { virt_text = { { text, { "RenderMarkdownCodeBorder", icon[2] or "RenderMarkdownCodeFallback" } } },
    virt_text_pos = "inline", hl_mode = "combine", priority = priority }, linked_language ~= nil
end

---@class ForgeProjectedDecoration
---@field column integer
---@field options vim.api.keyset.set_extmark
---@field background? string Full-row capture for virtual cells inside the row.

---@class ForgeRowFragment
---@field offset integer First source byte displayed on this row.
---@field length integer Displayed source bytes.
---@field gutter_width? integer Display cells reserved for the gutter.
---@field fill_column? integer First unused window cell after the displayed text.
---@field fill_width? integer Unused cells within the content area.

---A native row extends to the window edge. An embedded row ends at its frame.
local function project_background(capture, priority, row, prefix, fragment)
  local options = { hl_group = capture, priority = priority, end_row = row }
  local fill
  if fragment then
    options.end_col = prefix + fragment.length
    if fragment.fill_width and fragment.fill_width > 0 then
      fill = { column = options.end_col, options = {
        virt_text = { { (" "):rep(fragment.fill_width), capture } },
        virt_text_win_col = fragment.fill_column, priority = priority,
      } }
    end
  else
    prefix = 0
    options.end_col, options.hl_eol, options.line_hl_group = 0, true, capture
  end
  return { column = prefix, options = options, background = capture }, fill
end

---Project an intersecting source span onto one physical row, retaining full-row backgrounds.
---@param decoration table
---@param relative integer Source row within the block.
---@param row integer Physical buffer row.
---@param length? integer Current source byte length, when edited text needs clipping.
---@param prefix? integer Materialized presentation columns before the source text.
---@param fragment? ForgeRowFragment Physical bounds for a row embedded in another surface.
---@param capture_table? string[]
---@return ForgeProjectedDecoration? # Nil when the source row does not intersect the span or clipping removes it.
---@return ForgeProjectedDecoration? padding
function M.project_row(decoration, relative, row, length, prefix, fragment, capture_table)
  local start_row, start_col, end_row, end_col, capture, priority = span_fields(decoration, capture_table)
  if relative < start_row or relative > end_row or (relative == end_row and end_col == 0) then return nil end
  local column = relative == start_row and start_col or 0
  prefix = prefix or 0
  local continues = end_row > relative
  local finish = continues and (length or 0) or end_col
  if length then finish = math.min(finish, length) end
  if not continues and finish <= column then return nil end
  if M.full_width(capture) then
    return project_background(capture, priority, row, prefix, fragment)
  end
  if fragment then
    column = math.max(0, column - fragment.offset)
    finish = math.min(fragment.length, finish - fragment.offset)
    if finish <= column then return nil end
    continues = false
  end
  local icon, before = M.code_icon(capture, priority)
  if icon then
    return { column = (before and column or finish) + prefix, options = icon }
  end
  local padding = not continues and end_col == length and M.heading_padding(capture, priority)
  if padding and fragment and fragment.fill_column then
    -- An EOL overlay can spill onto the next line beside an inline frame.
    -- Anchor the trailing heading cell like the frame's right border.
    padding.virt_text_pos = nil
    padding.virt_text_win_col = fragment.fill_column
  end
  return {
    column = column + prefix,
    options = {
      end_row = continues and row + 1 or row,
      end_col = continues and 0 or finish + prefix,
      hl_group = capture, priority = priority,
    },
  }, padding and { column = finish + prefix, options = padding } or nil
end

---Get the virtual text chunks that draw a source overlay, adding the filetype icon
---before a fenced code block's language label. The decoration provider and the
---description Markdown renderer draw overlays with the same chunks.
---@param overlay {text: string, capture: string}
---@return [string, string][]
function M.overlay_chunks(overlay)
  local language = overlay.capture:match("^RenderMarkdownCodeInfo:(.+)$")
  if not language then return { { overlay.text, overlay.capture } } end
  local icon = language_icon(language)
  local capture = icon[2] or "RenderMarkdownCodeInfo"
  return { { icon[1] .. " ", capture }, { overlay.text, capture } }
end

local function build(values, first, last)
  if first > last then return nil end
  local middle = math.floor((first + last) / 2)
  local span = values[middle]
  local left, right = build(values, first, middle - 1), build(values, middle + 1, last)
  local end_row = span_end_row(span)
  return { span = span, left = left, right = right,
    finish = math.max(end_row, left and left.finish or -1, right and right.finish or -1) }
end

local function emit(tree, buffer, row, relative, prefix, indent, continuation, visual_start, capture_table)
  if not tree or tree.finish < relative then return end
  emit(tree.left, buffer, row, relative, prefix, indent, continuation, visual_start, capture_table)
  local span = tree.span
  if span_start_row(span) > relative then return end
  local projected = M.project_row(span, relative, row, nil, prefix, nil, capture_table)
  if projected then
    projected.options.ephemeral = true
    if projected.background and indent > 0 then
      -- Repeated wrap padding also overlays the first screen line.
      local background = visual_start == 0 and "Visual" or projected.background
      local chunks, column = {}, 0
      for _, marker in ipairs(continuation or {}) do
        if marker.column < indent then
          chunks[#chunks + 1] = { string.rep(" ", marker.column - column), background }
          local marker_highlight = visual_start == 0 and { marker.capture, "Visual" } or { background, marker.capture }
          chunks[#chunks + 1] = { marker.text, marker_highlight }
          column = marker.column + #marker.text
        end
      end
      if visual_start and visual_start > column then
        local finish = math.min(indent, visual_start)
        chunks[#chunks + 1] = { string.rep(" ", finish - column), background }
        column = finish
      end
      chunks[#chunks + 1] = { string.rep(" ", indent - column), visual_start and "Visual" or background }
      projected.options.virt_text = chunks
      projected.options.virt_text_win_col = 0
      projected.options.virt_text_repeat_linebreak = true
      projected.options.hl_mode = visual_start and "replace" or "combine"
    end
    vim.api.nvim_buf_set_extmark(buffer, namespace, row, projected.column, projected.options)
  end
  emit(tree.right, buffer, row, relative, prefix, indent, continuation, visual_start, capture_table)
end

vim.api.nvim_set_decoration_provider(namespace, {
  on_win = function(_, window, buffer)
    local session = sessions[buffer]
    if session and session.prepare_source then session.prepare_source() end
    if not session or session.status ~= "Applied" or session.applying then return false end
    visual_window = nil
    win_mode = vim.api.nvim_get_mode().mode
    win_mode_lower = win_mode:sub(1, 1):lower()
    if win_mode_lower == "\22" then win_mode_lower = "v" end
    win_is_current = window == vim.api.nvim_get_current_win()
    win_cursor_row = vim.api.nvim_win_get_cursor(window)[1]
    if win_is_current and (win_mode == "V" or win_mode == "v" or win_mode == "\22") then
      local anchor = vim.fn.line("v") - 1
      local cursor = win_cursor_row - 1
      visual_window, visual_first, visual_last = window, math.min(anchor, cursor), math.max(anchor, cursor)
    end
    local wo = vim.wo[window]
    win_breakindent = wo.breakindent
    if win_breakindent then
      local available = vim.api.nvim_win_get_width(window) - vim.fn.getwininfo(window)[1].textoff
      local minimum = tonumber(wo.breakindentopt:match("min:(%d+)")) or 20
      win_breakindent_max = math.max(0, available - minimum)
    else
      win_breakindent_max = 0
    end
    win_conceallevel = wo.conceallevel
    win_concealcursor = wo.concealcursor
    buffer_mod = buffer_mod or require("forge.buffer")
    content_layout_mod = content_layout_mod or require("forge.content_layout")
    nodes_mod = nodes_mod or require("forge.nodes")
    return true
  end,
  on_line = function(_, window, buffer, row)
    local session = sessions[buffer]
    if not session or session.status ~= "Applied" or session.applying then return end
    if session.draw_header and session.draw_header(row, namespace) then return end
    local location = buffer_mod.display_location(session, row, 0)
    local node = location and session.sequence.node[location.block]
    if not location and session.gutter_selection and session.preview_gutter then
      local preview = session.preview_gutter(row)
      if preview then gutter.highlight(session, window, row, namespace, preview) end
    end
    if not location or not node then return end
    local relative = location.position.row
    local in_selection = window == visual_window and row >= visual_first and row <= visual_last
    local row_layout = node.entry.row_layout[relative]
    if row_layout and row_layout.gap then
      gutter.draw_gap(session, window, row, namespace, row_layout, in_selection)
      return
    end
    if row_layout and row_layout.extraction_label then
      gutter.draw_extraction_label(session, window, row, namespace, row_layout)
    end
    local visual_highlight = in_selection and win_mode == "V" and "Visual" or nil
    if relative == 0 and session.source_entry then
      local header = session.source_entry[node.id]
      if header and header.compact then
        local column = 0
        for _, chunk in ipairs(header.chunk[1]) do
          local finish = column + #chunk[1]
          if finish > column then
            vim.api.nvim_buf_set_extmark(buffer, namespace, row, column, {
              end_col = finish, hl_group = chunk[2], priority = 110, ephemeral = true,
            })
          end
          column = finish
        end
      end
    end
    if relative == 0 and session.inventory and session.inventory.cursor_counts then
      local header = session.source_entry[node.id]
      local model = header and header.kind == "file" and session.file[header.file]
      if model and model.count and #model.count > 0 and model.record.stats.state == "unknown" then
        local chunks = session.count_heading(model)
        if visual_highlight then
          chunks = vim.tbl_map(function(chunk)
            return { chunk[1], { chunk[2], visual_highlight } }
          end, chunks)
        end
        vim.api.nvim_buf_set_extmark(buffer, namespace, row, location.display_indent or 0, {
          virt_text = chunks, virt_text_pos = "overlay", ephemeral = true,
        })
      end
    end
    local prefix = location.display_indent or 0
    local continuation = row_layout and row_layout.continuation
    local visual_start = visual_highlight and 0 or nil
    if visual_start and row_layout and row_layout.diff and not session.gutter_selection then
      visual_start = gutter.padding(session, row_layout)
    end
    local indent = 0
    if win_breakindent and win_breakindent_max > 0 then
      local text = vim.api.nvim_buf_get_lines(buffer, row, row + 1, false)[1] or ""
      local leading = text:match("^%s*") or ""
      if #leading > 0 then
        indent = math.min(vim.fn.strdisplaywidth(leading), win_breakindent_max)
      end
    end
    if relative == 0 then
      content_layout_mod.draw_fold(window, buffer, namespace, row,
        node.entry.metadata.layout, nodes_mod.display(node.entry))
    end
    if indent > 0 then
      emit(node.entry.row_background, buffer, row, relative, prefix, indent, continuation, visual_start)
    end
    emit(node.entry.visible_decoration, buffer, row, relative, prefix, indent, continuation, visual_start, node.entry.metadata.capture_table)
    local source_overlay = node.entry.source_overlay_row[relative]
    if source_overlay or node.entry.source_highlight then
      local selected = win_cursor_row == row + 1
      if win_mode_lower == "v" and win_is_current and visual_window == window then
        selected = row >= visual_first and row <= visual_last
      end
      local reveal = win_conceallevel == 0
        or (selected and not win_concealcursor:find(win_mode_lower, 1, true))
      if not reveal then emit(node.entry.source_highlight, buffer, row, relative, prefix, indent, nil, visual_start) end
      for _, overlay in ipairs(source_overlay or {}) do
        local right_aligned = overlay.capture == "ForgeRightAlignedOwner"
        if not reveal or right_aligned then
          if right_aligned and overlay.range.start.column < overlay.range["end"].column then
            vim.api.nvim_buf_set_extmark(buffer, namespace, row, overlay.range.start.column + prefix, {
              virt_text = { { string.rep(" ", vim.fn.strdisplaywidth(overlay.text)), "Normal" } },
              virt_text_pos = "overlay", hl_mode = "replace",
              priority = overlay.priority + 1, ephemeral = true,
            })
          end
          local options = {
            virt_text = right_aligned and { { overlay.text, "ForgePlanMetadata" } } or M.overlay_chunks(overlay),
            virt_text_pos = right_aligned and "right_align" or "overlay",
            hl_mode = "combine", priority = overlay.priority, ephemeral = true,
          }
          vim.api.nvim_buf_set_extmark(buffer, namespace, row, overlay.range.start.column + prefix, options)
        end
      end
    end
    if in_selection and not session.gutter_selection then
      gutter.exclude(session, row, namespace, node.entry, relative, prefix)
    end
    gutter.highlight(session, window, row, namespace)
  end,
})

---@class ForgeDecoratedEntry: ForgeLayoutEntry
---@field source_overlay_row table<integer, table[]>
---@field row_background? table
---@field visible_decoration? table
---@field source_highlight? table
---@field hunk_header? table<integer, boolean>
---@field hunk_gap? table<integer, boolean>

local EMPTY_OVERLAY = {}

local function sort_and_build(raw)
  local count = raw and #raw or 0
  if count == 0 then return nil end
  if count == 1 then return build(raw, 1, 1) end
  local ordered = true
  local previous = span_start_row(raw[1])
  for index = 2, count do
    local row = span_start_row(raw[index])
    if row < previous then ordered = false break end
    previous = row
  end
  if ordered then return build(raw, 1, count) end
  local values = vim.list_extend({}, raw)
  local order = {}
  for index, span in ipairs(values) do order[span] = index end
  table.sort(values, function(left, right)
    local lr, rr = span_start_row(left), span_start_row(right)
    if lr ~= rr then return lr < rr end
    return order[left] < order[right]
  end)
  return build(values, 1, count)
end

---Prepare only the structural row markers needed by non-buffer fragments and filters.
---@param entry ForgeDecoratedEntry
function M.prepare_fragment(entry)
  entry.hunk_gap = nil
  for _, gap in ipairs(entry.metadata.gaps or {}) do
    entry.hunk_gap = entry.hunk_gap or {}
    entry.hunk_gap[gap.row] = true
  end
  local capture_table = entry.metadata.capture_table
  for _, span in ipairs(entry.metadata.visible_decoration or {}) do
    local row, _, _, _, capture = span_fields(span, capture_table)
    if capture == "ForgeHunkBoundary" then
      entry.hunk_gap = entry.hunk_gap or {}
      entry.hunk_gap[row] = true
    end
  end
  entry.hunk_header = nil
  for _, span in ipairs(entry.metadata.decoration or {}) do
    if span.capture == "ForgeHunkHeader" then
      entry.hunk_header = entry.hunk_header or {}
      entry.hunk_header[span.range.start.row] = true
    end
  end
end

---@param entry ForgeDecoratedEntry
---@param read_row? fun(row: integer): string
function M.prepare(entry, read_row)
  local overlays = entry.metadata.source_overlay
  if overlays and #overlays > 0 then
    local by_row = {}
    for _, overlay in ipairs(overlays) do
      local row = overlay.range.start.row
      by_row[row] = by_row[row] or {}
      by_row[row][#by_row[row] + 1] = overlay
    end
    entry.source_overlay_row = by_row
  else
    entry.source_overlay_row = EMPTY_OVERLAY
  end
  require("forge.content_layout").prepare(entry, read_row)
  local background = {}
  entry.hunk_gap = nil
  for _, gap in ipairs(entry.metadata.gaps or {}) do
    entry.hunk_gap = entry.hunk_gap or {}
    entry.hunk_gap[gap.row] = true
  end
  local capture_table = entry.metadata.capture_table
  for _, span in ipairs(entry.metadata.visible_decoration or {}) do
    local row, _, _, _, capture = span_fields(span, capture_table)
    if capture == "ForgeHunkBoundary" then
      entry.hunk_gap = entry.hunk_gap or {}
      entry.hunk_gap[row] = true
    end
  end
  entry.hunk_header = nil
  for _, span in ipairs(entry.metadata.decoration or {}) do
    if span.capture == "ForgeHunkHeader" then
      entry.hunk_header = entry.hunk_header or {}
      entry.hunk_header[span.range.start.row] = true
    end
    if M.full_width(span.capture) then background[#background + 1] = span end
  end
  if #background == 0 then
    entry.row_background = nil
  elseif #background == 1 then
    entry.row_background = build(background, 1, 1)
  else
    table.sort(background, function(left, right) return left.range.start.row < right.range.start.row end)
    entry.row_background = build(background, 1, #background)
  end
  entry.visible_decoration = sort_and_build(entry.metadata.visible_decoration)
  entry.source_highlight = sort_and_build(entry.metadata.source_highlight)
end

function M.attach(session)
  sessions[session.buffer] = session
  -- Highlight metadata can change without invalidating Neovim's cached screen rows.
  vim.api.nvim__redraw({ buf = session.buffer, valid = false, flush = false })
end

function M.detach(session)
  sessions[session.buffer] = nil
end

return M
