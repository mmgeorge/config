--- Builds view-independent compact comment-box rows for every diff-with-comments surface.
--- Status-buffer ownership lives in views.status.comment_box_rows.

local display_text = require("forge.render.display_text")

---@class ForgeCommentBoxReply
---@field heading string
---@field body_lines? string[]
---@field literal? boolean
---@field status? ForgeCommentStatusSegment[] Literal, styled status displayed on one row.
---@field message? ForgeInlineMessageAddress
---@field preview? ForgeMarkdownPreview Native rows and decorations.
---@field suggestion? ForgeSuggestionContext Thread requests that turn this answer's suggestion fence into a preview.

--- Box content the renderer reads; the full descriptor adds identity/anchor for dispatch.
---@class ForgeCommentBoxContent
---@field heading string preformatted heading text drawn in the box top border
---@field body_lines string[] newline-split body, never empty
---@field stale_note string? optional dim note appended below the body
---@field replies ForgeCommentBoxReply[]? read-only reply sub-rows
---@field continuation boolean? Share the preceding message's bottom border as an internal divider.
---@field preview? ForgeMarkdownPreview
---@field reply_preview? table<integer, ForgeMarkdownPreview>
---@field thread? {folded: boolean, message_count: integer} Fold marker and total shown in the root header.
---@field standalone? boolean A conversation without an indented source anchor or fold badge.
---@field full_width? boolean Extend the frame to the last text column.

---@class ForgeCommentDescriptor : ForgeCommentBoxContent
---@field id string? stable identity; drives focus dispatch (required for editable surfaces)
---@field anchor { file: string, side: string, line: integer }? required for editable surfaces
---@field readonly boolean? when true this comment never morphs to editable rows
---@field source any opaque back-pointer (the comment/step table)
---@field index integer? source's 1-based index (editable path needs it)
---@field reply_draft ForgePrReplyDraft? pending reply rendered as the final merged block

---@class ForgeCommentBoxStyle
---@field border string border highlight group
---@field heading string heading highlight group
---@field body string body highlight group
---@field stale string staleness-note highlight group

---@class ForgeCommentBoxModule
local M = {}

---@class ForgeCommentBoxLines : table[]
---@field inner_width integer
---@field margin integer
---@field reply_start_row? integer
---@field reply_start_list? integer[]
---@field body_rows table<integer, { first_col: integer, end_col: integer, starts_body: boolean, preview?: ForgeMarkdownPreview, source_row: integer, fragment: ForgeRowFragment }>
---@field status_rows table<integer, integer> Byte length of each literal status body.

---@type ForgeCommentBoxStyle
M.default_style = {
  border = "FloatBorder",
  heading = "ForgeWalkthroughItemTitle",
  body = "ForgeWalkthroughComment",
  stale = "ForgeWalkthroughStale",
}

--- Truncate display text to width while preserving a visible truncation marker.
---@param value string
---@param width integer
---@return string
local function truncate_display(value, width)
  value = tostring(value or "")
  if width <= 0 then return "" end
  if vim.fn.strdisplaywidth(value) <= width then return value end
  if width == 1 then return "…" end
  local split = display_text.take_prefix(value, width - 1)
  return split.prefix .. "…"
end

---@param status ForgeCommentStatusSegment[]
---@return string
function M.status_text(status)
  return table.concat(vim.tbl_map(function(segment) return segment.text end, status))
end

local function status_row(status, width, style, prefix)
  local text = M.status_text(status)
  local visible = truncate_display(text, width)
  local cropped = visible ~= text
  local available = #visible - (cropped and #"…" or 0)
  local row = { { prefix, style.border } }
  for _, segment in ipairs(status) do
    if available == 0 then break end
    local part = segment.text:sub(1, available)
    row[#row + 1] = { part, segment.group }
    available = available - #part
  end
  if cropped then row[#row + 1] = { "…", style.body } end
  row[#row + 1] = { (" "):rep(width - vim.fn.strdisplaywidth(visible)), style.body }
  row[#row + 1] = { " │", style.border }
  return row, #visible
end

---Keep Rust's physical rows intact. Wrap literal content locally.
---@param lines string[]
---@param width integer
---@param preview? ForgeMarkdownPreview
---@return string[]
function M.wrap_body(lines, width, preview)
  if preview and #preview.block.text > 0 then return preview.block.text end
  return display_text.wrap(table.concat(lines, "\n"), width)
end

---@param window_width integer
---@param layout? { standalone?: boolean, full_width?: boolean }
---@return integer
function M.inner_width(window_width, layout)
  if layout and layout.full_width then return math.max(3, window_width - M.margin(layout.standalone) - 2) end
  return math.max(3, math.floor(window_width * 9 / 10) - 2)
end

---@param standalone? boolean
---@return integer
function M.margin(standalone)
  return standalone and 0 or 2
end

local function top_border(text, inner_width, style, continuation, thread, pad)
  local marker = thread and (thread.folded and " ▸ " or " ▾ ") or ""
  local count = thread and thread.message_count > 0 and (" " .. thread.message_count .. " ") or ""
  if #count > inner_width - 5 then count = "" end
  local label_width = inner_width - vim.fn.strdisplaywidth(marker) - #count - 3
  local heading = truncate_display(thread and vim.trim(text) or text, label_width - (thread and 1 or 0))
  if thread and heading ~= "" then heading = heading .. " " end
  heading = marker .. heading
  local rule = math.max(inner_width - vim.fn.strdisplaywidth(heading) - #count - 2, 0)
  local row = {
    { pad .. (continuation and "├─" or "╭─"), style.border },
    { heading, style.heading },
    { ("─"):rep(rule), style.border },
  }
  if count ~= "" then row[#row + 1] = { count, style.heading } end
  row[#row + 1] = { continuation and "─┤" or "─╮", style.border }
  return row
end

local function bottom_border(inner_width, style, pad)
  return { { pad .. "╰" .. ("─"):rep(inner_width) .. "╯", style.border } }
end

--- Builds styled row segment lists representing a framed comment box.
--- Wraps content text to the computed inner column budget.
---@param desc ForgeCommentBoxContent Comment heading, body, and reply metadata.
---@param win_width integer Total available window column width.
---@param style ForgeCommentBoxStyle? Optional custom highlight group styling.
---@return ForgeCommentBoxLines box_lines Rendered rows and reply boundaries.
function M.build_box_lines(desc, win_width, style)
  style = style or M.default_style
  local pad = string.rep(" ", M.margin(desc.standalone))
  local body_prefix = pad .. "│ "
  local body_column = vim.fn.strdisplaywidth(body_prefix)
  local inner_width = M.inner_width(tonumber(win_width) or 80, desc)
  local content_width = math.max(1, inner_width - 2)

  ---@type { text?: string, hl?: string, divider?: boolean, source_row?: integer, offset?: integer, gutter_width?: integer, preview?: ForgeMarkdownPreview, status?: ForgeCommentStatusSegment[] }[]
  local content = {}
  local function append_body(lines, preview)
    if preview and not preview.suggestion and vim.iter(preview.block.text):any(function(line)
      return vim.fn.strdisplaywidth(line, body_column) > content_width
    end) then
      preview = nil
    end
    local wrapped = M.wrap_body(lines, content_width, preview)
    local hidden_until, heading, width = 0, {}, {}
    if preview and preview.suggestion then
      for _, fold in ipairs(preview.block.metadata.fold or {}) do
        heading[fold.start.row] = fold
      end
      for _, gutter in ipairs(preview.block.metadata.gutter or {}) do
        local row = gutter.position.row
        for _, chunk in ipairs(gutter.chunk) do
          width[row] = (width[row] or 0) + vim.fn.strdisplaywidth(chunk.text)
        end
      end
    end
    for index, line in ipairs(wrapped) do
      local row = index - 1
      if row >= hidden_until then
        local gutter = width[row] or 0
        local available = math.max(1, content_width - gutter)
        local column = body_column + gutter
        local offset = 0
        local rows = preview and preview.suggestion and preview.suggestion.rows
        if rows and row >= rows.start and row < rows["end"] and vim.fn.strdisplaywidth(line, column) > available then
          -- Keep the original preview row and byte offsets for highlights and actions.
          while line ~= "" do
            local split = display_text.take_prefix(line, available, column)
            local part = split.prefix ~= "" and split.prefix or vim.fn.strcharpart(line, 0, 1, 1)
            content[#content + 1] = { text = part, hl = style.body, source_row = row, preview = preview,
              gutter_width = gutter, offset = offset }
            offset = offset + #part
            line = line:sub(#part + 1)
          end
        else
          content[#content + 1] = { text = line, hl = style.body, source_row = row, preview = preview,
            gutter_width = gutter }
        end
        local fold = heading[row]
        if fold and fold.closed then hidden_until = fold["end"].position.row end
      end
    end
  end
  append_body(desc.body_lines or {}, desc.preview)
  local reply_content_start
  local reply_start_list = {}
  for index, reply in ipairs(desc.replies or {}) do
    reply_content_start = reply_content_start or #content + 1
    reply_start_list[#reply_start_list + 1] = #content + 1
    if reply.heading and reply.heading ~= "" then
      content[#content + 1] = {
        text = " " .. truncate_display(vim.trim(reply.heading), math.max(1, inner_width - 5)) .. " ",
        hl = style.heading,
        divider = true,
      }
    end
    if reply.status then content[#content + 1] = { status = reply.status }
    else append_body(reply.body_lines or {}, desc.reply_preview and desc.reply_preview[index]) end
  end
  if desc.stale_note then
    content[#content + 1] = { text = "", hl = style.body }
    for _, line in ipairs(display_text.wrap(desc.stale_note, content_width)) do
      content[#content + 1] = { text = line, hl = style.stale }
    end
  end

  local box_lines = {}
  box_lines.body_rows = {}
  box_lines.status_rows = {}
  box_lines.inner_width = inner_width
  box_lines.margin = #pad
  box_lines[#box_lines + 1] = top_border(desc.heading, inner_width, style, desc.continuation,
    not desc.standalone and desc.thread or nil, pad)
  if desc.thread and desc.thread.folded then
    box_lines[#box_lines + 1] = bottom_border(inner_width, style, pad)
    return box_lines
  end
  for _, row in ipairs(content) do
    if row.status then
      local line = #box_lines + 1
      box_lines[line], box_lines.status_rows[line] = status_row(row.status, inner_width - 2, style, body_prefix)
    elseif row.divider then
      local row_width = vim.fn.strdisplaywidth(row.text)
      box_lines[#box_lines + 1] = {
        { pad .. "├─", style.border },
        { row.text, row.hl },
        { ("─"):rep(math.max(inner_width - row_width - 2, 0)), style.border },
        { "─┤", style.border },
      }
    else
      local gutter = row.gutter_width or 0
      local row_width = vim.fn.strdisplaywidth(row.text, body_column + gutter) + gutter
      local fill = (" "):rep(math.max(inner_width - row_width - 2, 0))
      if row.source_row then
        box_lines.body_rows[#box_lines + 1] = {
          first_col = #body_prefix, end_col = #body_prefix + #row.text,
          starts_body = row.source_row == 0 and (row.offset or 0) == 0,
          fragment = { offset = row.offset or 0, length = #row.text, gutter_width = gutter,
            fill_column = body_column + row_width, fill_width = #fill },
          preview = row.preview, source_row = row.source_row,
        }
      end
      box_lines[#box_lines + 1] = {
        { body_prefix, style.border },
        { row.text .. fill, row.hl },
        { " │", style.border },
      }
    end
  end
  box_lines[#box_lines + 1] = bottom_border(inner_width, style, pad)
  box_lines.reply_start_row = reply_content_start
  box_lines.reply_start_list = reply_start_list
  return box_lines
end

--- Builds stacked compact comment box rows for multiple descriptors anchored to the same diff line.
---@param items { desc: ForgeCommentDescriptor, style: ForgeCommentBoxStyle? }[] Array of comment descriptors and optional styles.
---@param win_width integer Total available window column width.
---@return table[] box_lines Combined array of row segment arrays.
function M.build_box_group_lines(items, win_width)
  local box_lines = {}
  for _, item in ipairs(items or {}) do
    vim.list_extend(box_lines, M.build_box_lines(item.desc, win_width, item.style))
  end
  return box_lines
end

return M
