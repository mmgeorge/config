--- Builds view-independent compact comment-box rows for every diff-with-comments surface.
--- Status-buffer ownership lives in views.status.comment_box_rows.

local display_text = require("forge.render.display_text")
local markdown_links = require("forge.render.markdown_links")
local pad = "  "

---@class ForgeCommentBoxReply
---@field heading string
---@field body_lines? string[]
---@field status? {text: string, group: string}[] Literal, styled status displayed on one row.

--- Box content the renderer reads; the full descriptor adds identity/anchor for dispatch.
---@class ForgeCommentBoxContent
---@field heading string preformatted heading text drawn in the box top border
---@field body_lines string[] newline-split body, never empty
---@field stale_note string? optional dim note appended below the body
---@field replies ForgeCommentBoxReply[]? read-only reply sub-rows
---@field continuation boolean? Share the preceding message's bottom border as an internal divider.
---@field markdown boolean? Preserve fenced examples and describe Markdown content spans.
---@field thread? {folded: boolean, message_count: integer} Fold marker and total shown in the root header.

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
---@field reply_start_row? integer
---@field reply_start_list? integer[]
---@field markdown_rows table<integer, { first_col: integer, end_col: integer, starts_body: boolean }>
---@field status_rows table<integer, integer> Byte length of each literal status body.
---@field link_rows table<integer, ForgeMarkdownLinkSpan[]>

M.box_max_inner_width = 84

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

---@param status {text: string, group: string}[]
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

--- Wrap prose while preserving the authored lines and spacing in fenced examples.
---@param lines string[]
---@param width integer
---@param markdown boolean?
---@param project_links? boolean
---@return string[], table<integer, ForgeMarkdownLinkSpan[]>?
function M.wrap_body(lines, width, markdown, project_links)
  if not markdown then return display_text.wrap(table.concat(lines, "\n"), width) end
  if #lines == 0 then return { "" } end
  local wrapped, link_rows, fence = {}, {}, nil
  local links
  if project_links then lines, links = markdown_links.labels(lines) end
  for index, line in ipairs(lines) do
    local marker, rest = line:match("^ ? ? ?(```+)(.*)$")
    if not marker then marker, rest = line:match("^ ? ? ?(~~~+)(.*)$") end
    if fence then
      wrapped[#wrapped + 1] = line
      if marker and marker:sub(1, 1) == fence:sub(1, 1) and #marker >= #fence and vim.trim(rest) == "" then
        fence = nil
      end
    elseif marker and (marker:sub(1, 1) == "~" or not rest:find("`", 1, true)) then
      wrapped[#wrapped + 1] = line
      fence = marker
    elseif vim.fn.strdisplaywidth(line, 4) <= width then
      wrapped[#wrapped + 1] = line
      link_rows[#wrapped] = links and links[index]
    else
      local parts = display_text.wrap(line, width)
      if links and links[index] then
        for row, spans in pairs(markdown_links.wrap_spans(line, parts, links[index])) do
          link_rows[#wrapped + row] = spans
        end
      end
      vim.list_extend(wrapped, parts)
    end
  end
  return wrapped, link_rows
end

---@param window_width integer
---@return integer
function M.inner_width(window_width)
  return math.max(4, math.min(M.box_max_inner_width, window_width - 8))
end

local function top_border(text, inner_width, style, continuation, thread)
  local marker = thread and (thread.folded and " ▸ " or " ▾ ") or ""
  local count = thread and thread.message_count > 0 and (" " .. thread.message_count .. " ") or ""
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

local function bottom_border(inner_width, style)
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
  local body_prefix = pad .. "│ "
  local body_column = desc.markdown and vim.fn.strdisplaywidth(body_prefix) or 0
  local inner_width = M.inner_width(tonumber(win_width) or 80)
  if desc.thread then
    local count_width = desc.thread.message_count > 0 and #tostring(desc.thread.message_count) + 2 or 0
    inner_width = math.max(inner_width, count_width + 6)
  end
  local content_width = math.max(1, inner_width - 2)

  ---@type { text?: string, hl?: string, divider?: boolean, markdown?: boolean, links?: ForgeMarkdownLinkSpan[], starts_body?: boolean, status?: {text: string, group: string}[] }[]
  local content = {}
  local function append_body(lines, project_links)
    local wrapped, link_rows = M.wrap_body(lines, content_width, desc.markdown, project_links)
    for index, line in ipairs(wrapped) do
      content[#content + 1] = { text = line, hl = style.body, markdown = desc.markdown,
        starts_body = index == 1, links = link_rows and link_rows[index] }
      if desc.markdown then inner_width = math.max(inner_width, vim.fn.strdisplaywidth(line, body_column) + 2) end
    end
  end
  append_body(desc.body_lines or {})
  local reply_content_start
  local reply_start_list = {}
  for _, reply in ipairs(desc.replies or {}) do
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
    else append_body(reply.body_lines or {}, true) end
  end
  if desc.stale_note then
    content[#content + 1] = { text = "", hl = style.body }
    for _, line in ipairs(display_text.wrap(desc.stale_note, content_width)) do
      content[#content + 1] = { text = line, hl = style.stale }
    end
  end

  local box_lines = {}
  box_lines.markdown_rows = {}
  box_lines.status_rows = {}
  box_lines.link_rows = {}
  box_lines.inner_width = inner_width
  box_lines[#box_lines + 1] = top_border(desc.heading, inner_width, style, desc.continuation, desc.thread)
  if desc.thread and desc.thread.folded then
    box_lines[#box_lines + 1] = bottom_border(inner_width, style)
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
      local row_width = vim.fn.strdisplaywidth(row.text, body_column)
      local fill = (" "):rep(math.max(inner_width - row_width - 2, 0))
      if row.markdown then
        box_lines.markdown_rows[#box_lines + 1] = {
          first_col = #body_prefix, end_col = #body_prefix + #row.text, starts_body = row.starts_body,
        }
        box_lines.link_rows[#box_lines + 1] = row.links
      end
      box_lines[#box_lines + 1] = {
        { body_prefix, style.border },
        { row.text .. fill, row.hl },
        { " │", style.border },
      }
    end
  end
  box_lines[#box_lines + 1] = bottom_border(inner_width, style)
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
