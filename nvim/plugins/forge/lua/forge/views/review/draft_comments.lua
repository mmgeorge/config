local M = {}

local comment_box = require("forge.render.comment_box")
local markdown_preview = require("forge.render.markdown_preview")
local comment_editor = require("forge.render.comment_editor")
local notifications = require("forge.infra.notifications")
local editable = require("forge.editable")

local namespace = vim.api.nvim_create_namespace("ForgeDraftComments")
local blank_cursor_keys = vim.api.nvim_create_namespace("ForgeDraftCommentCursorInput")

---@class ForgeDraftComment
---@field attachments? string[]
---@field id integer|string
---@field parent_id string? Earlier editable message in the same conversation.
---@field source_line integer
---@field source_label? string Display label for the anchor.
---@field end_source_line integer
---@field body string
---@field diff? ForgeDiffExcerpt
---@field thread_context? string Discussion captured with review feedback.
---@field review? ForgePlanReviewComment Captured review timeline content.
---@field message? ForgeInlineMessageAddress
---@field focused boolean?
---@field new boolean?
---@field readonly boolean?
---@field folded? boolean
---@field transient boolean? Card the view supplies and replaces itself. Captures and the modified state leave it out.
---@field walkthrough_step? integer
---@field walkthrough_version? string
---@field walkthrough_label? string
---@field kind string? Opaque workflow tag retained in explicit captures.
---@field heading string? Per-comment heading overrides the view default.
---@field replies ForgeCommentBoxReply[]?
---@field replies_body string? Restricts replies to the parent body they answer.
---@field replies_attachments? string[]

---@class ForgeDraftCommentCapture
---@field attachments? string[]
---@field id string
---@field parent_id string? Parent message when the captured draft is a follow-up.
---@field source {start_line: integer, end_line: integer, body: string, diff?: ForgeDiffExcerpt, thread_context?: string, review?: ForgePlanReviewComment}
---@field kind string?

---@class ForgeDraftCommentRange
---@field folded? boolean The message or its entire thread is collapsed.
---@field inner_width? integer Interior width of a virtually framed card.
---@field reply_index integer?
---@field reply_start_list integer[]?
---@field annotation ForgeDraftComment
---@field compact boolean
---@field first_row integer
---@field last_row integer
---@field header_mark integer?
---@field footer_mark integer?
---@field border_mark? integer Display anchor of the expanded thread's virtual footer.
---@field reply_mark integer?
---@field reply_start_row integer?
---@field readonly boolean?

---@class ForgeDraftCommentState
---@field buf integer
---@field win integer
---@field source_lines string[]
---@field source_provider? fun(width: integer): ForgeDraftSourceRow[]
---@field annotation_list ForgeDraftComment[]
---@field source_message table<integer, ForgeDraftComment> Read-only thread roots owned by the source.
---@field source_mark { mark: integer, source_line: integer, source_index: integer, annotation_anchor?: boolean }[]
---@field range_list ForgeDraftCommentRange[]
---@field group integer
---@field rendering boolean
---@field generation integer?
---@field namespace integer
---@field readonly boolean
---@field heading string
---@field source_label fun(annotation: ForgeDraftComment): string
---@field baseline ForgeDraftCommentCapture[]
---@field before_render? fun(buf: integer, win: integer?): boolean? True when the owner restores each window after painting.
---@field after_render? fun(buf: integer, win: integer?, projection: ForgeDraftCommentProjection)
---@field guard? table
---@field guard_source boolean
---@field reposition_input? fun()
---@field folded_thread table<string, boolean>
---@field message_fold_key? fun(annotation: ForgeDraftComment): string?
---@field folded_message table<string, boolean>
---@field blank_cursor? {window: integer, virtualedit: string}
---@field popup_input boolean
---@field standalone boolean
---@field full_width boolean
---@field markdown boolean
---@field preview table<string, {source: string, profile: table, suggestion?: ForgeSuggestionContext, result?: ForgeMarkdownPreview, controller?: ForgeDiffController, loading?: boolean, failed?: boolean}>
---@field preview_redraw boolean?
---@field preview_row? table<integer, ForgeCommentPreviewRow> Rebuilt each render from zero-based buffer rows.
---@field sync_editability? fun() Preserve the embedding document's edit and modified state.
---@field thread_fold_changed? fun(root: ForgeDraftComment, collapsed: boolean)

---@class ForgeDraftSourceRow
---@field id string
---@field text string
---@field display_text? string Projected text when the canonical source uses different bytes.
---@field display_indent? integer Presentation whitespace excluded from canonical source columns.
---@field walkthrough_file? string Block that owns a walkthrough card.
---@field source_line integer
---@field segments? table[]
---@field fold_id? string
---@field default_folded? boolean
---@field ancestor_ids? string[]
---@field annotation_anchor? boolean
---@field hidden? boolean
---@field omit_text? boolean Omit the source text while retaining its anchored comment cards.
---@field hide_annotations? boolean A collapsed heading retains its text but not its attached threads.

---@class ForgeDraftCommentOptions
---@field baseline? ForgeDraftCommentCapture[]
---@field focused_id? integer|string Retains the focused annotation during a source update.
---@field readonly? boolean
---@field thread_fold_changed? fun(root: ForgeDraftComment, collapsed: boolean)
---@field heading? string
---@field source_label? fun(annotation: ForgeDraftComment): string
---@field source_provider? fun(width: integer): ForgeDraftSourceRow[]
---@field source_message? table<integer, ForgeDraftComment> Read-only thread roots keyed by source line.
---@field before_render? fun(buf: integer, win: integer?): boolean? True when the owner restores each window after painting.
---@field after_render? fun(buf: integer, win: integer?, projection: ForgeDraftCommentProjection)
---@field guard_source? boolean
---@field folded_thread? table<string, boolean> Local fold choices keyed by root message ID.
---@field message_fold_key? fun(annotation: ForgeDraftComment): string? Return a stable key to fold this message independently.
---@field folded_message? table<string, boolean> Local choices for independently folded messages.
---@field popup_input? boolean Keep annotations boxed during navigation and composition.
---@field standalone? boolean Draw a conversation at the left edge with only its own message headings.
---@field full_width? boolean Use the entire text area for the thread frame.
---@field markdown? boolean Render Markdown in compact bodies and read-only replies.
---@field sync_editability? fun()

---@type table<integer, ForgeDraftCommentState>
local state_by_buf = {}

---@param state ForgeDraftCommentState
---@return integer?
local function displayed_window(state)
  if state.win > 0 and vim.api.nvim_win_is_valid(state.win) and vim.api.nvim_win_get_buf(state.win) == state.buf then
    return state.win
  end
  local win = vim.fn.bufwinid(state.buf)
  if win and win > 0 and vim.api.nvim_win_is_valid(win) then
    state.win = win
    return win
  end
  return nil
end

---The projected comment rows occupy one buffer shared by every displaying split.
---@param buf integer
---@param win integer?
---@return integer
local function thread_width(buf, win)
  local usable = comment_editor.display_width(win, buf)
  for _, split in ipairs(vim.fn.win_findbuf(buf)) do
    if vim.api.nvim_win_get_config(split).relative == "" then
      usable = math.min(usable, comment_editor.display_width(split, buf))
    end
  end
  return usable + 1
end

---Capture display rules at the shared card's interior width.
---@param state ForgeDraftCommentState
---@return table?
function M.thread_profile(state)
  local win = displayed_window(state)
  if not win then return end
  local profile = require("forge.width").capture(win)
  profile.columns = math.max(1, comment_box.inner_width(thread_width(state.buf, win), state) - 2)
  return profile
end

---@param state ForgeDraftCommentState
---@param modifiable boolean
local function set_modifiable(state, modifiable)
  if vim.api.nvim_buf_is_valid(state.buf) then vim.bo[state.buf].modifiable = modifiable end
end

---@param state ForgeDraftCommentState
---@param mark integer?
---@return integer?
local function mark_row(state, mark)
  if not mark then return nil end
  local position = vim.api.nvim_buf_get_extmark_by_id(state.buf, namespace, mark, {})
  return #position > 0 and position[1] or nil
end

---@param state ForgeDraftCommentState
---@param range ForgeDraftCommentRange
---@return integer?, integer?
local function full_range_rows(state, range)
  return mark_row(state, range.header_mark), mark_row(state, range.footer_mark)
end

---@param state ForgeDraftCommentState
---@param range ForgeDraftCommentRange
local function sync_range_body(state, range)
  if range.compact or range.readonly then return end
  local header_row, footer_row = full_range_rows(state, range)
  if not header_row or not footer_row or footer_row <= header_row then return end
  local body_lines = vim.api.nvim_buf_get_lines(state.buf, header_row + 1, footer_row, false)
  range.annotation.body = table.concat(body_lines, "\n")
end

---@param state ForgeDraftCommentState
local function sync_focused_body(state)
  if state.guard and state.guard.native and state.guard.native.rejecting then return end
  for _, range in ipairs(state.range_list) do
    if range.annotation.focused then sync_range_body(state, range) end
  end
end

---@param state ForgeDraftCommentState
---@param row integer
---@return ForgeDraftComment?, ForgeDraftCommentRange?
---@return boolean? readonly_reply
local function annotation_at_row(state, row)
  for index = #state.range_list, 1, -1 do
    local range = state.range_list[index]
    local header_row, footer_row = full_range_rows(state, range)
    if header_row and footer_row and row >= header_row and row <= footer_row then
      local reply_row = range.reply_mark and mark_row(state, range.reply_mark)
      return range.annotation, range, range.readonly or reply_row and row >= reply_row or false
    end
  end
  return nil, nil
end

---@param annotation ForgeDraftComment
---@return ForgeDraftCommentCapture
local function capture_annotation(annotation)
  return { id = tostring(annotation.id), kind = annotation.kind, parent_id = annotation.parent_id,
    attachments = annotation.attachments and vim.deepcopy(annotation.attachments), source = {
    start_line = annotation.source_line, end_line = annotation.end_source_line, body = annotation.body,
    diff = annotation.diff, thread_context = annotation.thread_context, review = annotation.review } }
end

M.capture_annotation = capture_annotation

--- Capture every comment the user can save, which leaves out the view's transient cards.
---@param state ForgeDraftCommentState
---@return ForgeDraftCommentCapture[]
local function capture_list(state)
  local captured = {}
  for _, annotation in ipairs(state.annotation_list) do
    if not annotation.transient then captured[#captured + 1] = capture_annotation(annotation) end
  end
  return captured
end

---@param state ForgeDraftCommentState
---@param row integer
---@return integer?
local function source_line_at_row(state, row, annotation_anchor)
  for _, record in ipairs(state.source_mark) do
    if mark_row(state, record.mark) == row
      and (not annotation_anchor or record.annotation_anchor ~= false) then return record.source_line end
  end
end

---@param state ForgeDraftCommentState
---@param first_row integer
---@param last_row integer
---@return integer?, integer?
local function source_range_at_rows(state, first_row, last_row)
  local start_source_line = nil
  local end_source_line = nil
  for row = math.min(first_row, last_row), math.max(first_row, last_row) do
    local source_line = source_line_at_row(state, row, true)
    if source_line then
      start_source_line = math.min(start_source_line or source_line, source_line)
      end_source_line = math.max(end_source_line or source_line, source_line)
    end
  end
  return start_source_line, end_source_line
end

---@param annotation ForgeDraftComment
---@return string
local function annotation_line_label(annotation)
  if annotation.diff then return annotation.diff.caption end
  if annotation.source_line == annotation.end_source_line then
    return "line " .. tostring(annotation.source_line)
  end
  return ("lines %d-%d"):format(annotation.source_line, annotation.end_source_line)
end

---@param segmented_line string[][]
---@return string, { start_col: integer, end_col: integer, hl: string }[]
local function flatten_segmented_line(segmented_line)
  local text = ""
  local highlight_list = {}
  for _, segment in ipairs(segmented_line) do
    local segment_text = segment[1]
    local start_col = #text
    text = text .. segment_text
    if segment[2] and segment_text ~= "" then
      highlight_list[#highlight_list + 1] = {
        start_col = start_col,
        end_col = #text,
        hl = segment[2],
      }
    end
  end
  return text, highlight_list
end

---@param state ForgeDraftCommentState
---@param annotation_id integer|string
---@return ForgeDraftComment?
local function find_annotation(state, annotation_id)
  for _, annotation in ipairs(state.annotation_list) do
    if tostring(annotation.id) == tostring(annotation_id) then return annotation end
  end
  for _, message in pairs(state.source_message) do
    if message.id == annotation_id then return message end
  end
end

local function thread_parent(state, annotation)
  if annotation.parent_id then return find_annotation(state, annotation.parent_id) end
  local source = state.source_message[annotation.source_line]
  if source ~= annotation and annotation.source_line == annotation.end_source_line then return source end
end

--- Resolve the shared focus owner for a conversation without changing source identity.
local function thread_root(state, annotation)
  for _ = 1, #state.annotation_list + 1 do
    local parent = thread_parent(state, annotation)
    if not parent then return annotation end
    annotation = parent
  end
  error("cyclic comment thread")
end

local function focus_thread(state, annotation)
  local root = thread_root(state, annotation)
  state.folded_thread[tostring(root.id)] = false
  for _, candidate in ipairs(state.annotation_list) do
    candidate.focused = thread_root(state, candidate) == root
    local key = candidate.focused and state.message_fold_key and state.message_fold_key(candidate)
    if key then state.folded_message[key] = nil end
  end
end

---@param state ForgeDraftCommentState
---@param annotation ForgeDraftComment
local function remove_annotation(state, annotation)
  for _, candidate in ipairs(state.annotation_list) do
    if candidate.parent_id == tostring(annotation.id) then
      notifications.error("Remove follow-ups before deleting their parent", "Forge comments")
      return
    end
  end
  for index, candidate in ipairs(state.annotation_list) do
    if candidate == annotation then
      table.remove(state.annotation_list, index)
      return
    end
  end
end

---@class ForgeDraftCommentRenderTarget
---@field preserve_window? integer Window whose reading position follows background text edits.
---@field annotation_id integer|string|nil
---@field reply_index integer?
---@field source_line integer?

---@class ForgeCommentPreviewRow
---@field id string
---@field source_row integer
---@field gutter? {text: string, column: integer}

---@class ForgeDraftCommentProjection
---@field line_list string[]
---@field source_row_by_line table<integer, integer>
---@field range_list ForgeDraftCommentRange[]
---@field frame_mark {row: integer, col: integer, options: vim.api.keyset.set_extmark}[]
---@field compact_highlight_list { row: integer, start_col: integer, end_col: integer, hl: string }[]
---@field source_highlight_list { row: integer, start_col: integer, end_col: integer, hl: string }[]
---@field source_record_list { row: integer, source_line: integer, source_index: integer }[]
---@field line_meta_list table[]
---@field preview_row table<integer, ForgeCommentPreviewRow> Zero-based buffer row to its preview block row.

---@param frame? table[] Inline chunks starting with the card's left border.
---@param fragment? ForgeRowFragment
local function add_preview_marks(projection, row, preview, source_row, prefix, frame, fragment)
  if not preview or not preview.block.text[source_row + 1] then return end
  projection.preview_row[row] = { id = preview.block.id, source_row = source_row }
  fragment = fragment or { offset = 0, length = #preview.block.text[source_row + 1] }
  for _, mark in ipairs(markdown_preview.marks(preview, source_row, row, prefix, fragment)) do
    -- Separate inline marks at byte zero can put the gutter outside the card.
    if frame and mark.column == 0 and mark.options.virt_text_pos == "inline" then
      vim.list_extend(frame, mark.options.virt_text)
    else
      projection.frame_mark[#projection.frame_mark + 1] = { row = row, col = mark.column, options = mark.options }
    end
  end
end

--- Keep only the body in the buffer. Virtual lines draw headings and the footer,
--- and virtual text draws the side borders outside the native selection.
---@param projection ForgeDraftCommentProjection
---@param box ForgeCommentBoxLines
---@param ancestors string[]
---@param continuation boolean?
---@return integer[] reply_rows
local function append_card(projection, box, ancestors, continuation)
  local marks = projection.frame_mark
  if continuation then table.remove(marks) end -- Replace the previous footer with the shared heading.
  local reply_rows = {}
  local headings = {}
  local first_body_row = #projection.line_list
  for index, segments in ipairs(box) do
    local span = box.body_rows[index]
    local body_length = span and span.end_col - span.first_col or box.status_rows[index]
    if body_length then
      local row = #projection.line_list
      local body = {}
      local column = 0
      for segment_index = 2, #segments - 1 do
        local segment = segments[segment_index]
        local text = segment[1]:sub(1, body_length - column)
        if text == "" then break end
        local finish = column + #text
        body[#body + 1] = text
        marks[#marks + 1] = { row = row, col = column, options = { end_col = finish, hl_group = segment[2],
          priority = vim.hl.priorities.syntax - 1 } }
        column = finish
      end
      projection.line_list[row + 1] = table.concat(body)
      projection.line_meta_list[row + 1] = { ancestor_ids = ancestors }
      local frame = { segments[1] }
      if span then add_preview_marks(projection, row, span.preview, span.source_row, 0, frame, span.fragment) end
      if #frame > 1 then
        local chunks = {}
        for index = 2, #frame do chunks[#chunks + 1] = frame[index][1] end
        projection.preview_row[row].gutter = { text = table.concat(chunks), column = vim.fn.strdisplaywidth(frame[1][1]) }
      end
      if #headings > 0 then
        marks[#marks + 1] = { row = row, col = 0, options = { virt_lines = headings, virt_lines_above = true } }
        headings = {}
      end
      if (not span or span.starts_body) and row > first_body_row then reply_rows[#reply_rows + 1] = row end
      marks[#marks + 1] = { row = row, col = 0, options = { virt_text = frame,
        virt_text_pos = "inline", right_gravity = false } }
      marks[#marks + 1] = { row = row, col = body_length, options = { virt_text = { { "│", segments[#segments][2] } },
        virt_text_win_col = box.margin + 1 + box.inner_width } }
    elseif index < #box then
      headings[#headings + 1] = segments
    else
      marks[#marks + 1] = { row = #projection.line_list - 1, col = 0, options = { virt_lines = { segments } } }
    end
  end
  return reply_rows
end

---@param suggestion? ForgeSuggestionContext Thread requests that let a reply's suggestion fence render a preview.
local function preview_body(state, annotation, part, source, profile, width, used, suggestion)
  if not state.markdown or source == "" then return nil end
  local id = ("comment:%d:%s:%s"):format(state.buf, annotation.id, part)
  profile = vim.tbl_extend("force", profile, { columns = width })
  local previous = state.preview[id]
  used[id] = true
  if previous and previous.source == source and vim.deep_equal(previous.profile, profile)
    and vim.deep_equal(previous.suggestion, suggestion) then
    return previous.result
  end
  if previous and previous.controller then previous.controller:close() end
  local pending = { source = source, profile = profile, suggestion = suggestion, loading = true }
  state.preview[id] = pending
  local function publish(result, failure)
    vim.schedule(function()
      if state_by_buf[state.buf] ~= state or state.preview[id] ~= pending then return end
      pending.loading = false
      if failure then
        pending.failed = true
        notifications.error(failure, "Forge comment preview")
        return
      end
      if pending.result and result then
        local choices = {}
        for _, fold in ipairs(pending.result.block.metadata.fold or {}) do
          if fold.id then choices[fold.id] = fold.closed end
        end
        for _, fold in ipairs(result.block.metadata.fold or {}) do
          if choices[fold.id] ~= nil then fold.closed = choices[fold.id] end
        end
      end
      pending.result = result
      if not state.preview_redraw then
        state.preview_redraw = true
        vim.schedule(function()
          state.preview_redraw = false
          if state_by_buf[state.buf] == state then M.update(state.buf, {}) end
        end)
      end
    end)
  end
  if suggestion then
    local sequence = 0
    pending.controller = require("forge.shared.diff_view").attach({
      document = id, instance_id = id, buffer = state.buf,
      revision = function() return pending.result and pending.result.generation or 0 end,
      next_sequence = function() sequence = sequence + 1 return sequence end,
      detach = function() markdown_preview.invalidate(id) end,
      recover = function() pending.failed = true end,
      send = function(input, done)
        local function receive(result, failure)
          publish(result, failure)
          vim.schedule(function()
            done({ sequence = input.sequence, revision = result and result.generation or input.revision, failure = failure })
          end)
        end
        local preview = pending.result.suggestion
        for _, section in ipairs(pending.result.block.metadata.section or {}) do
          if preview and section.id == preview.target and section.more then
            pending.loading = true
            local context = vim.tbl_extend("force", suggestion, { pages = section.revision + 1, base = pending.result.generation })
            markdown_preview.request(id, source, profile, receive, nil, context)
            return
          end
        end
        done({ sequence = input.sequence, revision = input.revision })
      end,
    })
  end
  markdown_preview.request(id, source, profile, publish, publish, suggestion)
end

local function release_previews(state)
  for id, entry in pairs(state.preview) do
    if entry.controller then entry.controller:close() else markdown_preview.invalidate(id) end
  end
end

---Demand only visible or nearby boundaries. All windows share the card's pending request.
local function observe_previews(state)
  if state_by_buf[state.buf] ~= state or not state.preview_row or state.rendering then return end
  local diff = require("forge.shared.diff_view")
  for _, window in ipairs(vim.fn.win_findbuf(state.buf)) do
    local first, last = diff.viewport(window)
    for row = first - 1, last - 1 do
      local mapped = state.preview_row[row]
      local entry = mapped and state.preview[mapped.id]
      local result = entry and entry.result
      if result and result.suggestion and entry.controller and not entry.loading and not entry.failed
        and mapped.source_row == result.suggestion.rows["end"] - 1
        and diff.boundary(result.block.metadata, result.suggestion.target) == mapped.source_row then
        entry.controller:viewport(window, { { kind = "demand",
          node = { id = result.suggestion.target, generation = result.generation },
          loaded_rows = result.suggestion.rows["end"] - result.suggestion.rows.start } })
      end
    end
  end
end

---@param state ForgeDraftCommentState
---@param width integer
---@param window integer?
---@return ForgeDraftCommentProjection
local function build_projection(state, width, window)
  local projection = {
    line_list = {},
    source_row_by_line = {},
    range_list = {},
    compact_highlight_list = {},
    frame_mark = {},
    source_highlight_list = {},
    source_record_list = {},
    line_meta_list = {},
    preview_row = {},
  }
  local used_preview = {}
  local profile = state.markdown and require("forge.width").capture(window or vim.api.nvim_get_current_win()) or {}
  local annotation_by_source = {}
  local source_count = math.max(1, #state.source_lines)
  local source_row_list = {}
  if state.source_provider then
    source_row_list = state.source_provider(width) or {}
    -- Projected sources can omit a folded file, including the final annotated rows.
    for _, annotation in ipairs(state.annotation_list) do
      source_count = math.max(source_count, tonumber(annotation.end_source_line) or 1)
    end
    for _, source_row in ipairs(source_row_list) do
      source_count = math.max(source_count, tonumber(source_row.source_line) or 1)
    end
  else
    for source_line = 1, source_count do
      source_row_list[#source_row_list + 1] = {
        id = ("source:%d"):format(source_line),
        text = state.source_lines[source_line] or "",
        source_line = source_line,
        ancestor_ids = {},
      }
    end
  end
  local annotation_row_by_source = {}
  for source_index, source_row in ipairs(source_row_list) do
    if source_row.annotation_anchor ~= false then
      annotation_row_by_source[tonumber(source_row.source_line) or source_index] = source_index
    end
  end
  local thread, roots = {}, {}
  for _, message in pairs(state.source_message) do
    thread[message] = { message }
    roots[#roots + 1] = message
  end
  for _, annotation in ipairs(state.annotation_list) do
    local root = thread_root(state, annotation)
    if root == annotation then roots[#roots + 1] = annotation end
    thread[root] = thread[root] or {}
    table.insert(thread[root], annotation)
  end
  local ordered, header = {}, {}
  for _, root in ipairs(roots) do
    local messages = thread[root]
    local folded = state.folded_thread[tostring(root.id)] == true
    if state.popup_input or folded then
      local authored = state.source_message[root.source_line] == root
      header[root] = { folded = folded, message_count = #messages - (authored and 1 or 0) }
    end
    if folded then
      ordered[#ordered + 1] = root
    else
      vim.list_extend(ordered, messages)
    end
  end
  for _, annotation in ipairs(ordered) do
    annotation.source_line = math.max(1, math.min(tonumber(annotation.source_line) or 1, source_count))
    annotation.end_source_line =
      math.max(annotation.source_line, math.min(tonumber(annotation.end_source_line) or annotation.source_line, source_count))
    annotation_by_source[annotation.end_source_line] = annotation_by_source[annotation.end_source_line] or {}
    table.insert(annotation_by_source[annotation.end_source_line], annotation)
  end

  for source_index, source_row in ipairs(source_row_list) do
    if not source_row.hidden then
    local source_line = math.max(1, math.min(tonumber(source_row.source_line) or 1, source_count))
    if not source_row.omit_text then
      local row = #projection.line_list
      if projection.source_row_by_line[source_line] == nil then projection.source_row_by_line[source_line] = row end
      projection.line_list[#projection.line_list + 1] = string.rep(" ", source_row.display_indent or 0) .. (source_row.display_text or source_row.text or "")
      projection.line_meta_list[#projection.line_list] = vim.deepcopy(source_row)
      projection.source_record_list[#projection.source_record_list + 1] = {
        row = row,
        source_line = source_line,
        source_index = source_index,
      }
      local text_offset = 0
      for _, segment in ipairs(source_row.segments or {}) do
        local segment_text = segment[1] or ""
        if segment[2] and segment_text ~= "" then
          projection.source_highlight_list[#projection.source_highlight_list + 1] = {
            row = row,
            start_col = text_offset,
            end_col = text_offset + #segment_text,
            hl = segment[2],
          }
        end
        text_offset = text_offset + #segment_text
      end
    end
    local anchors_annotation = annotation_row_by_source[source_line] == source_index
    if anchors_annotation and not source_row.hide_annotations then
      for _, annotation in ipairs(annotation_by_source[source_line] or {}) do
      local first_row = #projection.line_list
      local source_message = state.source_message[source_line] == annotation
      local heading = annotation.heading or state.heading
      local thread_header = header[annotation]
      local folded = thread_header and thread_header.folded or false
      local key = state.message_fold_key and state.message_fold_key(annotation)
      local collapsed = key and state.folded_message[key] or false
      local replies = annotation.replies
      if annotation.replies_body and (annotation.replies_body ~= annotation.body
        or not vim.deep_equal(annotation.replies_attachments or {}, annotation.attachments or {})) then replies = nil end
      local body_preview, reply_preview = nil, {}
      if state.markdown and not folded then
        local content_width = annotation.focused and width or comment_box.inner_width(width + 1, state) - 2
        if not annotation.focused then
          body_preview = preview_body(state, annotation, "body", annotation.body, profile, content_width, used_preview)
        end
        for index, reply in ipairs(replies or {}) do
          if reply.preview then
            reply_preview[index] = reply.preview
          elseif not reply.status and not reply.literal then
            reply_preview[index] = preview_body(state, annotation, "reply:" .. index,
              table.concat(reply.body_lines or {}, "\n"), profile, content_width, used_preview, reply.suggestion)
          end
        end
      end
      local reply_start_row, reply_start_list, inner_width
      local previous = projection.range_list[#projection.range_list]
      local shared_divider = thread_parent(state, annotation) and previous
        and previous.compact == not annotation.focused
        and thread_root(state, previous.annotation) == thread_root(state, annotation)
      local virtual_frame = state.popup_input and not annotation.focused
      if shared_divider and not virtual_frame then first_row = #projection.line_list - 1 end
      if annotation.focused and not folded then
        local heading_row = shared_divider and #projection.line_list or #projection.line_list + 1
        projection.line_list[heading_row] = comment_editor.rule_line(
          " " .. heading .. " ",
          " " .. (annotation.source_label or state.source_label(annotation)) .. " ",
          width
        )
        projection.line_meta_list[heading_row] = {
          ancestor_ids = vim.deepcopy(source_row.ancestor_ids or {}),
        }
        for _, body_line in ipairs(vim.split(annotation.body, "\n", { plain = true })) do
          projection.line_list[#projection.line_list + 1] = body_line
          projection.line_meta_list[#projection.line_list] = {
            ancestor_ids = vim.deepcopy(source_row.ancestor_ids or {}),
          }
        end
        projection.line_list[#projection.line_list + 1] = comment_editor.footer_line(width)
        projection.line_meta_list[#projection.line_list] = {
          ancestor_ids = vim.deepcopy(source_row.ancestor_ids or {}),
        }
      else
        local descriptor = {
          id = annotation.id,
          anchor = { line = source_line },
          heading = " " .. ((source_message or state.standalone) and heading
            or heading .. " • " .. (annotation.source_label or state.source_label(annotation))) .. " ",
          standalone = state.standalone,
          full_width = state.full_width,
          body_lines = vim.split(annotation.body, "\n", { plain = true }),
          body_folded = collapsed,
          readonly = annotation.readonly == true,
          replies = replies,
          continuation = shared_divider,
          preview = body_preview,
          reply_preview = reply_preview,
          thread = thread_header,
        }
        local box_lines = comment_box.build_box_lines(descriptor, width + 1)
        if folded then
          projection.line_list[first_row + 1] = ""
          projection.line_meta_list[first_row + 1] = { ancestor_ids = source_row.ancestor_ids or {} }
          projection.frame_mark[#projection.frame_mark + 1] = { row = first_row, col = 0,
            options = { virt_text = box_lines[1], virt_text_pos = "inline", right_gravity = false } }
          projection.frame_mark[#projection.frame_mark + 1] = { row = first_row, col = 0,
            options = { virt_lines = { box_lines[2] } } }
          inner_width = box_lines.inner_width
        elseif virtual_frame then
          inner_width = box_lines.inner_width
          reply_start_list = append_card(projection, box_lines, source_row.ancestor_ids or {}, shared_divider)
          reply_start_row = reply_start_list[1]
        else
          reply_start_row = box_lines.reply_start_row and first_row + box_lines.reply_start_row
          reply_start_list = {}
          for _, reply_row in ipairs(box_lines.reply_start_list or {}) do
            reply_start_list[#reply_start_list + 1] = first_row + reply_row
          end
          if shared_divider then
            for index = #projection.compact_highlight_list, 1, -1 do
              if projection.compact_highlight_list[index].row == first_row then
                table.remove(projection.compact_highlight_list, index)
              end
            end
          end
          for index, segmented_line in ipairs(box_lines) do
            local text, highlight_list = flatten_segmented_line(segmented_line)
            local row = shared_divider and index == 1 and first_row or #projection.line_list
            projection.line_list[row + 1] = text
            local span = box_lines.body_rows[index]
            if span then
              add_preview_marks(projection, row, span.preview, span.source_row, span.first_col, nil, span.fragment)
            end
            projection.line_meta_list[row + 1] = {
              ancestor_ids = vim.deepcopy(source_row.ancestor_ids or {}),
            }
            for _, highlight in ipairs(highlight_list) do
              projection.compact_highlight_list[#projection.compact_highlight_list + 1] = {
                row = row,
                start_col = highlight.start_col,
                end_col = highlight.end_col,
                hl = highlight.hl,
              }
            end
          end
        end
      end
      if source_message then
        projection.source_row_by_line[source_line] = first_row
        projection.line_meta_list[first_row + 1].annotation_anchor = false
        projection.line_meta_list[first_row + 1].walkthrough_file = source_row.walkthrough_file
        projection.source_record_list[#projection.source_record_list + 1] = {
          row = first_row, source_line = source_line, source_index = source_index,
        }
      end
      projection.range_list[#projection.range_list + 1] = {
        annotation = annotation,
        compact = not annotation.focused,
        inner_width = inner_width,
        folded = folded or collapsed,
        first_row = first_row,
        last_row = #projection.line_list - 1,
        reply_start_row = reply_start_row,
        reply_start_list = reply_start_list,
      }
      if annotation.focused then
        for reply_index, reply in ipairs(replies or {}) do
          local first_reply_row = #projection.line_list - 1
          projection.line_list[#projection.line_list] = comment_editor.rule_line(" " .. reply.heading .. " ", "", width)
          local preview = reply_preview[reply_index]
          local reply_lines = comment_box.wrap_body(reply.status and { comment_box.status_text(reply.status) }
            or reply.body_lines or {}, width, preview)
          for index, line in ipairs(reply_lines) do
            projection.line_list[#projection.line_list + 1] = line
            projection.line_meta_list[#projection.line_list] = { ancestor_ids = vim.deepcopy(source_row.ancestor_ids or {}) }
            add_preview_marks(projection, #projection.line_list - 1, preview, index - 1, 0)
          end
          projection.line_list[#projection.line_list + 1] = comment_editor.footer_line(width)
          projection.line_meta_list[#projection.line_list] = { ancestor_ids = vim.deepcopy(source_row.ancestor_ids or {}) }
          projection.range_list[#projection.range_list + 1] = { annotation = annotation, compact = false,
            readonly = true, reply_index = reply_index, first_row = first_reply_row, last_row = #projection.line_list - 1 }
        end
      end
      end
    end
  end
  end
  for id in pairs(state.preview) do
    if not used_preview[id] then
      local entry = state.preview[id]
      state.preview[id] = nil
      if entry.controller then entry.controller:close() else markdown_preview.invalidate(id) end
    end
  end
  state.preview_row = projection.preview_row
  return projection
end

local function replace_rows(buffer, lines, change_list)
  for index = #change_list, 1, -1 do
    local change = change_list[index]
    local start = change[2] == 0 and change[1] or change[1] - 1
    local replacement = {}
    for row = change[3], change[3] + change[4] - 1 do replacement[#replacement + 1] = lines[row] end
    vim.api.nvim_buf_set_lines(buffer, start, start + change[2], false, replacement)
  end
end

---@param state ForgeDraftCommentState
---@param projection ForgeDraftCommentProjection
---@param mark_phase? fun(field: string)
---@param window integer?
local function apply_text(state, projection, mark_phase, window)
  local previous = vim.api.nvim_buf_get_lines(state.buf, 0, -1, false)
  local change_list = assert(vim.text.diff(table.concat(previous, "\n") .. "\n",
    table.concat(projection.line_list, "\n") .. "\n", { result_type = "indices", algorithm = "histogram" }))
  if mark_phase then mark_phase("text_diff_ms") end
  local cursor = window and #change_list > 0 and vim.api.nvim_win_get_cursor(window)
  local anchor = cursor and vim.api.nvim_buf_set_extmark(state.buf, namespace, cursor[1] - 1, cursor[2], { right_gravity = false })
  if #change_list > 0 and vim.bo[state.buf].readonly then
    -- Only the renderer may replace rows in a read-only view.
    vim.bo[state.buf].readonly = false
    local ok, failure = pcall(replace_rows, state.buf, projection.line_list, change_list)
    vim.bo[state.buf].readonly = true
    if not ok then error(failure) end
  else
    replace_rows(state.buf, projection.line_list, change_list)
  end
  if anchor and window then
    local position = vim.api.nvim_buf_get_extmark_by_id(state.buf, namespace, anchor, {})
    vim.api.nvim_buf_del_extmark(state.buf, namespace, anchor)
    if #position == 2 and vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == state.buf then
      local row = math.min(position[1] + 1, #projection.line_list)
      row = math.max(1, row)
      local column = math.min(position[2], #(projection.line_list[row] or ""))
      local current = vim.api.nvim_win_get_cursor(window)
      -- Even setting an unchanged cursor forces window layout. Neovim 0.13-dev crashed in
      -- decor_virt_lines here after a Plan Review answer repainted its Markdown cards.
      -- Correct only a displaced cursor, before installing the new virtual lines.
      if current[1] ~= row or current[2] ~= column then
        vim.api.nvim_win_set_cursor(window, { row, column })
      end
    end
  end
  if mark_phase then mark_phase("text_ms") end
end

---@param state ForgeDraftCommentState
---@param projection ForgeDraftCommentProjection
local function apply_marks(state, projection)
  state.source_mark = {}
  state.range_list = projection.range_list
  for _, record in ipairs(projection.source_record_list) do
    state.source_mark[#state.source_mark + 1] = {
      source_line = record.source_line,
      source_index = record.source_index,
      annotation_anchor = projection.line_meta_list[record.row + 1].annotation_anchor,
      mark = assert(vim.api.nvim_buf_set_extmark(state.buf, namespace, record.row, 0, {
        right_gravity = false,
      })),
    }
  end
  for _, highlight in ipairs(projection.source_highlight_list) do
    vim.api.nvim_buf_set_extmark(state.buf, namespace, highlight.row, highlight.start_col, {
      end_col = highlight.end_col,
      hl_group = highlight.hl,
    })
  end
  for _, mark in ipairs(projection.frame_mark) do
    local id = vim.api.nvim_buf_set_extmark(state.buf, namespace, mark.row, mark.col, mark.options)
    if mark.options.virt_lines and not mark.options.virt_lines_above then
      projection.line_meta_list[mark.row + 1].comment_footer = {
        namespace = namespace, id = id, lines = mark.options.virt_lines, anchor = mark.row,
      }
    end
  end
  for _, highlight in ipairs(projection.compact_highlight_list) do
    vim.api.nvim_buf_set_extmark(state.buf, namespace, highlight.row, highlight.start_col, {
      end_col = highlight.end_col,
      hl_group = highlight.hl,
      priority = vim.hl.priorities.syntax - 1,
    })
  end
  for _, range in ipairs(projection.range_list) do
    local border = projection.line_meta_list[range.last_row + 1].comment_footer
    range.border_mark = border and border.id
    range.header_mark = vim.api.nvim_buf_set_extmark(state.buf, namespace, range.first_row, 0, { right_gravity = false })
    range.footer_mark = vim.api.nvim_buf_set_extmark(state.buf, namespace, range.last_row, 0, { right_gravity = true })
    if range.reply_start_row then range.reply_mark = vim.api.nvim_buf_set_extmark(state.buf, namespace, range.reply_start_row, 0, { right_gravity = false }) end
    if not range.compact then
      range.header_mark = vim.api.nvim_buf_set_extmark(state.buf, namespace, range.first_row, 0, {
        right_gravity = false,
        line_hl_group = "ForgeReviewCommentBoxHeader",
      })
      range.footer_mark = vim.api.nvim_buf_set_extmark(state.buf, namespace, range.last_row, 0, {
        right_gravity = true,
        line_hl_group = "ForgeReviewCommentBoxHeader",
      })
      for row = range.first_row + 1, range.last_row - 1 do
        vim.api.nvim_buf_set_extmark(state.buf, namespace, row, 0, {
          line_hl_group = "ForgeReviewCommentBox",
        })
      end
    end
  end
  vim.bo[state.buf].modified = not vim.deep_equal(capture_list(state), state.baseline)
  state.generation = (state.generation or 0) + 1
end

---@param state ForgeDraftCommentState
---@param projection ForgeDraftCommentProjection
---@param target ForgeDraftCommentRenderTarget?
---@return integer?
local function target_row(state, projection, target)
  if target and target.annotation_id then
    local annotation = find_annotation(state, target.annotation_id)
    if annotation then
      for _, range in ipairs(projection.range_list) do
        if range.annotation == annotation and range.reply_index == target.reply_index then
          return annotation.focused and range.first_row + 1 or range.first_row
        end
      end
    end
  end
  return target and target.source_line and projection.source_row_by_line[target.source_line] or nil
end

---@param state ForgeDraftCommentState
local function release_blank_cursor(state)
  local owner = state.blank_cursor
  if not owner then return end
  state.blank_cursor = nil
  vim.on_key(nil, blank_cursor_keys)
  if vim.api.nvim_win_is_valid(owner.window) then
    local position = owner.window == vim.api.nvim_get_current_win() and vim.fn.getcurpos()
    vim.wo[owner.window].virtualedit = owner.virtualedit
    if position then vim.fn.cursor({ position[2], position[3], 0, position[5] }) end
  end
end

--- On an empty buffer line Neovim draws the cursor before inline virtual text.
--- Give that line a single virtual cursor position at the start of the card body.
---@param state ForgeDraftCommentState
local function align_blank_cursor(state)
  if not state.popup_input or vim.api.nvim_get_current_buf() ~= state.buf then return end
  local window = vim.api.nvim_get_current_win()
  local mode = vim.api.nvim_get_mode().mode
  if (mode == "n" or mode == "v" or mode == "V" or mode == "\22") and vim.api.nvim_get_current_line() == "" then
    local position = vim.fn.getcurpos()
    local start = { position[2] - 1, 0 }
    local marks = vim.api.nvim_buf_get_extmarks(state.buf, namespace, start, start, { type = "virt_text", details = true })
    for _, mark in ipairs(marks) do
      if mark[4].virt_text_pos == "inline" then
        local column = vim.fn.strdisplaywidth(mark[4].virt_text[1][1])
        if not state.blank_cursor then
          state.blank_cursor = { window = window, virtualedit = vim.wo[window].virtualedit }
          -- Native motions and operators must consume the real EOL, including when a
          -- single blank line is yanked. Reapply the display offset when input settles.
          vim.on_key(function() release_blank_cursor(state) end, blank_cursor_keys)
        end
        if vim.wo[window].virtualedit ~= "all" then vim.wo[window].virtualedit = "all" end
        if position[4] ~= column then vim.fn.cursor({ position[2], 1, column, position[5] }) end
        return
      end
    end
  end
  release_blank_cursor(state)
end

---@param state ForgeDraftCommentState
---@param win integer?
local function sync_cursor_modifiable(state, win)
  if state.sync_editability then state.sync_editability() return end
  local cursor_row = win and vim.api.nvim_win_get_cursor(win)[1] - 1 or -1
  local _, cursor_range, reply = annotation_at_row(state, cursor_row)
  local header_row, footer_row = nil, nil
  if cursor_range and not cursor_range.compact then
    header_row, footer_row = full_range_rows(state, cursor_range)
  end
  local allowed = not state.readonly and cursor_range and not reply and not cursor_range.annotation.readonly
    and header_row ~= nil and cursor_row > header_row and cursor_row < footer_row
  set_modifiable(state, allowed == true)
end

---@param state ForgeDraftCommentState
---@param target ForgeDraftCommentRenderTarget?
---@param mark_phase? fun(field: string)
local function render(state, target, mark_phase)
  if not vim.api.nvim_buf_is_valid(state.buf) then return end
  state.rendering = true
  if state.guard and state.guard.native then editable.applying(state.guard, true) end
  set_modifiable(state, true)
  local win = displayed_window(state)
  local restores_view = state.before_render and state.before_render(state.buf, win)
  vim.api.nvim_buf_clear_namespace(state.buf, namespace, 0, -1)
  local width = thread_width(state.buf, win) - 1
  local projection = build_projection(state, width, win)
  if mark_phase then mark_phase("comment_layout_ms") end
  apply_text(state, projection, mark_phase, not restores_view and target and target.preserve_window)
  apply_marks(state, projection)
  if mark_phase then mark_phase("comment_buffer_ms") end
  if state.guard_source then
    state.guard = state.guard or editable.new("plan-comment:" .. state.buf)
    local anchor = {}
    for _, range in ipairs(projection.range_list) do
      if not range.compact and not range.readonly and not range.annotation.readonly then
        local region = tostring(range.annotation.id)
        if not state.guard.region[region] then editable.register(state.guard, region, 0) end
        anchor[region] = { start = { row = range.first_row + 1, column = 0 },
          finish = { row = range.last_row, column = 0 } }
      end
    end
    for region in pairs(state.guard.region) do
      if not anchor[region] then state.guard.region[region] = nil end
    end
    if state.guard.native then editable.reanchor(state.guard, anchor)
    else editable.attach(state.guard, state.buf, anchor, {
      notice = function(message) notifications.error(message, "Forge comments") end,
      restored = function()
        if state.guard.native and state.guard.native.rejecting then render(state) end
      end,
    }) end
  end
  if mark_phase then mark_phase("comment_guard_ms") end
  if state.after_render then state.after_render(state.buf, win, projection) end
  local requested_row = target_row(state, projection, target)
  if win and requested_row then vim.api.nvim_win_set_cursor(win, { requested_row + 1, 0 }) end
  sync_cursor_modifiable(state, win)
  align_blank_cursor(state)
  state.rendering = false
  if next(state.preview) then vim.schedule(function() observe_previews(state) end) end
  if state.reposition_input then state.reposition_input() end
  if state.guard and state.guard.native then editable.applying(state.guard, false) end
end

---@param state ForgeDraftCommentState
local function handle_cursor_moved(state)
  if state.rendering or not vim.api.nvim_buf_is_valid(state.buf)
    or state.guard and state.guard.native and state.guard.native.rejecting then return end
  align_blank_cursor(state)
  if state.readonly then set_modifiable(state, false) return end
  local win = displayed_window(state)
  if not win then return end
  sync_focused_body(state)
  local row = vim.api.nvim_win_get_cursor(win)[1] - 1
  local annotation, range, reply = annotation_at_row(state, row)
  if annotation and range then
    if annotation.readonly or state.popup_input and range.compact then
      sync_cursor_modifiable(state, win)
      return
    end
    if not annotation.focused then
      local reply_index = range.reply_index
      if reply then
        for index, reply_row in ipairs(range.reply_start_list or {}) do
          if row >= reply_row then reply_index = index end
        end
      end
      focus_thread(state, annotation)
      render(state, { annotation_id = annotation.id, reply_index = reply_index })
      return
    end
    if reply then sync_cursor_modifiable(state, win) return end
    if range then
      local header_row, footer_row = full_range_rows(state, range)
      set_modifiable(state, header_row ~= nil and row > header_row and row < footer_row)
    end
    return
  end

  local source_line = source_line_at_row(state, row)
  local focused_annotation = nil
  for _, candidate in ipairs(state.annotation_list) do
    if candidate.focused then
      focused_annotation = candidate
      candidate.focused = false
    end
  end
  if focused_annotation then
    if focused_annotation.new and vim.trim(focused_annotation.body) == "" then remove_annotation(state, focused_annotation) end
    render(state, { source_line = source_line or focused_annotation.end_source_line })
  else
    sync_cursor_modifiable(state, win)
  end
end

---@param state ForgeDraftCommentState
---@param resized_windows? integer[]
local function handle_resize(state, resized_windows)
  if state.rendering then return end
  local win = displayed_window(state)
  if not win or (resized_windows and not vim.iter(resized_windows):any(function(window)
    return vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == state.buf
  end)) then return end
  sync_focused_body(state)
  local row = vim.api.nvim_win_get_cursor(win)[1] - 1
  local annotation = annotation_at_row(state, row)
  local source_line = source_line_at_row(state, row)
  render(state, annotation and { annotation_id = annotation.id } or { source_line = source_line })
end

---@param state ForgeDraftCommentState
local function install_autocmd(state)
  local group = vim.api.nvim_create_augroup("ForgeDraftComment" .. tostring(state.buf), { clear = true })
  state.group = group
  if state.popup_input then
    vim.api.nvim_create_autocmd({ "BufLeave", "WinLeave" }, { group = group, buffer = state.buf,
      callback = function() release_blank_cursor(state) end })
    vim.api.nvim_create_autocmd({ "BufEnter", "WinEnter", "ModeChanged", "SafeState" }, { group = group, buffer = state.buf,
      callback = function() align_blank_cursor(state) end })
  end
  vim.api.nvim_create_autocmd({ "CursorMoved", "CursorMovedI" }, {
    group = group,
    buffer = state.buf,
    callback = function() handle_cursor_moved(state) end,
  })
  vim.api.nvim_create_autocmd({ "TextChanged", "TextChangedI" }, {
    group = group,
    buffer = state.buf,
    callback = function()
      if not state.rendering then
        sync_focused_body(state)
        if state.sync_editability then state.sync_editability()
        else vim.bo[state.buf].modified = not vim.deep_equal(M.capture(state.buf), state.baseline) end
      end
    end,
  })
  vim.api.nvim_create_autocmd({ "WinScrolled", "WinResized" }, {
    group = group,
    callback = function() observe_previews(state) end,
  })
  vim.api.nvim_create_autocmd({ "WinResized", "VimResized" }, {
    group = group,
    callback = function(event)
      handle_resize(state, event.event == "WinResized" and vim.v.event.windows or nil)
    end,
  })
  vim.api.nvim_create_autocmd({ "BufWinEnter", "BufWinLeave" }, {
    group = group,
    buffer = state.buf,
    callback = function()
      vim.schedule(function()
        if state_by_buf[state.buf] == state then handle_resize(state) end
      end)
    end,
  })
  vim.api.nvim_create_autocmd("BufWipeout", {
    group = group,
    buffer = state.buf,
    callback = function()
      release_blank_cursor(state)
      release_previews(state)
      state_by_buf[state.buf] = nil
      pcall(vim.api.nvim_del_augroup_by_id, group)
    end,
  })
end

---@param buf integer
---@param win integer
---@param source_lines string[]
---@param annotation_list ForgeDraftComment[]
---@param opts? ForgeDraftCommentOptions
---@return ForgeDraftCommentState
---@param mark_phase? fun(field: string) Time the initial render only.
function M.attach(buf, win, source_lines, annotation_list, opts, mark_phase)
  opts = opts or {}
  local previous = state_by_buf[buf]
  if previous then
    release_previews(previous)
    release_blank_cursor(previous)
    pcall(vim.api.nvim_del_augroup_by_id, previous.group)
    if previous.guard then editable.detach(previous.guard) end
  end
  for _, annotation in ipairs(annotation_list) do
    annotation.focused = opts.focused_id ~= nil and tostring(annotation.id) == tostring(opts.focused_id)
  end
  local state = {
    buf = buf,
    win = win,
    source_lines = vim.deepcopy(source_lines),
    annotation_list = annotation_list,
    source_message = opts.source_message or {},
    source_mark = {},
    range_list = {},
    group = 0,
    rendering = false,
    namespace = namespace,
    readonly = opts.readonly == true,
    heading = opts.heading or "Plan comment",
    source_label = opts.source_label or annotation_line_label,
    sync_editability = opts.sync_editability,
    baseline = vim.deepcopy(opts.baseline or {}),
    source_provider = opts.source_provider,
    before_render = opts.before_render,
    after_render = opts.after_render,
    markdown = opts.markdown == true,
    preview = {},
    popup_input = opts.popup_input == true,
    standalone = opts.standalone == true,
    full_width = opts.full_width == true,
    folded_thread = opts.folded_thread or {},
    message_fold_key = opts.message_fold_key,
    folded_message = opts.folded_message or {},
    thread_fold_changed = opts.thread_fold_changed,
    guard_source = opts.guard_source == true,
  }
  state_by_buf[buf] = state
  for _, message in pairs(state.source_message) do
    if state.folded_thread[message.id] == nil then state.folded_thread[message.id] = true end
  end
  if not opts.baseline then state.baseline = capture_list(state) end
  install_autocmd(state)
  render(state, nil, mark_phase)
  return state
end

---@param buf integer
---@return ForgeDraftCommentCapture[]
function M.capture(buf)
  local state = assert(state_by_buf[buf], "comment view is not attached")
  sync_focused_body(state)
  return capture_list(state)
end

--- Remove every comment that holds no text, so a save stores nothing for it and deletes a saved
--- comment that was edited to empty. A comment that another one follows up stays, because
--- removing it would orphan its thread.
---@param buf integer
function M.discard_empty(buf)
  local state = state_by_buf[buf]
  if not state or state.readonly then return end
  sync_focused_body(state)
  local followed = {}
  for _, annotation in ipairs(state.annotation_list) do
    if annotation.parent_id then followed[tostring(annotation.parent_id)] = true end
  end
  local discarded
  for index = #state.annotation_list, 1, -1 do
    local annotation = state.annotation_list[index]
    if vim.trim(annotation.body) == "" and not (annotation.attachments and #annotation.attachments > 0)
      and not annotation.readonly and not followed[tostring(annotation.id)] then
      discarded = annotation
      table.remove(state.annotation_list, index)
    end
  end
  if not discarded then return end
  local win = displayed_window(state)
  if win and win == vim.api.nvim_get_current_win() and vim.api.nvim_get_mode().mode:sub(1, 1) == "i" then
    vim.cmd("stopinsert")
  end
  render(state, { source_line = discarded.end_source_line })
end

---@param buf integer
---@param captured ForgeDraftCommentCapture[]
function M.saved(buf, captured)
  local state = assert(state_by_buf[buf], "comment view is not attached")
  state.baseline = vim.deepcopy(captured)
  sync_focused_body(state)
  local collapsed
  for _, annotation in ipairs(state.annotation_list) do
    for _, saved in ipairs(captured) do
      if tostring(annotation.id) == saved.id then
        annotation.new = nil
        -- Collapsing is the save's visible acknowledgement. A body typed into after the save was
        -- sent is still being edited, so it stays open.
        if annotation.focused and capture_annotation(annotation).source.body == saved.source.body then
          annotation.focused, collapsed = false, annotation
        end
        break
      end
    end
  end
  if collapsed then
    local win = displayed_window(state)
    if win and win == vim.api.nvim_get_current_win() and vim.api.nvim_get_mode().mode:sub(1, 1) == "i" then
      vim.cmd("stopinsert")
    end
    -- The cursor returns to the source line the comment annotates, as when it leaves the comment.
    -- A cursor left inside the collapsed rows would focus the comment again on the editor's next
    -- CursorMoved and reopen it as the editor, unlike every other saved comment.
    render(state, { source_line = collapsed.end_source_line })
  end
  vim.bo[buf].modified = not vim.deep_equal(M.capture(buf), state.baseline)
  if state.guard and state.guard.native then state.guard.native.modified = vim.bo[buf].modified end
end

---@param annotations ForgeDraftComment[]
---@return table<string, boolean>
function M.folded_roots(annotations)
  local folded = {}
  for _, annotation in ipairs(annotations) do
    if not annotation.parent_id then folded[tostring(annotation.id)] = true end
  end
  return folded
end

--- A retained review can reopen while its answer request or unsaved feedback still owns the buffer.
---@param buf integer
function M.fold_all_threads(buf)
  local state = state_by_buf[buf]
  if not state then return end
  local win = displayed_window(state)
  local row = win and vim.api.nvim_win_get_cursor(win)[1] - 1
  local annotation = row and annotation_at_row(state, row)
  local source = row and source_line_at_row(state, row)
  local folded = {}
  for _, annotation in ipairs(state.annotation_list) do folded[tostring(thread_root(state, annotation).id)] = true end
  for _, message in pairs(state.source_message) do folded[message.id] = true end
  if vim.deep_equal(state.folded_thread, folded) then return end
  sync_focused_body(state)
  for _, message in ipairs(state.annotation_list) do message.focused = false end
  for id in pairs(state.folded_thread) do state.folded_thread[id] = nil end
  for id in pairs(folded) do state.folded_thread[id] = true end
  render(state, { annotation_id = annotation and thread_root(state, annotation).id, source_line = source })
end

---Fold one opted-in message or the entire conversation under the cursor.
---@param buf integer
---@param win integer
---@return boolean handled
function M.toggle_thread_fold(buf, win)
  local state = state_by_buf[buf]
  if not state then return false end
  local row = vim.api.nvim_win_get_cursor(win)[1] - 1
  local mapped = state.preview_row and state.preview_row[row]
  local entry = mapped and state.preview[mapped.id]
  local preview = entry and entry.result
  if preview and preview.suggestion then
    for _, fold in ipairs(preview.block.metadata.fold or {}) do
      if fold.start.row == mapped.source_row then
        sync_focused_body(state)
        fold.closed = not fold.closed
        if not fold.closed and entry.failed then
          entry.failed = false
          entry.controller:retire({ id = preview.suggestion.target, generation = preview.generation })
        end
        render(state, { preserve_window = win })
        return true
      end
    end
  end
  if not (state.popup_input or state.thread_fold_changed) then return false end
  local annotation = annotation_at_row(state, row)
  if not annotation or not state.popup_input and not annotation.transient then return false end
  sync_focused_body(state)
  local key = state.message_fold_key and state.message_fold_key(annotation)
  if key then
    annotation.focused = false
    state.folded_message[key] = not state.folded_message[key] or nil
    state.win = win
    render(state, { annotation_id = annotation.id })
    return true
  end
  local root = thread_root(state, annotation)
  local id = tostring(root.id)
  state.folded_thread[id] = not state.folded_thread[id]
  for _, message in ipairs(state.annotation_list) do
    if message.focused and thread_root(state, message) == root then message.focused = false end
  end
  state.win = win
  render(state, { annotation_id = root.id })
  if state.thread_fold_changed then state.thread_fold_changed(root, state.folded_thread[id]) end
  return true
end

---Get the annotation that owns the header, body or reply under the cursor.
---@param window integer
---@return ForgeDraftComment?
function M.annotation_at_cursor(window)
  local state = state_by_buf[vim.api.nvim_win_get_buf(window)]
  if not state then return end
  local annotation = annotation_at_row(state, vim.api.nvim_win_get_cursor(window)[1] - 1)
  return annotation
end

---@param buf integer
function M.delete_at_cursor(buf)
  local state = state_by_buf[buf]
  if not state or state.readonly then return end
  sync_focused_body(state)
  local row = vim.api.nvim_win_get_cursor(state.win)[1] - 1
  local annotation, _, reply = annotation_at_row(state, row)
  if not annotation or annotation.readonly or reply then return end
  local source_line = annotation.end_source_line
  remove_annotation(state, annotation)
  render(state, { source_line = source_line })
end

---@param buf integer
---@param id integer|string
function M.remove(buf, id)
  local state = state_by_buf[buf]
  local annotation = state and find_annotation(state, id)
  if not annotation then return end
  remove_annotation(state, annotation)
  render(state)
end

---@param buf integer
---@param id integer|string
---@return boolean
function M.focus(buf, id)
  local state = state_by_buf[buf]
  local annotation = state and find_annotation(state, id)
  if not annotation or state.readonly or annotation.readonly then return false end
  sync_focused_body(state)
  focus_thread(state, annotation)
  render(state, { annotation_id = id })
  return true
end

---Reveal a saved comment or one of its discussion replies in the current view.
---@param buf integer
---@param id integer|string
---@param reply_index? integer
---@return boolean
function M.reveal(buf, id, reply_index)
  local state = state_by_buf[buf]
  local annotation = state and find_annotation(state, id)
  if not annotation or reply_index and not (annotation.replies or {})[reply_index] then return false end
  sync_focused_body(state)
  focus_thread(state, annotation)
  render(state, { annotation_id = id, reply_index = reply_index })
  return true
end

---@param state ForgeDraftCommentState
local function start_insert_later(state)
  vim.schedule(function()
    local displayed = displayed_window(state)
    if displayed and vim.api.nvim_get_current_win() == displayed then vim.cmd("startinsert") end
  end)
end

---@param buf integer
---@param annotation ForgeDraftComment
---@param start_insert? boolean Open the inline editor explicitly when true.
---@return ForgeDraftComment?
function M.add(buf, annotation, start_insert)
  local state = state_by_buf[buf]
  if not state or state.readonly then return nil end
  assert(annotation.id ~= nil and not find_annotation(state, annotation.id), "comment identity is already present")
  assert(type(annotation.body) == "string", "comment body is required")
  sync_focused_body(state)
  local win = displayed_window(state)
  if not win then return nil end
  for _, candidate in ipairs(state.annotation_list) do candidate.focused = false end
  local edit = start_insert == true or not state.popup_input
  annotation.focused, annotation.new = edit, true
  state.annotation_list[#state.annotation_list + 1] = annotation
  if edit then focus_thread(state, annotation)
  else state.folded_thread[tostring(thread_root(state, annotation).id)] = false end
  render(state, { annotation_id = annotation.id })
  if edit and start_insert ~= false then start_insert_later(state) end
  return annotation
end

--- Open `annotation`'s own body for editing, leaving the cursor where it is when it already sits
--- inside that body.
---@param state ForgeDraftCommentState
---@param annotation ForgeDraftComment
---@param win integer
local function edit_annotation(state, annotation, win)
  local cursor_row = vim.api.nvim_win_get_cursor(win)[1] - 1
  local _, range, reply = annotation_at_row(state, cursor_row)
  local header_row, footer_row
  if range and not range.compact and not reply then header_row, footer_row = full_range_rows(state, range) end
  if annotation.focused and header_row and cursor_row > header_row and cursor_row < footer_row then
    sync_cursor_modifiable(state, win)
    return
  end
  focus_thread(state, annotation)
  render(state, { annotation_id = annotation.id })
end

local function comment_target(state, win)
  local mode = vim.fn.mode(1)
  local cursor_row = vim.api.nvim_win_get_cursor(win)[1] - 1
  local first_row = cursor_row
  local last_row = cursor_row
  if mode == "v" or mode == "V" or mode == "\22" then
    first_row = vim.fn.getpos("v")[2] - 1
  end
  local bottom = math.max(first_row, last_row)
  local parent, range, on_answer = annotation_at_row(state, cursor_row)
  local anchor = parent
  if first_row ~= last_row then anchor = state.popup_input and annotation_at_row(state, first_row) or nil end
  if parent and (state.source_message[parent.source_line]
      or anchor and thread_root(state, parent) == thread_root(state, anchor)) then
    return parent.source_line, parent.end_source_line, parent, range, on_answer, bottom
  end
  local first, last = source_range_at_rows(state, first_row, last_row)
  if state.popup_input then
    for _, endpoint in pairs({ anchor = anchor, cursor = parent }) do
      if not state.source_message[endpoint.source_line] then
        first = math.min(first or endpoint.source_line, endpoint.source_line)
        last = math.max(last or endpoint.end_source_line, endpoint.end_source_line)
      end
    end
  end
  return first, last, nil, nil, nil, bottom
end

--- Add a comment on the selected rows; a refusal notifies and returns nil without other effects.
---
--- On an answer row the comment follows up that answer in its thread. Inside a comment's own
--- rows the key edits that comment and returns it rather than stacking a second one beside it.
---@param buf integer
---@param start_insert? boolean
---@param properties? {kind?: string, heading?: string}
---@return ForgeDraftComment?
function M.add_at_cursor(buf, start_insert, properties)
  local state = state_by_buf[buf]
  if not state or state.readonly then return nil end
  sync_focused_body(state)
  local win = displayed_window(state)
  if not win then return nil end
  local source_line, end_source_line, parent, _, on_answer = comment_target(state, win)
  if parent and not on_answer then
    if parent.readonly then
      notifications.error("This comment cannot be edited", "Forge comments")
      return nil
    end
    edit_annotation(state, parent, win)
    if start_insert ~= false then start_insert_later(state) end
    return parent
  end
  if not source_line or not end_source_line then
    notifications.error("Selected rows have no source identity", "Forge comments")
    return nil
  end
  local annotation = {
    id = vim.text.hexencode(assert(vim.uv.random(16))),
    source_line = source_line,
    end_source_line = end_source_line,
    body = "",
    focused = true,
    new = true,
    kind = properties and properties.kind,
    parent_id = parent and tostring(parent.id) or nil,
    heading = properties and properties.heading,
  }
  return M.add(buf, annotation, start_insert)
end

---@class ForgeCommentComposerState
---@field reposition_input? fun()

---@class ForgeCommentInputTarget
---@field window integer
---@field heading string
---@field state ForgeCommentComposerState
---@field expand fun(): boolean Reveal the authored context before composing a reply.
---@field follow fun(annotation: ForgeDraftComment) Place the composer beneath this thread.
---@field placement fun(): integer?, integer?, integer?, integer? Anchor row, column offset, interior width, and row offset.
---@field append fun(body: string, kind?: string, heading?: string, attachments?: string[]): boolean
---@field prepare_annotation fun(body: string, kind?: string, heading?: string, attachments?: string[]): ForgeDraftComment?
---@field parent? ForgeDraftComment Captured parent when composing in a thread.
---@field first integer First canonical source line.
---@field last integer Last canonical source line.
---@field reply_index? integer Zero for the opening message. Nil for a collapsed summary.

--- Capture the selected source or message before moving the review viewport. A reply
--- belongs to the selected message and appears after the last message in its thread.
---@param buf integer
---@param prepare? fun(annotation: ForgeDraftComment): boolean Bind a new annotation to its source before publication.
---@param allow_readonly? boolean Permit a discussion composer on a saved source.
---@return ForgeCommentInputTarget?
function M.input_target(buf, prepare, allow_readonly)
  local state = state_by_buf[buf]
  if state and vim.api.nvim_get_current_buf() == buf then state.win = vim.api.nvim_get_current_win() end
  local win = state and displayed_window(state)
  if not state or not win or state.readonly and not allow_readonly then return end
  release_blank_cursor(state)
  local first, last, parent, range, on_answer, row = comment_target(state, win)
  if not first or not last then
    notifications.error("Selected rows have no source identity", "Forge comments")
    return
  end
  local root = parent and thread_root(state, parent)
  local reply_index = range and not range.folded and (range.reply_index or 0) or nil
  if range and on_answer then
    local cursor = vim.api.nvim_win_get_cursor(win)[1] - 1
    for index, reply_row in ipairs(range.reply_start_list or {}) do
      if cursor >= reply_row then reply_index = index end
    end
  end
  local function expand()
    local id = root and tostring(root.id)
    if root and id and (state.source_message[root.source_line] == root or state.thread_fold_changed)
      and state.folded_thread[id] then
      state.folded_thread[id] = false
      render(state, { annotation_id = root.id })
      if state.thread_fold_changed then state.thread_fold_changed(root, false) end
      return true
    end
    return false
  end
  local function placement()
    if state_by_buf[buf] ~= state or not vim.api.nvim_win_is_valid(win) or vim.api.nvim_win_get_buf(win) ~= buf then return end
    local usable = thread_width(buf, win)
    local margin = comment_box.margin(state.standalone)
    if root then
      for index = #state.range_list, 1, -1 do
        local range = state.range_list[index]
        if thread_root(state, range.annotation) == root then
          local footer = mark_row(state, range.border_mark or range.footer_mark)
          if not footer then return end
          if range.inner_width then
            local body_height = vim.api.nvim_win_text_height(win, { start_row = footer, start_vcol = 0, end_row = footer }).all
            return footer, margin, math.max(1, math.min(range.inner_width, usable - margin - 2)), body_height + 1
          end
          local line = vim.api.nvim_buf_get_lines(buf, footer, footer + 1, false)[1]
          local indent = #line:match("^ *")
          local width = vim.api.nvim_win_call(win, function() return vim.fn.strdisplaywidth(line) end) - indent - 2
          return footer, indent, math.max(1, math.min(width, usable - indent - 2))
        end
      end
      return
    end
    return row, margin, comment_box.inner_width(usable, state)
  end
  local draft_id
  local function prepare_annotation(body, kind, heading, attachments)
    if state.readonly then return end
    if state_by_buf[buf] ~= state or not displayed_window(state) or parent and not find_annotation(state, parent.id) then
      notifications.error("The plan changed. Copy your draft and reopen it on the current plan.", "Forge comments")
      return
    end
    draft_id = draft_id or vim.text.hexencode(assert(vim.uv.random(16)))
    local annotation = { id = draft_id, body = body, source_line = first, end_source_line = last,
      kind = kind, heading = heading, attachments = attachments and #attachments > 0 and attachments or nil,
      parent_id = parent and not parent.transient and state.source_message[parent.source_line] ~= parent
        and tostring(parent.id) or nil }
    if not prepare or prepare(annotation) then return annotation end
  end
  local function append(body, kind, heading, attachments)
    local annotation = prepare_annotation(body, kind, heading, attachments)
    if not annotation then return false end
    M.add(buf, annotation, false)
    draft_id = nil
    return true
  end
  return { window = win, heading = state.heading, state = state, expand = expand, placement = placement, append = append,
    prepare_annotation = prepare_annotation,
    follow = function(annotation) root = thread_root(state, annotation) end,
    parent = parent, first = first, last = last, reply_index = reply_index }
end

---Republish a document-owned source or reply change without requesting a cursor move.
---@param state ForgeDraftCommentState
function M.redraw(state)
  render(state)
end

---Get the destination behind the rendered label under the cursor.
---@param window integer
---@return string?
function M.link_at_cursor(window)
  local buffer = vim.api.nvim_win_get_buf(window)
  local position = vim.api.nvim_win_get_cursor(window)
  local row, column = position[1] - 1, position[2]
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(buffer, namespace, { row, 0 }, { row, column }, { details = true })) do
    local options = mark[4]
    if options and options.url and options.end_col and column < options.end_col then return options.url end
  end
end

---Get the verified edit behind a suggestion preview row under the cursor.
---@param window integer
---@return ForgeSuggestionEdit?
---@return fun(applied: boolean)?
function M.suggestion_at_cursor(window)
  local state = state_by_buf[vim.api.nvim_win_get_buf(window)]
  if not state then return end
  local row = vim.api.nvim_win_get_cursor(window)[1] - 1
  local annotation, range = annotation_at_row(state, row)
  if not annotation or not range or range.folded then return end
  local index
  for reply_index, reply_row in ipairs(range.reply_start_list or {}) do
    if row >= reply_row then index = reply_index end
  end
  if not index then return end
  local entry = state.preview[("comment:%d:%s:%s"):format(state.buf, annotation.id, "reply:" .. index)]
  local result = entry and entry.result
  local preview = result and result.suggestion
  if not entry or not result or not preview then return end
  -- The projection records each buffer row's preview source row, so duplicate line text cannot match a wrong row.
  local mapped = state.preview_row and state.preview_row[row]
  -- The host replaces only the fence body. Its info row sits immediately above the diff.
  if mapped and mapped.id == result.block.id
    and mapped.source_row >= preview.rows.start - 1 and mapped.source_row < preview.rows["end"] then
    return preview.edit, function(applied)
      if state_by_buf[state.buf] ~= state or state.preview[mapped.id] ~= entry then return end
      if entry.controller then entry.controller:close() end
      state.preview[mapped.id] = nil
      if entry.suggestion then entry.suggestion.applied = applied end
      M.update(state.buf, {})
    end
  end
end

---Get the saved message represented by an expanded discussion row.
---@param window integer
---@return ForgeInlineMessageAddress?
function M.message_at_cursor(window)
  local state = state_by_buf[vim.api.nvim_win_get_buf(window)]
  if not state then return end
  local row = vim.api.nvim_win_get_cursor(window)[1] - 1
  local annotation, range = annotation_at_row(state, row)
  if not annotation or not range or range.folded then return end
  local index
  for reply_index, reply_row in ipairs(range.reply_start_list or {}) do
    if row >= reply_row then index = reply_index end
  end
  if index then
    local reply = annotation.replies and annotation.replies[index]
    return reply and reply.message
  end
  return annotation.message
end

--- Update thread presentation in one render without replacing local draft bodies.
---@param buf integer
---@param updates {id: integer|string, heading?: string, replies?: ForgeCommentBoxReply[], replies_body?: string, replies_attachments?: string[]}[]
function M.update(buf, updates)
  local state = state_by_buf[buf]
  if not state then return end
  sync_focused_body(state)
  for _, update in ipairs(updates) do
    local annotation = find_annotation(state, update.id)
    if annotation then
      annotation.heading = update.heading or annotation.heading
      annotation.replies = update.replies
      annotation.replies_body = update.replies_body
      annotation.replies_attachments = update.replies_attachments
    end
  end
  render(state, { preserve_window = displayed_window(state) })
end

---@param buf integer
---@return integer?
function M.source_line_at_cursor(buf)
  local state = state_by_buf[buf]
  if not state then return nil end
  local win = displayed_window(state)
  if not win then return nil end
  local row = vim.api.nvim_win_get_cursor(win)[1] - 1
  local annotation = annotation_at_row(state, row)
  return annotation and annotation.source_line or source_line_at_row(state, row)
end

---@param buf integer
---@param source_line integer
---@return integer?
function M.display_line_for_source_line(buf, source_line)
  local state = state_by_buf[buf]
  if not state then return nil end
  for _, record in ipairs(state.source_mark) do
    if record.source_line == source_line then
      local row = mark_row(state, record.mark)
      if row then return row + 1 end
    end
  end
  return nil
end

---@param buf integer
---@return table[]
function M.serialize(buf)
  local state = state_by_buf[buf]
  if not state then return {} end
  sync_focused_body(state)
  local result = {}
  for _, annotation in ipairs(state.annotation_list) do
    if vim.trim(annotation.body) ~= "" then
      result[#result + 1] = {
        start_line = annotation.source_line,
        end_line = annotation.end_source_line,
        body = annotation.body,
      }
    end
  end
  return result
end

---@param buf integer
function M.lock(buf)
  local state = state_by_buf[buf]
  if not state then return end
  sync_focused_body(state)
  local source_line = M.source_line_at_cursor(buf)
  for _, annotation in ipairs(state.annotation_list) do annotation.focused = false end
  render(state, { source_line = source_line })
  set_modifiable(state, false)
end

---@param buf integer
---@param restore_source boolean?
function M.detach(buf, restore_source)
  local state = state_by_buf[buf]
  if not state then return end
  release_previews(state)
  sync_focused_body(state)
  release_blank_cursor(state)
  if state.guard then editable.detach(state.guard) end
  for _, annotation in ipairs(state.annotation_list) do annotation.focused = false end
  pcall(vim.api.nvim_del_augroup_by_id, state.group)
  if vim.api.nvim_buf_is_valid(buf) then
    set_modifiable(state, true)
    vim.api.nvim_buf_clear_namespace(buf, namespace, 0, -1)
    if restore_source ~= false then vim.api.nvim_buf_set_lines(buf, 0, -1, false, state.source_lines) end
    vim.bo[buf].modified = false
    set_modifiable(state, false)
  end
  state_by_buf[buf] = nil
end

return M
