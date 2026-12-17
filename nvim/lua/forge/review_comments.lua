local M = {}
local markdown = require("github.markdown_text")
local comments = require("forge.draft_comments")
local editable = require("forge.editable")
local source_mapping = require("forge.draft_source")
local field_editor = require("github.field_editor")
local walkthrough = require("forge.review_walkthrough")
local review_threads = require("forge.shared.review_threads")
local calls = require("forge.views.pr.call_diff")
local discussion_cards = require("forge.shared.discussion_cards")
local source_highlights = require("forge.shared.comment_highlights")
local markdown_preview = require("forge.render.markdown_preview")
local diff_selection = require("forge.shared.diff_selection")
local namespace = vim.api.nvim_create_namespace("ForgeReviewDraftField")
local source_namespace = vim.api.nvim_create_namespace("ForgeReviewSourceHighlights")

local function anchor_key(anchor)
  if type(anchor) ~= "table" then return nil end
  return table.concat({ anchor.revision, anchor.path, anchor.side, anchor.last_line }, "\0")
end

---@class ForgeReviewCommentAnchor
---@field revision string
---@field path string
---@field side 'left'|'right'
---@field first_line integer
---@field last_line integer

---@class ForgeReviewLocalComment
---@field region string
---@field comment? integer
---@field anchor? ForgeReviewCommentAnchor
---@field reply_to? integer
---@field text? string
---@field viewer_did_author boolean
---@field revision integer
---@field sequence integer
---@field uncertain? boolean
---@field dirty? boolean
---@field deleted? boolean

---@class ForgeReviewCommentOwner
---@field active boolean
---@field mode string
---@field directory string
---@field rebinding? boolean
---@field host_lost? boolean
---@field read_calls? fun(params:ForgeGithubReviewCallRequest, callback:function)
---@field replica table
---@field window integer
---@field notice fun(message: string)
---@field comment_by_region table<string, ForgeReviewLocalComment>
---@field message_regions? table<string,string> Imported GitHub section or thread by presentation identity.
---@field message_previews? table<string, ForgeReviewMessagePreview>
---@field inline_anchor table<string, ForgeReviewCommentAnchor>
---@field local_comment_view? ForgeDraftCommentState
---@field local_comment_sequence? integer
---@field comment_focus? ForgeReviewLocalComment
---@field walkthrough? ForgeReviewWalkthrough Authored steps whose cards follow their diff rows.
---@field discussion_cards? ForgeDiscussionCards
---@field discussion_projection? fun()
---@field overview_requested? boolean

---@class ForgeReviewMessagePreview
---@field id string
---@field text string
---@field width table
---@field result? ForgeMarkdownPreview

---@class ForgeReviewCommentPresentation
---@field snapshot table
---@field comment ForgeReviewLocalComment[]
---@field inline_anchor table<string, ForgeReviewCommentAnchor>
---@field comparison? {base_commit: string, head_commit: string}

local function draft_card_id(card)
  return "draft-card/" .. tostring(card.comment)
end

local function same_anchor(left, right)
  return type(left) == "table" and type(right) == "table" and left.revision == right.revision
    and left.path == right.path and left.side == right.side and left.last_line == right.last_line
end

--- Source row that shows a draft's anchor, or nil while that row is not displayed.
local function source_row_for_anchor(rows, inline_anchor, anchor)
  if type(anchor) ~= "table" then return nil end
  for _, row in ipairs(rows) do
    if row.target and same_anchor(inline_anchor[row.target], anchor) then return row end
  end
  return nil
end

local function draft_card(card, row)
  return { id = draft_card_id(card), draft = card, source_line = row.source_line, end_source_line = row.source_line,
    body = markdown.display(card.text), readonly = true, heading = card.reply_to and "GitHub draft reply" or "GitHub draft comment" }
end

---@return ForgeReviewDraftComment?
local function draft_by_card(state, card_id)
  for _, card in ipairs(state.draft and state.draft.comment or {}) do
    if draft_card_id(card) == card_id then return card end
  end
  return nil
end

---@return ForgeReviewDraftComment?
local function reply_draft_for(state, parent_comment)
  for _, card in ipairs(state.draft and state.draft.comment or {}) do
    if card.reply_to == parent_comment then return card end
  end
  return nil
end

local function discussion_scope(state)
  local comparison, repository = state.comparison, state.repository
  if type(comparison) ~= "table" or not repository or not state.number then return end
  return { kind = "pull_request", repository = (repository.owner .. "/" .. repository.name):lower(),
    host = (repository.hostname or state.hostname):lower(), number = state.number,
    base = comparison.base_commit, head = comparison.head_commit }
end

local function discussion_anchor(anchor)
  if type(anchor) ~= "table" then return end
  return { kind = "pull_request", path = anchor.path, side = anchor.side == "left" and "base" or "head",
    line = anchor.last_line }
end

---@param state ForgeReviewCommentOwner
function M.capture(state)
  if not state.local_comment_view then return nil end
  local source = state.local_comment_view.source_provider(vim.api.nvim_win_get_width(0))
  local annotation = {}
  for _, captured in ipairs(comments.capture(state.replica.buffer)) do
    local comment = state.comment_by_region[captured.id]
    local field = state.replica.editable.region[captured.id]
    if comment and field and field.pending then
      local identity
      for _, row in ipairs(source) do
        if row.source_line == captured.source.start_line then identity = row.id break end
      end
      if not identity then
        for _, item in ipairs(state.local_comment_view.annotation_list) do
          if item.id == captured.id then identity = item.review_source_id break end
        end
      end
      assert(identity, "review comment source identity is missing")
      annotation[#annotation + 1] = { id = captured.id, source_id = identity,
        body = captured.source.body, comment = vim.deepcopy(comment) }
    end
  end
  return { annotation = annotation, sequence = state.replica.editable.sequence }
end

---Keep the posted block visible until the renderer supplies text and marks for the same edit.
local function message_preview(state, region, width)
  local field = state.replica.editable.region[region]
  local comment = state.comment_by_region[region]
  local previous = state.message_previews[region]
  local text = field and field.pending and table.concat(field.pending.text, "\n")
    or previous and comment and comment.text
  if not text then return end
  if previous and previous.text == text and vim.deep_equal(previous.width, width) then return previous.result end
  local id = ("review:%d:%s"):format(state.replica.buffer, region)
  local entry = { id = id, text = text, width = width, result = previous and previous.result }
  state.message_previews[region] = entry
  markdown_preview.request(id, text, width, function(result, failure)
    vim.schedule(function()
      if not state.message_previews or state.message_previews[region] ~= entry then return end
      if failure then state.notice(failure) return end
      entry.result = result
      comments.update(state.replica.buffer, {})
    end)
  end)
  return entry.result
end

---A rendered comment can have a different number of rows from its posted block.
---Keep every preview row tied to the block for E, without feeding it back into source capture.
local function project_messages(state, source, display, collapsed)
  for index = #display, 1, -1 do display[index] = nil end
  local replaced, previews = {}, {}
  if not next(state.message_regions) and not next(collapsed) then
    vim.list_extend(display, source)
    return replaced, previews
  end
  local width = require("forge.width").capture(state.window)
  for _, row in ipairs(source) do
    local prefix = row.block:match("^(.+):summary$") or row.block:match("^(.+):body$")
    local region = prefix and state.message_regions[prefix]
    if region and not row.hidden and previews[region] == nil then
      previews[region] = message_preview(state, region, width) or false
    end
    local result = region and previews[region]
    local summary = collapsed[row.message_body] and row.block:match(":summary$")
    if (collapsed[row.block] or summary) and not replaced[row.block] then
      -- Keep the author and one addressable body row, without the posted text's highlights.
      local text = summary and (row.text:match("^(.-)  ") or row.text) or "..."
      replaced[row.block] = true
      display[#display + 1] = vim.tbl_extend("force", row, {
        hidden = false, text = text, display_text = text, metadata = {},
      })
    elseif not result or row.hidden then
      display[#display + 1] = row
    elseif not replaced[row.block] then
      replaced[row.block] = true
      if row.block:match(":summary$") then
        local first = vim.iter(result.block.text):find(function(line) return line:find("%S") end)
        local text = (row.text:match("^(.-  )") or "") .. (first or "")
        display[#display + 1] = vim.tbl_extend("force", row, { text = text, display_text = text })
      else
        for index, text in ipairs(result.block.text) do
          display[#display + 1] = vim.tbl_extend("force", row, {
            id = row.block .. ":preview:" .. index, text = text, display_text = text,
            metadata = {}, preview_row = index - 1,
          })
        end
      end
    end
  end
  return replaced, previews
end

---@param state ForgeReviewCommentOwner
---@param delivery ForgeReviewCommentPresentation
---@param recovery? table
function M.attach(state, delivery, recovery)
  local replica = state.replica
  state.comparison = delivery.comparison
  local ai_cards = state.discussion_cards or discussion_cards.attach(state.notice)
  state.discussion_cards = ai_cards
  local source, annotation, inline_region = {}, {}, {}
  local snapshot_by_region = {}
  for _, comment in ipairs(delivery.comment or {}) do
    snapshot_by_region[comment.region] = comment
    if comment.anchor and comment.anchor ~= vim.NIL and not comment.deleted then
      for _, anchor in pairs(delivery.inline_anchor or {}) do
        if anchor.revision == comment.anchor.revision and anchor.path == comment.anchor.path
          and anchor.side == comment.anchor.side and anchor.last_line == comment.anchor.last_line then
          inline_region[comment.region] = comment
          break
        end
      end
    end
  end
  state.comment_by_region = snapshot_by_region
  state.message_regions = {}
  state.message_previews = {}
  local display, replaced_blocks, previews = {}, {}, {}
  state.inline_anchor = delivery.inline_anchor or {}
  state.draft = delivery.draft
  local function source_rows(fragment, excluded, anchors)
    local rows, message_folds = {}, {}
    for index = 0, fragment.sequence:count() - 1 do
      local node = fragment.sequence:at(index)
      local region = node.id:match("^region:(.+)$") or node.id:match("^label:(.+)$")
      if not excluded[region] then
        local message_body
        if node.id:match("^section:Conversation:%x+:summary$") or node.id:match("^thread:%x+:%x+:author$")
          or node.id:match("^label:comment%-") then
          local fold = (node.entry.metadata.fold or {})[1]
          if fold then
            message_body = fold["end"].block
            message_folds[message_body] = fold
          end
        end
        local _, canonical = fragment.sequence:position(node.id)
        local metadata = { decoration = node.entry.metadata.decoration, conceal = node.entry.metadata.conceal }
        for offset, text in ipairs(node.entry.text) do
          local target
          for _, candidate in ipairs(node.entry.metadata.target or {}) do
            local span = candidate.range
            if span.start.row <= offset - 1 and (span["end"].row > offset - 1
              or span["end"].row == offset - 1 and span["end"].column > 0) then
              target = target or candidate.id
              if anchors[candidate.id] then target = candidate.id break end
            end
          end
          rows[#rows + 1] = { id = node.id .. ":" .. offset, text = text,
            source_line = canonical + offset, canonical_row = canonical + offset - 1,
            block = node.id, position = { row = offset - 1, column = 0 }, target = target, metadata = metadata,
            message_fold = message_folds[node.id], message_body = message_body }
        end
      end
    end
    return rows
  end
  local projection = require("forge.node_projection")
  local retained_source = require("forge.buffer").fragment(delivery.snapshot, true)
  local node_owner = replica.projection or projection.new(retained_source)
  node_owner.source = retained_source
  replica.projection = node_owner
  source = source_rows(retained_source, inline_region, state.inline_anchor)
  local previous_hidden, placements, collapsed
  local function update_visibility()
    placements = nil
    local rendered, mapping = projection.render(node_owner)
    node_owner.mapping = mapping
    local projected = {}
    for _, block in ipairs(rendered.block) do projected[block.id] = block end
    previous_hidden, collapsed = {}, {}
    for _, row in ipairs(source) do
      previous_hidden[row.id] = row.hidden
      row.hidden = not projection.contains(node_owner, row.block, row.position.row)
      row.display_text = nil
      if not row.hidden then
        if row.message_body and retained_source.block[row.message_body]
          and not projection.contains(node_owner, row.message_body, 0) then
          collapsed[row.message_body] = true
        end
        local offset = projection.visible_position(mapping, row.block, row.position.row)
        local text = projected[row.block].text[offset + 1]
        local canonical = retained_source.block[row.block].text[row.position.row + 1]
        if #text > #canonical and text:sub(1, #canonical) == canonical then
          row.display_text = row.text .. text:sub(#canonical + 1)
        end
      end
    end
  end
  local function project_source()
    update_visibility()
    if state.local_comment_view then comments.update(replica.buffer, {}) end
    previous_hidden = nil
    return true
  end
  state.local_comment_view = nil
  replica.project_source = project_source
  project_source()
  for region, comment in pairs(inline_region) do
    for _, row in ipairs(source) do
      local anchor = row.target and state.inline_anchor[row.target]
      if anchor and anchor.revision == comment.anchor.revision and anchor.path == comment.anchor.path
        and anchor.side == comment.anchor.side and anchor.last_line == comment.anchor.last_line then
        annotation[#annotation + 1] = { id = region, source_line = row.source_line,
          end_source_line = row.source_line, body = markdown.display(comment.text),
          readonly = not comment.viewer_did_author }
        break
      end
    end
  end
  for _, card in ipairs(delivery.draft and delivery.draft.comment or {}) do
    local row = source_row_for_anchor(source, state.inline_anchor, card.anchor)
    if row then annotation[#annotation + 1] = draft_card(card, row) end
  end
  table.sort(annotation, function(left, right) return left.id < right.id end)
  local baseline
  if recovery then
    baseline = {}
    for _, persisted in ipairs(annotation) do
      baseline[#baseline + 1] = { id = persisted.id, source = {
        start_line = persisted.source_line, end_line = persisted.end_source_line, body = persisted.body } }
    end
    for _, restored in ipairs(recovery.annotation) do
      local row
      for _, candidate in ipairs(source) do if candidate.id == restored.source_id then row = candidate break end end
      assert(row, "replacement review comment source is missing")
      local existing
      for _, candidate in ipairs(annotation) do if candidate.id == restored.id then existing = candidate break end end
      if existing then existing.body = restored.body
      else annotation[#annotation + 1] = { id = restored.id, source_line = row.source_line,
        end_source_line = row.source_line, body = restored.body,
        readonly = restored.comment.viewer_did_author == false } end
      state.comment_by_region[restored.id] = vim.deepcopy(restored.comment)
      if restored.comment.viewer_did_author ~= false then
        if not replica.editable.region[restored.id] then editable.register(replica.editable, restored.id, 0) end
        replica.editable.sequence = math.max(replica.editable.sequence, recovery.sequence or 0)
        editable.record(replica.editable, restored.id, vim.split(restored.body, "\n", { plain = true }))
      end
    end
  end
  local field_mark = {}
  local function project_header()
    state.project_rows = {}
    state.header = nil
    require("github.sidebar").schedule(state)
    for index, row in ipairs(source) do
      if row.block == "overview:Activity" and not row.hidden then
        local header = vim.list_slice(source, 1, index)
        field_editor.project_rows(state, header, row)
        if #header > index then source = vim.list_extend(header, source, index + 1) end
        return
      end
    end
  end
  local local_state
  local source_update, snapshot_update
  local function before_render()
    editable.applying(replica.editable, true)
    vim.api.nvim_buf_clear_namespace(replica.buffer, namespace, 0, -1)
    field_mark = {}
    local native = replica.editable.native
    for region, bounds in pairs(native and native.anchor or {}) do
      local managed = false
      if local_state then
        for _, annotation in ipairs(local_state.annotation_list) do
          if annotation.id == region then managed = true break end
        end
      else managed = inline_region[region] ~= nil end
      if not managed then
        field_mark[region] = {
          vim.api.nvim_buf_set_extmark(replica.buffer, namespace, bounds.start.row, bounds.start.column, { right_gravity = false }),
          vim.api.nvim_buf_set_extmark(replica.buffer, namespace, bounds.finish.row, bounds.finish.column, { right_gravity = true }),
        }
      end
    end
    if local_state then
      local excluded, original = {}, {}
      for _, range in ipairs(local_state.range_list) do
        local first = vim.api.nvim_buf_get_extmark_by_id(replica.buffer, local_state.namespace, range.header_mark, {})
        local last = vim.api.nvim_buf_get_extmark_by_id(replica.buffer, local_state.namespace, range.footer_mark, {})
        for row = first[1], last[1] do excluded[row] = true end
      end
      for _, mark in ipairs(local_state.source_mark) do
        local position = vim.api.nvim_buf_get_extmark_by_id(replica.buffer, local_state.namespace, mark.mark, {})
        local row = display[mark.source_index]
        if replaced_blocks[row.block] then excluded[position[1]] = true
        else original[position[1]] = row end
      end
      local replacement, previous = {}, nil
      for index, text in ipairs(vim.api.nvim_buf_get_lines(replica.buffer, 0, -1, false)) do
        if not excluded[index - 1] then
          local source_row = assert(original[index - 1] or previous, "review source identity is missing")
          local row = vim.tbl_extend("force", {}, source_row)
          row.text = source_row.display_text and source_row.text or text
          replacement[#replacement + 1] = row
          previous = row
        end
      end
      local by_id, retained = {}, {}
      for _, row in ipairs(replacement) do
        by_id[row.id] = by_id[row.id] or {}
        by_id[row.id][#by_id[row.id] + 1] = row
      end
      for _, row in ipairs(source) do
        if row.project_field then
          -- Rebuild local inputs after merging the native source.
        elseif replaced_blocks[row.block] then
          retained[#retained + 1] = row
        elseif by_id[row.id] then
          vim.list_extend(retained, by_id[row.id])
          by_id[row.id] = nil
        elseif row.hidden or previous_hidden and previous_hidden[row.id] then
          retained[#retained + 1] = row
        end
      end
      local replacing = source_update ~= nil
      if source_update then
        retained = source_update(retained)
        source_update = nil
      end
      for index = #source, 1, -1 do source[index] = nil end
      vim.list_extend(source, retained)
      if replacing then update_visibility() end
      -- A walkthrough card follows whichever diff row now shows its declaration, so every
      -- render places the cards again on the rows it is about to draw.
      walkthrough.sync(local_state.annotation_list, state.walkthrough, source, retained_source)
      if replacing then placements = nil end
      ai_cards.reposition()
    end
    project_header()
    replaced_blocks, previews = project_messages(state, source, display, collapsed)
    calls.project(state, display, replaced_blocks, retained_source.revision)
  end
  local function after_render(_, _, projection)
    source_highlights.source(replica.buffer, source_namespace, display, projection)
    state.message_rows = {}
    if next(state.message_regions) then
      for _, record in ipairs(projection.source_record_list) do
        local row = display[record.source_index]
        local region = state.message_regions[row.block:match("^(.+):[^:]+$")]
        if row.preview_row then
          for _, mark in ipairs(markdown_preview.marks(previews[region], row.preview_row, record.row, 0)) do
            vim.api.nvim_buf_set_extmark(replica.buffer, source_namespace, record.row, mark.column, mark.options)
          end
        end
        if region and not state.message_rows[region] then state.message_rows[region] = record.row end
      end
    end
    if not replica.editable.native then
      snapshot_update = nil
      require("forge.review_references").refresh(replica.buffer)
      return
    end
    local anchor = {}
    local present = {}
    for _, annotation in ipairs(local_state and local_state.annotation_list or annotation) do present[annotation.id] = true end
    for region, mark in pairs(field_mark) do
      local first = vim.api.nvim_buf_get_extmark_by_id(replica.buffer, namespace, mark[1], {})
      local last = vim.api.nvim_buf_get_extmark_by_id(replica.buffer, namespace, mark[2], {})
      anchor[region] = { start = { row = first[1], column = first[2] }, finish = { row = last[1], column = last[2] } }
    end
    if snapshot_update then
      local physical = {}
      for _, record in ipairs(projection.source_record_list) do
        local row = display[record.source_index]
        physical[row.block] = physical[row.block] or {}
        physical[row.block][row.position.row] = record.row
      end
      for region, block in pairs(retained_source.region_owner) do
        local entry = replica.editable.region[region]
        if not (entry and entry.pending) then
          for _, field in ipairs(retained_source.block[block].metadata.editable_region) do
            if field.id == region then
              local first, last = field.range.start, field.range["end"]
              local row = physical[block] or {}
              if not collapsed[block] and row[first.row] and row[last.row] then
                anchor[region] = { start = { row = row[first.row], column = first.column },
                  finish = { row = row[last.row], column = last.column } }
              else
                anchor[region] = nil
              end
              replica.editable.region[region] = { revision = field.revision }
              replica.editable.sequence = math.max(replica.editable.sequence, field.sequence or 0)
            end
          end
        end
      end
      for region in pairs(replica.editable.region) do
        if not retained_source.region_owner[region] and not present[region] then
          replica.editable.region[region], anchor[region] = nil, nil
        end
      end
      snapshot_update = nil
    end
    -- Loaded comment regions span the visible authored rows only. A placeholder
    -- must never acquire an editable anchor when a fold changes the layout.
    local previous_region
    for _, record in ipairs(projection.source_record_list) do
      local row = display[record.source_index]
      local region = row.message_fold and row.block:match("^region:(.+)$")
      if region and retained_source.region_owner[region] then
        if collapsed[row.block] then
          anchor[region] = nil
        else
          if previous_region ~= region then anchor[region] = { start = { row = record.row, column = 0 } } end
          anchor[region].finish = { row = record.row, column = #row.text }
        end
      end
      previous_region = region
    end
    for _, range in ipairs(projection.range_list) do
      if not range.compact and not range.annotation.readonly then
        local region = range.annotation.id
        if not replica.editable.region[region] then
          local comment = state.comment_by_region[region]
          editable.register(replica.editable, region, comment and comment.revision or 0)
        end
        local last = range.last_row - 1
        anchor[region] = { start = { row = range.first_row + 1, column = 0 },
          finish = { row = last, column = #projection.line_list[last + 1] } }
      end
    end
    editable.reanchor(replica.editable, anchor)
    if state.staged_images then require("github.image_preview").refresh(replica.buffer) end
    replica.editable.suspended = false
    for _, field in pairs(replica.editable.region) do
      if field.pending then replica.editable.suspended = true end
    end
    editable.applying(replica.editable, false)
    if replica.editable.suspended then vim.bo[replica.buffer].modified = true end
  end
  vim.list_extend(annotation, walkthrough.annotations(state.walkthrough, source, retained_source))
  local lines = {}
  for _, row in ipairs(source) do lines[#lines + 1] = row.text end
  local_state = comments.attach(replica.buffer, state.window, lines, annotation, {
    baseline = baseline,
    heading = "GitHub comment", source_provider = function() return display end, popup_input = true, markdown = true,
    full_width = true,
    message_fold_key = function(item)
      if not item.transient and (item.draft or state.comment_by_region[item.id]) then return item.id end
    end,
    thread_fold_changed = ai_cards.fold_changed,
    source_label = function(annotation)
      if annotation.walkthrough_label then return annotation.walkthrough_label end
      local comment = state.comment_by_region[annotation.id]
      local anchor = comment and comment.anchor or annotation.draft and annotation.draft.anchor
      if not anchor or anchor == vim.NIL then return "Conversation" end
      return diff_selection.label(anchor.path, { anchor.first_line, anchor.last_line })
    end,
    before_render = before_render, after_render = after_render,
    readonly = not replica.editable.native,
    sync_editability = replica.editable.native and function()
      local document = require("forge.review_document")
      document.sync_editing(state)
      document.sync_dirty(state)
    end or nil,
  })
  state.local_comment_view = local_state
  state.discussion_projection = function()
    local scope = discussion_scope(state)
    placements = nil
    local function key(anchor)
      if type(anchor.walkthrough) == "table" then
        return vim.json.encode({ anchor.walkthrough.version, anchor.walkthrough.step })
      end
      return vim.json.encode({ anchor.path, anchor.side, anchor.line })
    end
    local store_scope = scope and { kind = scope.kind, repository = scope.repository, host = scope.host, number = scope.number }
    ai_cards.project(store_scope, local_state, function(anchor, source_scope)
      if not scope or not vim.deep_equal(scope, discussion_scope(state)) then return end
      if not vim.deep_equal(source_scope, scope) then return end
      if not placements then
        placements = require("forge.shared.thread_view").placements()
        for _, note in ipairs(local_state.annotation_list) do
          if note.walkthrough_step then
            placements.insert(key({ walkthrough = { version = note.walkthrough_version, step = note.walkthrough_step } }),
              note.source_line, note)
          end
        end
        for _, row in ipairs(source) do
          local native = row.target and state.inline_anchor[row.target]
          if native and native.revision == scope.head then
            placements.insert(key(discussion_anchor(native)), row.source_line)
          end
        end
      end
      return placements.resolve(key(anchor))
    end)
  end
  state.discussion_projection()
  replica.local_projection = true
  replica.projection_owns_row_marks = true
  source_mapping.attach(replica, local_state, display)
  state.update_comment_source = function(fragment, anchors, incoming)
    snapshot_update = incoming ~= nil
    source_update = function(previous)
      if incoming then
        local anchor_by_line = {}
        for _, anchor in pairs(anchors) do anchor_by_line[anchor_key(anchor)] = true end
        inline_region = {}
        for _, comment in ipairs(incoming) do
          if not comment.deleted and anchor_by_line[anchor_key(comment.anchor)] then inline_region[comment.region] = comment end
        end
      end
      local replacement = source_rows(fragment, inline_region, anchors)
      local old_id, next_line, active_anchor, anchor_line, old_block = {}, {}, {}, {}, {}
      for _, row in ipairs(previous) do
        old_id[row.source_line] = row.id
        old_block[row.block] = old_block[row.block] or {}
        old_block[row.block][#old_block[row.block] + 1] = row
      end
      for _, row in ipairs(replacement) do
        next_line[row.id] = row.source_line
        local anchor = row.target and anchors[row.target]
        if anchor then
          active_anchor[row.target] = anchor
          local key = anchor_key(anchor)
          anchor_line[key] = anchor_line[key] or row.source_line
        end
      end
      if incoming then
        local by_region = {}
        for _, comment in ipairs(incoming) do by_region[comment.region] = comment end
        for index = #local_state.annotation_list, 1, -1 do
          local item = local_state.annotation_list[index]
          local comment = state.comment_by_region[item.id]
          local field = replica.editable.region[item.id]
          if comment and not (field and field.pending) then
            local updated = by_region[item.id]
            if updated and not updated.deleted and inline_region[item.id] then
              item.body = updated.text
              state.comment_by_region[item.id] = updated
            else
              table.remove(local_state.annotation_list, index)
              state.comment_by_region[item.id] = nil
            end
          end
        end
        local annotated = {}
        for _, item in ipairs(local_state.annotation_list) do annotated[item.id] = true end
        for _, comment in ipairs(incoming) do
          if not annotated[comment.region] and inline_region[comment.region] then
            local_state.annotation_list[#local_state.annotation_list + 1] = {
              id = comment.region, source_line = 0, end_source_line = 0,
              body = markdown.display(comment.text), readonly = not comment.viewer_did_author,
            }
          end
          if not (replica.editable.region[comment.region] or {}).pending then
            state.comment_by_region[comment.region] = comment
          end
        end
      end
      for _, item in ipairs(local_state.annotation_list) do
        local comment = state.comment_by_region[item.id]
        local anchor = comment and comment.anchor or item.draft and item.draft.anchor
        item.review_source_id = old_id[item.source_line] or item.review_source_id
        local line
        if anchor and anchor ~= vim.NIL then
          line = anchor_line[anchor_key(anchor)]
        else
          line = next_line[item.review_source_id]
        end
        item.source_line, item.end_source_line = line or 0, line or 0
      end
      local merged = {}
      for _, row in ipairs(replacement) do
        local node = fragment.block[row.block]
        local region = node.metadata.editable_region[1]
        local field = region and replica.editable.region[region.id]
        if field and (field.pending or not incoming) then
          if row.position.row == 0 then
            local baseline = old_block[row.block] or {}
            for index, draft_row in ipairs(baseline) do
              local offset = math.min(index - 1, node.row_count - 1)
              merged[#merged + 1] = vim.tbl_extend("force", row, {
                id = row.block .. ":" .. (offset + 1),
                source_line = row.source_line + offset,
                canonical_row = row.canonical_row + offset,
                position = { row = offset, column = 0 },
                text = draft_row.text,
              })
            end
          end
        else
          merged[#merged + 1] = row
        end
      end
      state.inline_anchor = active_anchor
      return merged
    end
    retained_source = fragment
    node_owner.source = fragment
    comments.update(replica.buffer, {})
    previous_hidden = nil
  end
  if recovery and editable.suspend_generated_text(replica.editable) then vim.bo[replica.buffer].modified = true end
end

local function publish_source(state, fragment, prepared, anchors, incoming, mutate)
  local replica = state.replica
  local view = require("forge.buffer_view")
  local preserve_view = replica.preserve_view
  replica.preserve_view = true
  local crossed = require("forge.change_selection").crossed("section:Files:Viewed:heading")
  local retained = view.capture(replica, function(id)
    local survives = not prepared.retired[id]
    return survives, not mutate and crossed(id, replica.sequence, fragment.sequence)
  end)
  replica.preserve_view = preserve_view
  if mutate then mutate() end
  replica.sequence, replica.block, replica.region_owner = fragment.sequence, fragment.block, fragment.region_owner
  replica.row_count = fragment.row_count
  state.update_comment_source(fragment, anchors, incoming)
  require("forge.buffer").commit_source_patch(replica, fragment, prepared)
  view.restore(replica, retained)
  return { kind = "Applied", revision = replica.revision }
end

---Apply a host patch through the renderer that owns the visible review buffer.
function M.apply_patch(state, patch, inline_anchor)
  local replica = state.replica
  local fragment = replica.projection.source
  if patch.next <= replica.revision then return { kind = "Applied", revision = replica.revision } end
  if patch.base ~= replica.revision or replica.editable.fault or replica.editable.native.rejecting then
    return { kind = "Deferred" }
  end
  local buffer = require("forge.buffer")
  local ok, result = pcall(function()
    local prepared = buffer.prepare_fragment_patch(fragment, patch)
    for region in pairs(prepared.released_region) do
      local owner = fragment.region_owner[region]
      local old, next_block = fragment.block[owner], prepared.block[owner]
      if prepared.region_owner[region] ~= owner or not next_block
        or not vim.deep_equal(old.text, next_block.text)
        or not vim.deep_equal(old.metadata.editable_region, next_block.metadata.editable_region) then
        return { kind = "Deferred" }
      end
    end
    for region in pairs(prepared.region_owner) do
      if not prepared.released_region[region] then return { kind = "Deferred" } end
    end
    local anchors = vim.tbl_extend("force", {}, state.inline_anchor)
    local function release(id)
      local previous = fragment.block[id]
      for _, target in ipairs(previous and previous.metadata.target or {}) do anchors[target.id] = nil end
    end
    for id in pairs(prepared.retired) do release(id) end
    for _, edit in ipairs(patch.metadata_edit) do release(edit.block) end
    anchors = vim.tbl_extend("force", anchors, inline_anchor or {})
    return publish_source(state, fragment, prepared, anchors, nil, function()
      buffer.apply_fragment_patch(fragment, patch, prepared)
    end)
  end)
  if ok then return result end
  return buffer.fail_apply(replica, result)
end

---Reconcile a host snapshot through the attached renderer, retaining unsaved fields.
function M.apply_snapshot(state, delivery)
  local replica = state.replica
  local buffer = require("forge.buffer")
  if delivery.snapshot.revision < replica.revision then return { kind = "Applied", revision = replica.revision } end
  local native = replica.editable.native
  if replica.editable.fault or native and native.rejecting then return { kind = "Deferred" } end
  local ok, result = pcall(function()
    local before = replica.projection.source
    local next_source = buffer.fragment(delivery.snapshot, true, before)
    local prepared = { block = next_source.block, position = {}, changed = {}, retired = {} }
    for id in pairs(before.block) do
      if not next_source.block[id] then prepared.retired[id] = true end
    end
    for region, owner in pairs(before.region_owner) do
      local field = replica.editable.region[region]
      if field and field.pending and next_source.region_owner[region] ~= owner then
        return { kind = "Deferred" }
      end
    end
    for id in pairs(next_source.block) do
      local _, row = next_source.sequence:position(id)
      prepared.position[id], prepared.changed[id] = row, true
    end
    state.comparison = delivery.comparison
    local applied = publish_source(state, next_source, prepared, delivery.inline_anchor or {}, delivery.comment or {})
    if state.discussion_projection then state.discussion_projection() end
    return applied
  end)
  if ok then return result end
  return buffer.fail_apply(replica, result)
end

---@return table? Annotation whose card contains the cursor.
local function annotation_at_cursor(state)
  local local_state = state.local_comment_view
  if not local_state or not vim.api.nvim_win_is_valid(state.window) then return nil end
  local row = vim.api.nvim_win_get_cursor(state.window)[1] - 1
  for _, range in ipairs(local_state.range_list) do
    local first = vim.api.nvim_buf_get_extmark_by_id(state.replica.buffer, local_state.namespace, range.header_mark, {})
    local last = vim.api.nvim_buf_get_extmark_by_id(state.replica.buffer, local_state.namespace, range.footer_mark, {})
    if #first > 0 and #last > 0 and row >= first[1] and row <= last[1] then
      return range.annotation
    end
  end
  return nil
end

--- Saved draft whose card contains the cursor.
---@param state ForgeReviewCommentOwner
---@return ForgeReviewDraftComment?
function M.selected_draft(state)
  local item = annotation_at_cursor(state)
  return item and item.draft or nil
end

---PR conversation and review thread bodies also have a native fold owned by the author row.
---@param state ForgeReviewCommentOwner
---@return boolean
function M.toggle_fold(state)
  local replica, window = state.replica, state.window
  if comments.toggle_thread_fold(replica.buffer, window) then return true end
  local cursor = vim.api.nvim_win_get_cursor(window)
  local row = replica.decoration_location and replica.decoration_location(cursor[1] - 1)
  if not row and replica.editable.native and replica.decoration_location then
    -- Lines inserted in a native comment share its first source mark until redraw.
    local position = { row = cursor[1] - 1, column = cursor[2] }
    local region = editable.guard_region(replica.editable, position, position)
    local anchor = replica.editable.native.anchor[region]
    if anchor then row = replica.decoration_location(anchor.start.row) end
  end
  if not row or not row.message_fold then return false end
  local nodes = require("forge.nodes")
  local id = row.message_fold.id
  local first = row.canonical_row - row.position.row
  if nodes.set_open(replica, window, id, nodes.closed(replica, id), "toggle") then
    local target = replica.physical_row(first)
    vim.api.nvim_win_set_cursor(window, { target + 1, 0 })
  end
  return true
end

--- Published comment whose card contains the cursor.
---@param state ForgeReviewCommentOwner
---@return ForgeReviewLocalComment?
function M.selected(state)
  local item = annotation_at_cursor(state)
  if item then return state.comment_by_region[item.id] end
  if not state.local_comment_view or not vim.api.nvim_win_is_valid(state.window) then return end
  local cursor = vim.api.nvim_win_get_cursor(state.window)
  local location = state.replica.locate(cursor[1] - 1, cursor[2])
  local region = location and (location.block:match("^region:(.+)$") or location.block:match("^label:(.+)$"))
  if not region and location and state.message_regions then
    region = state.message_regions[location.block:match("^(.+):[^:]+$")]
  end
  return region and state.comment_by_region[region] or nil
end

---Publish only the selected GitHub comment when its composer is confirmed.
---@param state ForgeReviewCommentOwner
---@param comment ForgeReviewLocalComment
function M.edit_published(state, comment)
  local view, replica = state.local_comment_view, state.replica
  if state.mode ~= "overview" or not view or not comment.viewer_did_author or comment.deleted or comment.uncertain then return end
  local nodes = require("forge.nodes")
  local fold = "review:comment:" .. comment.region
  if replica.region_owner[comment.region] and nodes.closed(replica, fold) then
    nodes.set_open(replica, state.window, fold, true)
  end
  local target = comments.input_target(replica.buffer, nil, true)
  if not target then return end
  local edit, region = replica.editable, comment.region
  local entry = edit.region[region]
  local pending = entry and entry.pending
  local initial = pending and table.concat(pending.text, "\n") or markdown.display(comment.text)
  require("forge.shared.comment_input").open(target, false, function() end, nil, {
    plain = true, image_document = state, filetype = "ForgeReviewCommentInput", heading = "GitHub comment", source_caption = "Edit comment",
    save_view = "review", save_action = "sync", initial_text = initial, confirm_label = "Save changes to GitHub",
    is_current = function() return state.active and state.local_comment_view == view end,
    confirm = function(draft, done)
      local current = state.comment_by_region[region]
      local field = edit.region[region]
      if state.mode ~= "overview" or not current or not current.viewer_did_author or current.deleted or current.uncertain
        or current.comment ~= comment.comment or current.revision ~= comment.revision
        or (field and field.pending) ~= pending or state.comment_running then
        return done("The comment changed. Copy your edits and reopen the comment.")
      end
      if draft.text == initial and not pending and not current.dirty then return done() end
      local rows = vim.split(draft.text, "\n", { plain = true })
      if not field then editable.register(edit, region, comment.revision) end
      edit.sequence = math.max(edit.sequence, current.sequence or 0)
      local card
      for _, annotation in ipairs(view.annotation_list) do
        if annotation.id == region then card = annotation break end
      end
      if card then
        card.body, card.focused = draft.text, false
        editable.record(edit, region, rows)
        comments.redraw(view)
      elseif edit.native.anchor[region] then
        field_editor.replace(edit, region, rows)
      else
        -- A folded or unloaded native body has no visible editing range.
        editable.record(edit, region, rows)
        comments.redraw(view)
      end
      local document = require("forge.review_document")
      document.sync_dirty(state)
      pending = edit.region[region].pending
      local command = { operation = "save", action = "save", comment = comment.comment }
      local started = document.comment(state, command, function(delivery, failure)
        -- A rejected write can still acknowledge the local revision. Allow an
        -- explicit retry of this draft, while keeping newer edits protected.
        local snapshot = type(delivery) == "table" and delivery.snapshot
        if failure and type(snapshot) == "table" and type(delivery.remote) == "table"
          and delivery.remote.outcome == "rejected" and snapshot.region == region
          and snapshot.comment == comment.comment and edit.region[region] and not edit.region[region].pending then
          comment, pending = snapshot, nil
        end
        done(failure)
      end)
      if not started then done("Could not save the GitHub comment. Reopen the PR and try again.") end
    end,
  })
end

--- Redraw the saved draft cards from a committed host draft without a full render. A card whose
--- source rows are not displayed keeps its saved text in the draft and reappears when its rows load.
---@param state ForgeReviewCommentOwner
---@param draft ForgeReviewDraft?
function M.project_drafts(state, draft)
  state.draft = draft
  local view = state.local_comment_view
  if not view then return end
  local list = view.annotation_list
  for index = #list, 1, -1 do
    if list[index].draft then table.remove(list, index) end
  end
  local rows = view.source_provider(vim.api.nvim_win_get_width(state.window))
  for _, card in ipairs(draft and draft.comment or {}) do
    local row = source_row_for_anchor(rows, state.inline_anchor, card.anchor)
    if row then list[#list + 1] = draft_card(card, row) end
  end
  comments.redraw(view)
end

---@param state ForgeReviewCommentOwner
function M.detach(state)
  if not state.local_comment_view then return end
  state.replica.call_diff = nil
  for _, preview in pairs(state.message_previews or {}) do markdown_preview.invalidate(preview.id) end
  state.message_previews = nil
  if state.discussion_cards then
    state.discussion_cards.close()
    state.discussion_cards, state.discussion_projection = nil, nil
  end
  editable.applying(state.replica.editable, true)
  comments.detach(state.replica.buffer, false)
  vim.api.nvim_buf_clear_namespace(state.replica.buffer, source_namespace, 0, -1)
  editable.applying(state.replica.editable, false)
  for _, name in ipairs({ "locate", "physical_row", "prepare_source", "decoration_location", "fold_location", "project_source" }) do
    state.replica[name] = nil
  end
  state.local_comment_view, state.update_comment_source = nil, nil
  state.replica.local_projection = nil
  state.replica.projection_owns_row_marks = nil
end

---Open a local discussion on the diff or generated walkthrough under the cursor.
---@param state ForgeReviewCommentOwner
---@param visual boolean
function M.ask(state, visual)
  if calls.intersects(state, visual) then return end
  local view, cards = state.local_comment_view, state.discussion_cards
  if not view or not cards then return end
  local target = comments.input_target(state.replica.buffer)
  if not target then return end
  local card = cards.find(target.parent)
  local source_scope = card and card.thread.source_scope or discussion_scope(state)
  if not source_scope then return end
  local scope = { kind = source_scope.kind, repository = source_scope.repository, host = source_scope.host,
    number = source_scope.number }
  local anchor, context, label, excerpt = card and card.thread.anchor, nil, nil, nil
  if not card then
    local parent = target.parent
    local step = parent and parent.walkthrough_step and state.walkthrough.step[parent.walkthrough_step]
    if step then
      anchor = { kind = "pull_request", path = step.path, side = step.side == "before" and "base" or "head",
        line = (type(step.anchor) == "number" and step.anchor or step.first) + 1,
        walkthrough = { version = parent.walkthrough_version, step = parent.walkthrough_step } }
      label = parent.heading
      context = parent.body
    end
    excerpt = {}
    for _, row in ipairs(view.source_provider(vim.api.nvim_win_get_width(target.window))) do
      if not row.hidden and row.source_line >= target.first and row.source_line <= target.last then
        local native_anchor = row.target and state.inline_anchor[row.target]
        if native_anchor and native_anchor.revision == source_scope.head then
          anchor = anchor or discussion_anchor(native_anchor)
          local side = native_anchor.side == "left" and "base" or "head"
          if not step and native_anchor.path == anchor.path and side == anchor.side then
            local range = anchor.line_range or { native_anchor.first_line, native_anchor.last_line }
            anchor.line_range = { math.min(range[1], native_anchor.first_line), math.max(range[2], native_anchor.last_line) }
          end
          excerpt[#excerpt + 1] = ("%s %d | %s"):format(native_anchor.side, native_anchor.last_line, row.text)
        end
      end
    end
    if not anchor then return end
  end
  local session = require("forge.session")
  local active = session.active_session_id()
  local harness = active and session.harness_by_id[active]
  if not harness then state.notice("Select an active Forge session before asking about this review.") return end
  local _, _, _, selection = diff_selection.region(target.window, visual)
  local source_context = ""
  if not card then
    local source_lines = not target.parent and selection or excerpt
    source_context = table.concat({ anchor.path, context or "", table.concat(source_lines or {}, "\n") }, "\n")
  end
  local attempt = {}
  local thread_id = card and card.thread.thread_id or require("forge.command").identity()
  require("forge.shared.comment_input").open(target, true, function() end, harness, {
    session_model = true, heading = "Forge discussion", confirm_label = "Send discussion prompt and close",
    source_caption = label or ("%s:%d"):format(anchor.path, anchor.line),
    discussion_quote = target.parent and selection or nil,
    is_current = function() return state.local_comment_view == view end,
    confirm = function(draft, done)
      review_threads.submit(scope, thread_id, source_scope, anchor, source_context, draft, attempt,
        function(thread, failure)
          if not thread then done(failure or "Forge did not confirm the review thread") return end
          local annotation = cards.add(scope, thread)
          if annotation then target.follow(annotation) comments.redraw(view) end
          done(failure)
        end)
    end,
  })
end

---Compose an anchored draft or reply in the shared inline composer.
function M.compose(state, save)
  local view = state.local_comment_view
  if not view then return false end
  local buf = state.replica.buffer
  local target = comments.input_target(buf, nil, true)
  if not target then return false end
  local card = target.parent and draft_by_card(state, target.parent.id)
  local parent = not card and target.parent and state.comment_by_region[target.parent.id] or nil
  local anchor = card and card.anchor or parent and parent.anchor
  local comparison = vim.deepcopy(state.comparison)
  if not parent and not card then
    local first, last
    for _, row in ipairs(view.source_provider(vim.api.nvim_win_get_width(target.window))) do
      local candidate = row.target and state.inline_anchor[row.target]
      if candidate and row.source_line == target.first then first = candidate end
      if candidate and row.source_line == target.last then last = candidate end
    end
    if first and last and first.path == last.path and first.revision == last.revision and first.side == last.side then
      anchor = vim.tbl_extend("force", {}, last, {
        first_line = math.min(first.first_line, last.first_line),
        last_line = math.max(first.last_line, last.last_line),
      })
    end
  end
  if not anchor or anchor == vim.NIL then
    state.notice("Select commentable lines on one side of the PR diff")
    return false
  end
  local existing = card or parent and reply_draft_for(state, parent.comment) or nil
  local reply_to = existing and existing.reply_to or parent and parent.comment or nil
  local definition = { comment = existing and existing.comment or nil, anchor = vim.deepcopy(existing and existing.anchor or anchor),
    reply_to = reply_to }
  local heading = reply_to and "GitHub reply" or "GitHub comment"
  require("forge.shared.comment_input").open(target, false, function() end, nil, {
    plain = true, image_document = state, filetype = "ForgeReviewCommentInput", heading = heading, source_caption = heading,
    save_view = "review", save_action = "sync", initial_text = existing and markdown.display(existing.text) or nil,
    is_current = function() return state.active and state.local_comment_view == view end,
    confirm = function(draft, done)
      if not vim.deep_equal(comparison, state.comparison) then
        done("The PR comparison changed. Reopen the draft on the current diff.")
        return
      end
      -- The save adopts the committed draft, which redraws the card; the composer closes after that.
      save(definition, existing and markdown.authored(existing.text, draft.text) or draft.text, done)
    end,
  })
  return true
end

--- Open the composer on a reply to a published thread, reusing that thread's saved reply draft when one exists.
---@param state ForgeReviewCommentOwner
---@param parent ForgeReviewLocalComment
---@param save fun(definition: table, text: string, done: fun(failure: string?))
---@return boolean opened False when the thread is not displayed.
function M.compose_reply(state, parent, save)
  if not state.local_comment_view or type(parent) ~= "table" or not parent.region then return false end
  if not comments.focus(state.replica.buffer, parent.region) then return false end
  return M.compose(state, save)
end

return M
