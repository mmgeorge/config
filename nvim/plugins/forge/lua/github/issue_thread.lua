local comments = require("forge.views.review.draft_comments")
local document_buffer = require("forge.buffer")
local editable = require("forge.editable")
local field_editor = require("github.field_editor")
local composer = require("forge.shared.comment_input")
local M = {}

local function message(id, heading, body, source)
  return { id = id, heading = heading, body = body, readonly = true,
    source_line = source, end_source_line = source, parent_id = id ~= "body" and "body" or nil }
end

function M.dirty(state)
  return state.replies and #state.replies > 0 or false
end

---Keep the native header rows while the shared renderer projects the conversation below them.
function M.attach(state, sync)
  local replica = state.replica
  local buffer = replica.buffer
  local native = replica.editable.native
  local heading = replica.block["issue:body-heading"] and "issue:body-heading" or "issue:author"
  if not replica.block[heading] or state.thread then return end
  local body = native and native.anchor.body or document_buffer.region_anchor(replica, "body")
  if not body then return end
  local _, start = replica.sequence:position("issue:body-gap")
  local source = start + 1
  local tail = vim.api.nvim_buf_get_lines(buffer, start, -1, true)
  local function source_text(id)
    local _, row = replica.sequence:position(id)
    row = document_buffer.physical_row(replica, row)
    return table.concat(vim.api.nvim_buf_get_lines(buffer, row, row + replica.block[id].row_count, true), "\n")
  end
  local root = message("body", source_text(heading):gsub("^@", ""), table.concat(vim.api.nvim_buf_get_text(buffer,
    body.start.row, body.start.column, body.finish.row, body.finish.column, {}), "\n"), source)
  local messages = { root }
  state.replies = state.replies or {}
  local edits = {}
  for _, draft in ipairs(state.replies) do
    draft.source_line, draft.end_source_line = source, source
    if draft.comment_id then edits[draft.comment_id] = draft end
  end
  local index = 0
  while true do
    local prefix = "issue:comment:" .. index
    local label, content = replica.block[prefix .. ":label"], replica.block[prefix .. ":body"]
    if not label or not content then break end
    local target = label.metadata.target and label.metadata.target[1]
    local identity = target and target.id:match("^" .. prefix .. ":browse:(%d+)$")
    local comment_id = tonumber(identity)
    local posted = message(prefix, source_text(prefix .. ":label"), source_text(prefix .. ":body"), source)
    posted.comment_id = comment_id
    -- Keep the edited card in its original conversation slot even if other comments moved.
    local draft = comment_id and edits[comment_id]
    if draft then
      draft.id, draft.original_body, draft.original_heading = prefix, posted.body, posted.heading
      edits[comment_id] = nil
    end
    messages[#messages + 1] = draft or posted
    index = index + 1
  end
  for _, draft in ipairs(state.replies) do
    if not draft.comment_id or edits[draft.comment_id] then
      -- A removed comment's old index may now address another message.
      if draft.comment_id then draft.id = "issue:pending:" .. draft.comment_id end
      messages[#messages + 1] = draft
    end
  end
  local thread = { root = root, source = source, tail = tail, body = body }
  state.thread = thread
  if native then native.anchor.body = nil end
  local function rows()
    local result = {}
    for line, text in ipairs(vim.api.nvim_buf_get_lines(buffer, 0, start, true)) do
      result[line] = { id = "issue:" .. line, text = text, source_line = line }
    end
    field_editor.project_rows(state, result, result[start])
    result[#result + 1] = { id = "issue:body-gap", text = tail[1], source_line = source }
    return result
  end
  thread.view = comments.attach(buffer, state.window, {}, messages, {
    source_provider = rows, popup_input = true, markdown = true, folded_message = state.message_folds,
    message_fold_key = function(item)
      return item.comment_id and "comment:" .. item.comment_id or item.id
    end,
    standalone = true, full_width = true, readonly = not native,
    before_render = function() editable.applying(replica.editable, true) end,
    after_render = function()
      editable.applying(replica.editable, false)
      replica.changedtick = vim.api.nvim_buf_get_changedtick(buffer)
      if state.staged_images then require("github.image_preview").refresh(buffer) end
    end,
    sync_editability = native and function()
      vim.bo[buffer].modifiable = false
      sync(state)
    end or nil,
  })
end

---Restore the canonical tail before applying the next host patch or snapshot.
function M.detach(state)
  local thread = state.thread
  if not thread then return end
  state.thread, state.message_folds = nil, thread.view.folded_message
  local replica = state.replica
  local buffer = replica.buffer
  local modified = vim.bo[buffer].modified
  comments.detach(buffer, false)
  if not replica.editable.native then return end
  editable.applying(replica.editable, true)
  vim.bo[buffer].modifiable = true
  vim.api.nvim_buf_set_lines(buffer, thread.source - 1, -1, true, thread.tail)
  vim.bo[buffer].modifiable = false
  editable.applying(replica.editable, false)
  replica.editable.native.anchor.body = thread.body
  replica.changedtick = vim.api.nvim_buf_get_changedtick(buffer)
  vim.bo[buffer].modified = modified
end

function M.jump(state, direction)
  if not state.thread then return end
  local ranges = state.thread.view.range_list
  local current = comments.annotation_at_cursor(vim.api.nvim_get_current_win())
  local target = direction == 1 and 1 or #ranges
  for index, range in ipairs(ranges) do
    if range.annotation == current then target = (index - 1 + direction) % #ranges + 1 end
  end
  vim.api.nvim_win_set_cursor(0, { ranges[target].first_row + 1, 0 })
end

function M.location(state)
  if not state.thread then return end
  local item = comments.annotation_at_cursor(vim.api.nvim_get_current_win())
  if not item then return end
  local block = state.replica.block[item.id .. ":label"]
  local target = block and block.metadata.target[1]
  return { block = block and item.id .. ":label" or "region:body", position = { row = 0, column = 0 },
    target = target and target.id }
end

function M.remove(state, item, confirmed)
  for index, draft in ipairs(state.replies or {}) do
    if draft == item then
      table.remove(state.replies, index)
      if draft.comment_id and not draft.id:match("^issue:pending:") then
        if not confirmed then draft.body = draft.original_body end
        draft.heading = draft.original_heading
        draft.original_body, draft.original_heading, draft.posting, draft.uncertain = nil, nil, nil, nil
        if state.thread then comments.update(state.replica.buffer, {}) end
      elseif state.thread then
        comments.remove(state.replica.buffer, draft.id)
      end
      return
    end
  end
end

function M.delete(state)
  local item = comments.annotation_at_cursor(vim.api.nvim_get_current_win())
  if item and not item.posting then M.remove(state, item) end
end

function M.compose(state, editing)
  local thread = state.thread
  if not thread then return end
  local buffer = state.replica.buffer
  local current = comments.annotation_at_cursor(vim.api.nvim_get_current_win())
  if not current then M.jump(state, 1) end
  local item = editing and (current or thread.root) or nil
  if item and item ~= thread.root and not (item.local_reply or item.comment_id) then
    state.notice("Only the description and your own replies can be edited")
    return
  end
  if item and (item.posting or item.uncertain) then
    state.notice("Wait for the reply to post or resolve the pending write before editing")
    return
  end
  local target = comments.input_target(buffer, nil, true)
  if not target then return end
  local title = item == thread.root and "Edit issue description" or item and "Edit issue reply" or "Issue reply"
  local function valid()
    return state.active and state.thread == thread and not state.host_lost
  end
  local function publish(text, _, done)
    if not valid() or state.saving or state.refreshing or state.project_saving or state.fresh_required
      or state.resolving or M.dirty(state) then
      return done("Finish the pending issue update or recovery before posting.")
    end
    local reply = item
    if reply then
      reply.original_body, reply.original_heading = reply.body, reply.heading
      reply.body = text
    else
      reply = message(vim.text.hexencode(assert(vim.uv.random(16))), "You · Draft", text, thread.source)
      reply.local_reply = true
    end
    reply.posting = true
    table.insert(state.replies, reply)
    if item then comments.update(buffer, {}) else comments.add(buffer, reply, false) end
    state.publish_reply(reply, done)
  end
  local confirm
  if not item then
    confirm = require("github.conversation").confirmation(state, publish)
  else
    confirm = function(draft, done)
      if item == thread.root then
        if item.body ~= draft.text or (state.unsynced or {}).body then
          editable.record(state.replica.editable, "body", vim.split(draft.text, "\n", { plain = true }))
          item.body = draft.text
          comments.update(buffer, {})
        end
        state.save_field("body", done)
      elseif item.body == draft.text then
        done()
      else
        require("github.images").prepare(state, { draft.text }, function(texts, failure)
          if not texts then return done(failure) end
          publish(texts[1], nil, done)
        end)
      end
    end
  end
  composer.open(target, false, function() end, nil, {
    plain = true, image_document = state, filetype = "ForgeReviewCommentInput", heading = title,
    source_caption = not vim.fn.mode():match("^[vV]") and title or nil,
    save_view = "github", save_action = "sync", initial_text = item and item.body,
    confirm_label = item and "Save changes to GitHub" or "Post comment to GitHub",
    is_current = valid, confirm = confirm,
  })
end

return M
