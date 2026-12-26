local comments = require("forge.views.review.draft_comments")
local discussions = require("forge.shared.inline_thread")
local diff_selection = require("forge.shared.diff_selection")
local review_threads = require("forge.shared.review_threads")
local rpc = require("forge.rpc")

local M = {}

---@class ForgeDiscussionCard
---@field thread ForgeReviewThread
---@field scope ForgeReviewThreadScope
---@field discussion? ForgeInlineThread
---@field annotation? ForgeDraftComment
---@field head? ForgeDraftComment
---@field exchanges? ForgeInlineThreadExchange[]
---@field opening? string
---@field owns_annotation? boolean The renderer has no authored head at this placement.

---@class ForgeDiscussionCards
---@field attach fun(scope: ForgeReviewThreadScope?, state: ForgeDraftCommentState, locate: fun(anchor: ForgeRepoThreadAnchor, source_scope: ForgeRepoThreadScope): integer?, ForgeDraftComment?)
---@field add fun(scope: ForgeReviewThreadScope, thread: ForgeReviewThread, discussion?: ForgeInlineThread, collapsed?: boolean): ForgeDraftComment?
---@field find fun(annotation: ForgeDraftComment?): ForgeDiscussionCard?
---@field archive_at_cursor fun(window: integer): boolean
---@field fold_changed fun(annotation: ForgeDraftComment, collapsed: boolean)
---@field reposition fun() Reconcile placements before rendering revised source rows.
---@field reveal fun(thread_id: string, reply_index: integer?, current: fun(): boolean)
---@field close fun()

---Own transient discussion cards for a document's current source comparison.
---@param notice fun(message: string)
---@return ForgeDiscussionCards
function M.attach(notice)
  local owner = {}
  ---@type table<string, ForgeDiscussionCard>
  local cards = {}
  local order, readers, archiving, archived = {}, {}, {}, {}
  local scope, state, locate, unsubscribe
  local closed = false

  local function stop(card)
    local reader = readers[card]
    readers[card] = nil
    if reader and reader.stop then reader.stop() end
  end

  local function remove_annotation(card)
    if not card.annotation then return end
    if card.owns_annotation then
      for index, annotation in ipairs(state.annotation_list) do
        if annotation == card.annotation then table.remove(state.annotation_list, index) break end
      end
    else
      card.annotation.replies = nil
    end
    card.annotation, card.owns_annotation = nil, nil
  end

  local function watch(card)
    if readers[card] or not card.annotation then return end
    local reader = {}
    readers[card] = reader
    reader.stop = review_threads.observe(scope, card.thread, function(exchanges, failure)
      if readers[card] ~= reader then return end
      if failure then notice(failure) return end
      if not exchanges or vim.deep_equal(exchanges, card.exchanges) then return end
      card.exchanges = exchanges
      discussions.present(card.annotation, exchanges, card.head ~= nil)
      comments.redraw(state)
    end, function() return comments.thread_profile(state) end)
    if readers[card] ~= reader then reader.stop() end
  end

  local function place(card, collapsed)
    local source_line, head = locate(card.thread.anchor, card.thread.source_scope)
    if not source_line then stop(card) remove_annotation(card) return end
    local id = card.thread.thread_id
    if card.annotation and ((card.owns_annotation and card.head == head) or card.annotation == head) then
      card.annotation.source_line, card.annotation.end_source_line = source_line, source_line
      return card.annotation
    end
    local previous = card.annotation
    local fold_choice = previous and state.folded_thread[tostring(previous.id)]
    remove_annotation(card)
    for _, other in ipairs(order) do
      if head and other.annotation == head then
        local copy = vim.tbl_extend("force", {}, head, { id = id, transient = true })
        copy.walkthrough_step = nil
        state.annotation_list[#state.annotation_list + 1] = copy
        card.annotation, card.owns_annotation, card.head = copy, true, head
        break
      end
    end
    local anchor = card.thread.anchor
    local annotation = head
    if not annotation then
      local diff = anchor.kind == "pull_request"
      local range = anchor.line_range
      local label
      if diff then
        label = diff_selection.label(anchor.path, range or { anchor.line, anchor.line })
      else
        range = range or { anchor.source_line, anchor.source_line }
        label = diff_selection.plan_label(range[1], range[2])
      end
      annotation = { id = id, readonly = true, transient = true, heading = diff and "Diff" or "Plan",
        source_label = label, source_line = source_line, end_source_line = source_line, body = card.opening or "" }
    end
    if not card.annotation then
      card.owns_annotation = not head
      if not head then state.annotation_list[#state.annotation_list + 1] = annotation end
    else
      annotation = card.annotation
    end
    card.annotation, card.head = annotation, head
    local key = tostring(annotation.id)
    if not collapsed or fold_choice ~= nil then
      state.folded_thread[key] = collapsed and fold_choice == true
    elseif state.folded_thread[key] == nil then
      state.folded_thread[key] = true
    end
    if not state.folded_thread[key] then
      if card.exchanges then
        discussions.present(annotation, card.exchanges, head ~= nil)
      end
      watch(card)
    end
    return annotation
  end

  local function load(next_scope)
    rpc.review_thread_list({ scope = next_scope }, function(threads, failure)
      if closed or scope ~= next_scope then return end
      if failure then notice(failure) return end
      for _, thread in ipairs(threads or {}) do
        local id = thread.thread_id
        if not thread.archived and not cards[id] and not archived[id] then
          local card = { scope = next_scope, thread = thread, opening = thread.entries[1] and thread.entries[1].prompt }
          cards[id], order[#order + 1] = card, card
          place(card, true)
        end
      end
      comments.redraw(state)
    end)
  end

  local function remove(card)
    local id = card.thread.thread_id
    archived[id] = true
    stop(card)
    cards[id] = nil
    for index, item in ipairs(order) do
      if item == card then table.remove(order, index) break end
    end
    state.folded_thread[id] = nil
    remove_annotation(card)
    comments.redraw(state)
  end

  function owner.archive_at_cursor(window)
    local annotation = comments.annotation_at_cursor(window)
    local card = owner.find(annotation)
    if not card or card.annotation ~= annotation or annotation == card.head then return false end
    local id = card.thread.thread_id
    if archiving[id] then return true end
    archiving[id] = true
    review_threads.archive(scope, id, function(result, failure)
      archiving[id] = nil
      if failure or not result or not result.archived then notice(failure or "Forge did not confirm the thread archive") return end
      if closed or cards[id] ~= card then return end
      remove(card)
    end)
    return true
  end

  function owner.attach(next_scope, next_state, next_locate)
    local same_scope = vim.deep_equal(scope, next_scope)
    local same_comment_editor = state == next_state
    if same_scope and same_comment_editor then
      locate = next_locate
      owner.reposition()
      return
    end
    for _, card in ipairs(order) do
      stop(card)
      remove_annotation(card)
    end
    if not same_scope then
      if unsubscribe then unsubscribe() unsubscribe = nil end
      scope, cards, order, archived = next_scope, {}, {}, {}
    end
    state, locate = next_state, next_locate
    for _, card in ipairs(order) do place(card, true) end
    if not next_scope then comments.redraw(state) return end
    if same_scope then
      if next(cards) then comments.redraw(state) end
      return
    end
    unsubscribe = review_threads.subscribe(scope, function(thread)
      local card = cards[thread.thread_id]
      if thread.archived then
        archived[thread.thread_id] = true
        if card then remove(card) end
      else
        owner.add(next_scope, thread, nil, true)
      end
    end)
    load(scope)
  end

  function owner.reposition()
    if closed or not state then return end
    for _, card in ipairs(order) do place(card, true) end
  end

  function owner.reveal(thread_id, reply_index, current)
    local captured_scope = scope
    local function show(thread)
      if closed or scope ~= captured_scope or not current() then return end
      local annotation = owner.add(captured_scope, thread, nil, true)
      if not annotation then notice("The discussion has no visible review location") return end
      review_threads.read(thread, function(exchanges, failure)
        if closed or scope ~= captured_scope or not current() then return end
        if failure then notice(failure) return end
        local card = cards[thread_id]
        if not card or card.annotation ~= annotation then return end
        card.exchanges = exchanges
        discussions.present(annotation, exchanges or {}, card.head ~= nil)
        if not comments.reveal(state.buf, annotation.id, reply_index) then
          notice("The discussion message is unavailable")
          return
        end
        watch(card)
      end)
    end
    local card = cards[thread_id]
    if card then show(card.thread) return end
    rpc.review_thread_list({ scope = captured_scope }, function(threads, failure)
      if closed or scope ~= captured_scope or not current() then return end
      if failure then notice(failure) return end
      for _, thread in ipairs(threads or {}) do
        if thread.thread_id == thread_id then show(thread) return end
      end
      notice("The plan discussion is unavailable")
    end)
  end

  function owner.add(captured_scope, thread, discussion, collapsed)
    if closed or not state or thread.archived or not vim.deep_equal(scope, captured_scope) then return end
    local id = thread.thread_id
    local card = cards[id]
    if not card then
      card = { thread = thread, scope = captured_scope, discussion = discussion,
        opening = thread.entries[1] and thread.entries[1].prompt }
      cards[id], order[#order + 1] = card, card
      place(card, collapsed == true)
    elseif not vim.deep_equal(card.thread, thread) then
      stop(card)
      card.thread, card.discussion = thread, discussion or card.discussion
      if card.annotation and not state.folded_thread[tostring(card.annotation.id)] then watch(card) end
    end
    if discussion then card.discussion = discussion end
    if not collapsed and card.annotation and state.folded_thread[tostring(card.annotation.id)] then
      state.folded_thread[tostring(card.annotation.id)] = false
      watch(card)
    end
    comments.redraw(state)
    return card.annotation
  end

  function owner.find(annotation)
    if not annotation then return end
    local card = cards[tostring(annotation.id)]
    if card then return card end
    for _, candidate in ipairs(order) do
      if candidate.annotation == annotation then return candidate end
    end
  end

  function owner.fold_changed(annotation, collapsed)
    local card = owner.find(annotation)
    if not card then return end
    if collapsed then stop(card) else watch(card) end
  end

  function owner.close()
    closed = true
    if unsubscribe then unsubscribe() end
    for _, card in ipairs(order) do stop(card) end
  end

  return owner
end

---Capture the generated opening and the visible discussion through the selected message.
---@param card ForgeDiscussionCard
---@param reply_index? integer
---@param complete fun(context: string?, failure: string?, review: ForgePlanReviewComment?)
function M.context(card, reply_index, complete)
  local function assemble(exchanges, failure)
    if failure then complete(nil, failure) return end
    local context = {}
    if card.head then context[1] = "Walkthrough\n" .. card.head.body end
    discussions.handoff(exchanges or {}, reply_index, card.head ~= nil, function(heading, body)
      context[#context + 1] = heading .. "\n" .. body
    end)
    complete(table.concat(context, "\n\n"), nil, {
      body = "",
      thread_id = card.thread.thread_id,
      messages = M.review_messages(card, exchanges or {}, reply_index),
    })
  end
  if reply_index == 0 and card.head then assemble({}) return end
  review_threads.read(card.thread, assemble)
end

---Capture the visible thread content through the message the reviewer selected.
---@param card ForgeDiscussionCard
---@param exchanges ForgeInlineThreadExchange[]
---@param reply_index? integer
---@return ForgePlanReviewMessage[]
function M.review_messages(card, exchanges, reply_index)
  local opening = card.annotation
  local presented = {
    id = card.thread.thread_id,
    source_line = opening and opening.source_line or 0,
    end_source_line = opening and opening.end_source_line or 0,
    body = "",
  }
  discussions.present(presented, exchanges, card.head ~= nil)
  local messages = {}
  if presented.body ~= "" then
    messages[1] = { kind = "prompt", body = presented.body, reply_index = 0 }
  end
  for index, reply in ipairs(presented.replies or {}) do
    if reply_index and index > reply_index then break end
    local body = reply.body_lines and table.concat(reply.body_lines, "\n")
      or reply.status and reply.status[1].text
    if body then
      messages[#messages + 1] = {
        kind = reply.heading == "Question" and "prompt" or "response",
        body = body,
        reply_index = index,
      }
    end
  end
  return messages
end

---Index source rows by discussion anchor. Two rows for one anchor match nothing.
function M.placements()
  local positions = {}
  return {
    insert = function(key, line, head)
      if positions[key] == nil then positions[key] = { line, head }
      else positions[key] = false end
    end,
    resolve = function(key)
      local position = positions[key]
      if position then return position[1], position[2] end
    end,
  }
end

return M
