local rpc = require("forge.rpc")
local comments = require("forge.draft_comments")
local discussions = require("forge.shared.inline_thread")
local diff_selection = require("forge.shared.diff_selection")

local M = {}

---@class ForgeDiscussionCard
---@field discussion ForgeInlineThread
---@field annotation? ForgeDraftComment
---@field head? ForgeDraftComment
---@field exchanges? ForgeInlineThreadExchange[]
---@field opening? string
---@field owns_annotation? boolean The renderer has no authored head at this placement.

---@class ForgeDiscussionCards
---@field project fun(scope: table?, state: ForgeDraftCommentState, locate: fun(anchor: table): integer?, ForgeDraftComment?)
---@field add fun(discussion: ForgeInlineThread, opening?: string): ForgeDraftComment?
---@field find fun(annotation: ForgeDraftComment?): ForgeDiscussionCard?
---@field archive_at_cursor fun(window: integer): boolean
---@field fold_changed fun(annotation: ForgeDraftComment, collapsed: boolean)
---@field reposition fun() Reconcile placements before rendering revised source rows.
---@field close fun()

---Own transient discussion cards for a document's current source comparison.
---@param notice fun(message: string)
---@return ForgeDiscussionCards
function M.attach(notice)
  local owner = {}
  local threads = require("forge.shared.thread_view").attach(notice, function(card)
    discussions.present(card.annotation, card.exchanges, card.discussion.link.fork_session_id, card.head ~= nil)
  end)
  ---@type table<string, ForgeDiscussionCard>
  local cards = threads.cards
  local scope, state, locate
  local closed = false

  local stop = threads.stop
  owner.archive_at_cursor = threads.archive_at_cursor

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
    threads.observe(card, state, true)
  end

  local function place(card, collapsed)
    local source_line, head = locate(card.discussion.link.source_anchor)
    if not source_line then stop(card) remove_annotation(card) return end
    local id = card.discussion.link.fork_session_id
    if card.annotation and ((card.owns_annotation and card.head == head) or card.annotation == head) then
      card.annotation.source_line, card.annotation.end_source_line = source_line, source_line
      return card.annotation
    end
    local previous = card.annotation
    local fold_choice = previous and state.folded_thread[tostring(previous.id)]
    remove_annotation(card)
    for _, other in threads.each() do
      if head and other.annotation == head then
        local copy = vim.tbl_extend("force", {}, head, { id = id, transient = true })
        copy.walkthrough_step = nil
        state.annotation_list[#state.annotation_list + 1] = copy
        card.annotation, card.owns_annotation, card.head = copy, true, head
        break
      end
    end
    local anchor = card.discussion.link.source_anchor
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
        discussions.present(annotation, card.exchanges, card.discussion.link.fork_session_id, head ~= nil)
      end
      watch(card)
    end
    return annotation
  end

  local function load(next_scope)
    rpc.thread_list(next_scope, function(links, failure)
      if closed or not vim.deep_equal(scope, next_scope) then return end
      if failure then notice(failure) return end
      for _, link in ipairs(links or {}) do
        local id = link.fork_session_id
        if not cards[id] and not threads.archived[id] then
          local discussion = discussions.capture({ scope = next_scope, anchor = link.source_anchor,
            label = "Discussion" }, link.origin_session_id, link)
          local card = { discussion = discussion }
          threads.insert(id, card)
          place(card, true)
        end
      end
      comments.redraw(state)
    end)
  end

  function threads.archive_changed(id, archived)
    if not scope then return end
    if not archived then load(scope) return end
    local card = cards[id]
    if not card then return end
    threads.remove(id)
    state.folded_thread[id] = nil
    remove_annotation(card)
    comments.redraw(state)
  end

  function owner.project(next_scope, next_state, next_locate)
    local same_scope = vim.deep_equal(scope, next_scope)
    local same_projection = state == next_state
    if same_scope and same_projection then
      locate = next_locate
      owner.reposition()
      return
    end
    for _, card in threads.each() do
      stop(card)
      remove_annotation(card)
    end
    if not same_scope then threads.clear() end
    scope, state, locate = next_scope, next_state, next_locate
    for _, card in threads.each() do place(card, true) end
    if not next_scope then comments.redraw(state) return end
    if same_scope then
      if next(cards) then comments.redraw(state) end
      return
    end
    load(next_scope)
  end

  function owner.reposition()
    if closed or not state then return end
    for _, card in threads.each() do place(card, true) end
  end

  function owner.add(discussion, opening)
    if closed or not state or not vim.deep_equal(scope, discussion.source.scope) then return end
    local id = discussion.link.fork_session_id
    if threads.archived[id] then return end
    local card = cards[id]
    if not card then
      card = { discussion = discussion, opening = opening }
      threads.insert(id, card)
      place(card, false)
    end
    comments.redraw(state)
    return card.annotation
  end

  function owner.find(annotation)
    if not annotation then return end
    local card = cards[tostring(annotation.id)]
    if card then return card end
    for _, candidate in threads.each() do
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
    threads.close()
  end

  return owner
end

---Capture the generated opening and the visible discussion through the selected message.
---@param card ForgeDiscussionCard
---@param reply_index? integer
---@param complete fun(context: string?, failure: string?)
function M.context(card, reply_index, complete)
  local function assemble(exchanges, failure)
    if failure then complete(nil, failure) return end
    local context = {}
    if card.head then context[1] = "Walkthrough\n" .. card.head.body end
    discussions.handoff(exchanges or {}, reply_index, card.head ~= nil, function(heading, body)
      context[#context + 1] = heading .. "\n" .. body
    end)
    complete(table.concat(context, "\n\n"))
  end
  if reply_index == 0 and card.head then assemble({}) else discussions.read(card.discussion.link, assemble, true) end
end

return M
