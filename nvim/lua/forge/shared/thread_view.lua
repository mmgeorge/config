--- Own ordered thread placement and subscriptions for a single document.
local comments = require("forge.draft_comments")
local discussions = require("forge.shared.inline_thread")
local rpc = require("forge.rpc")
local M = {}
local views = {}
local archiving = {}

---Publish confirmed archive changes to every open comparison, including folded cards.
---@param session_id string
---@param archived boolean
function M.archive_changed(session_id, archived)
  for view in pairs(views) do
    view.archived[session_id] = archived or nil
    if view.archive_changed then view.archive_changed(session_id, archived) end
  end
end

---The domain supplies evidence resolution and any extra replies such as change requests.
---@param notice fun(message: string)
---@param present fun(card: table)
function M.attach(notice, present)
  local owner = { cards = {}, archived = {} }
  views[owner] = true
  local order, active = {}, {}
  local closed = false

  ---Archive only a standalone Harness card. Authored heads retain their document commands.
  ---@param window integer
  ---@return boolean handled
  function owner.archive_at_cursor(window)
    local annotation = comments.annotation_at_cursor(window)
    local card = annotation and owner.cards[tostring(annotation.id)]
    if not card or card.annotation ~= annotation or card.head then return false end
    local id, request
    if card.discussion then
      local link = card.discussion.link
      if type(link.source_anchor.walkthrough) == "table" then return false end
      id, request = link.fork_session_id, { kind = "discussion" }
    elseif card.change then
      id, request = card.change.session_id, { kind = "change_request", input_id = card.change.input_id }
    else
      return false
    end
    if archiving[id] then return true end
    archiving[id] = true
    rpc.thread_archive(id, request, function(result, failure)
      archiving[id] = nil
      if failure or not result or not result.archived then
        notice(failure or "Forge did not confirm the thread archive")
        return
      end
      M.archive_changed(id, true)
    end)
    return true
  end

  function owner.insert(id, card)
    assert(not closed and not owner.cards[id], "duplicate or retired thread")
    owner.cards[id] = card
    order[#order + 1] = card
  end

  function owner.each()
    return ipairs(order)
  end

  function owner.stop(card)
    local subscription = active[card]
    active[card] = nil
    if subscription and subscription.stop then subscription.stop() end
  end

  function owner.remove(id)
    local card = owner.cards[id]
    if not card then return end
    owner.stop(card)
    owner.cards[id] = nil
    for index, item in ipairs(order) do
      if item == card then table.remove(order, index) break end
    end
  end

  ---Keep one subscription across source moves and discard callbacks from retired placements.
  function owner.observe(card, state, visible)
    if not visible or closed or not card.annotation or not card.discussion then
      owner.stop(card)
      return
    end
    local previous = active[card]
    if previous and previous.state == state and previous.annotation == card.annotation then return end
    owner.stop(card)
    local subscription = { state = state, annotation = card.annotation }
    active[card] = subscription
    local stop = discussions.watch(card.discussion.link, function(exchanges, failure)
      if active[card] ~= subscription or subscription.annotation ~= card.annotation then return end
      if failure then notice(failure) return end
      if not exchanges or vim.deep_equal(exchanges, card.exchanges) then return end
      card.exchanges = exchanges
      present(card)
      comments.redraw(state)
    end, function() return comments.thread_profile(state) end)
    if active[card] == subscription then subscription.stop = stop else stop() end
  end

  function owner.clear()
    for _, card in ipairs(order) do owner.stop(card) end
    order = {}
    for id in pairs(owner.cards) do owner.cards[id] = nil end
  end

  function owner.close()
    closed = true
    views[owner] = nil
    owner.clear()
  end

  return owner
end

---Index only unique matches. Two placements for one identity cannot authorize a move.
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
