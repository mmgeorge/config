local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local eq = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["duplicate placements detach without hiding unrelated threads"] = function()
  local placements = require("forge.shared.thread_view").placements()
  placements.insert("a", 1)
  placements.insert("b", 2, "head")
  placements.insert("a", 3)
  eq({ placements.resolve("a") }, {})
  eq({ placements.resolve("b") }, { 2, "head" })
end

T["moving a card keeps one subscription and late events cannot update a replacement"] = function()
  local events, stops, redraws = {}, 0, 0
  stub(require("forge.shared.inline_thread"), "watch", function(_, publish)
    events[#events + 1] = publish
    return function() stops = stops + 1 end
  end)
  stub(require("forge.draft_comments"), "redraw", function() redraws = redraws + 1 end)
  local view = require("forge.shared.thread_view").attach(error, function(card)
    card.annotation.replies = card.exchanges
  end)
  local state, card = {}, { annotation = {}, discussion = { link = {} } }
  view.insert("one", card)
  view.observe(card, state, true)
  card.annotation.source_line = 32
  view.observe(card, state, true)
  eq(#events, 1)
  events[1]({ "first" })
  eq(card.annotation.replies, { "first" })
  card.annotation = {}
  view.observe(card, state, true)
  events[1]({ "late" })
  eq(card.annotation.replies, nil)
  events[2]({ "new" })
  view.close()
  events[2]({ "retired" })
  eq(card.annotation.replies, { "new" })
  eq({ stops, redraws }, { 2, 2 })
end

return T
