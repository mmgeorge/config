local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local eq = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["publish the latest choice with the first page"] = function()
  local view = require("forge.shared.diff_view")
  local owner = view.attach()
  local projection = { choice = {} }
  local request = assert(owner:request("file", 4, "toggle"))
  eq(owner:request("file", 4, "toggle"), nil)
  eq(request.expanded, false)
  eq(owner:request("file", 4, "open"), nil)
  eq(owner:request("file", 4, "open"), nil)
  eq(owner:finish(request), true)
  eq(owner:finish(request), false)
  local result = view.publish(request, projection, function()
    eq(projection.choice.file, false)
    return { kind = "Applied" }
  end)
  eq(result.kind, "Applied")
  eq(projection.choice.file, false)
end

T["superseded and deferred deliveries preserve the previous fold"] = function()
  local view = require("forge.shared.diff_view")
  local owner = view.attach()
  local previous = assert(owner:request("file", 4, "open"))
  local current = assert(owner:request("file", 5, "load"))
  eq(owner:finish(previous), false)
  eq(owner:request("file", 5, "toggle"), nil)
  eq(current.explicit, true)
  eq(owner:finish(current), true)
  local projection = { choice = { file = true } }
  view.publish(current, projection, function()
    eq(projection.choice.file, false)
    return { kind = "Deferred" }
  end)
  eq(projection.choice.file, true)
end

T["explicit close cancels a pending open without losing the acquisition"] = function()
  local owner = require("forge.shared.diff_view").attach()
  local request = assert(owner:request("file", 1, "open"))
  eq(owner:request("file", 1, "close"), nil)
  eq(request.expanded, false)
  eq(owner:finish(request), true)
end

T["lookahead ends one window beyond the last visible row and stops at EOF"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local view = require("forge.shared.diff_view")
  local count = 180
  stub(vim.fn, "line", function(key) return key == "w0" and 61 or 100 end)
  stub(vim.api, "nvim_win_get_height", function() return 40 end)
  stub(vim.api, "nvim_buf_line_count", function() return count end)
  eq({ view.viewport(0) }, { 61, 140 })
  count = 125
  eq({ view.viewport(0) }, { 61, 125 })
end

T["two windows share one extent and retired generations cannot settle a new input"] = function()
  local requests, sequence, recoveries, releases = {}, 0, 0, 0
  local owner = require("forge.shared.diff_view").attach({
    document = "document", instance_id = "attachment", buffer = 0,
    revision = function() return 7 end,
    next_sequence = function() sequence = sequence + 1 return sequence end,
    send = function(input, done) requests[#requests + 1] = { input = input, done = done } end,
    recover = function() recoveries = recoveries + 1 end,
    detach = function() releases = releases + 1 end,
  })
  local node = { id = "reply", generation = 1 }
  local function page(rows) return { { kind = "demand", node = node, loaded_rows = rows } } end
  owner:viewport(1, page(128))
  owner:viewport(2, page(128))
  owner:viewport(1, {})
  eq(#requests, 1)
  owner:viewport(2, page(256))
  eq(#requests, 2)
  requests[1].done({ sequence = 1, revision = 8 })
  eq(recoveries, 0)
  owner:toggle(node, false)
  owner:toggle(node, false)
  eq(requests[3].input.command.open, true)
  eq(requests[4].input.command.open, false)
  local replacement = { id = node.id, generation = 2 }
  owner:toggle(replacement, false)
  owner:retire(node)
  requests[4].done({ sequence = 4, revision = 8 })
  eq(owner.pending.reply.generation, 2)
  owner:close()
  owner:close()
  requests[5].done({ sequence = 5, revision = 8 })
  eq({ releases, recoveries, owner.pending, owner.visible }, { 1, 0, {}, {} })
end

return T
