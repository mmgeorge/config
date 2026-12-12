local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })
local eq = MiniTest.expect.equality

---Build a replica whose physical rows map to `rows[row + 1] = { file, block, offset }`.
local function fake_replica(rows, blocks)
  local replica = { file = {}, source_entry = {} }
  for _, row in ipairs(rows) do
    replica.file[row.file] = replica.file[row.file]
      or { record = { path = row.file .. ".lua", section = "unstaged", generation = 1 } }
  end
  for id, block in pairs(blocks) do
    replica.source_entry[id] = { text = block.text, metadata = { source_anchor = block.anchor } }
  end
  stub(require("forge.status_render"), "locate", function(_, row)
    local current = rows[row + 1]
    if not current then return nil end
    return { location = { kind = "hunk", file = current.file }, block = current.block,
      position = { row = current.offset } }
  end)
  return replica
end

T["discussion_context_adds_linked_fence_for_contiguous_new_side"] = function()
  local diff_questions = require("forge.views.status.diff_questions")
  local workspace = vim.fn.tempname()
  local added = { text = { "alpha", "beta" }, anchor = { after = { start = 4, ["end"] = 6 } } }

  local contiguous = fake_replica({
    { file = "a", block = "b1", offset = 0 },
    { file = "a", block = "b1", offset = 1 },
  }, { b1 = added })
  local fence = diff_questions._source_fence(contiguous, 0, 1, workspace)
  eq(fence ~= nil, true)
  eq(fence[1]:match("^```%S* a%.lua#L5%-L6$") ~= nil, true)
  eq(fence[2], "alpha")
  eq(fence[3], "beta")

  local two_files = fake_replica({
    { file = "a", block = "b1", offset = 0 },
    { file = "b", block = "b1", offset = 1 },
  }, { b1 = added })
  eq(diff_questions._source_fence(two_files, 0, 1, workspace), nil)

  local gap = fake_replica({
    { file = "a", block = "b1", offset = 0 },
    { file = "a", block = "b2", offset = 0 },
  }, { b1 = added, b2 = { text = { "far" }, anchor = { after = { start = 9, ["end"] = 10 } } } })
  eq(diff_questions._source_fence(gap, 0, 1, workspace), nil)

  local removed = fake_replica({
    { file = "a", block = "b1", offset = 0 },
  }, { b1 = { text = { "gone" }, anchor = { before = { start = 2, ["end"] = 3 } } } })
  eq(diff_questions._source_fence(removed, 0, 0, workspace), nil)
end

return T
