-- Unit tests for `forge.block_sequence` (block_sequence.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["block_sequence"] = function()
  local Sequence = require("forge.block_sequence")

  local function entry(id, count)
    return { id = id, entry = { row_count = count, metadata = {} } }
  end

  local sequence = Sequence.new()
  local reference = {}
  local function verify()
    assert(sequence:count() == #reference)
    local start = 0
    for index, item in ipairs(reference) do
      assert(sequence:at(index - 1).id == item.id)
      local actual_index, actual_start = sequence:position(item.id)
      assert(actual_index == index - 1 and actual_start == start)
      for row = start, start + item.entry.row_count - 1 do
        assert(sequence:locate(row).id == item.id)
      end
      start = start + item.entry.row_count
    end
    assert(sequence:rows() == start)
    assert(sequence:locate(start) == nil)
    local function check(node, parent)
      if not node then return 0 end
      assert(node.parent == parent)
      local left, right = check(node.left, node), check(node.right, node)
      assert(math.abs(left - right) <= 1, "unbalanced sequence")
      assert(node.height == math.max(left, right) + 1)
      return node.height
    end
    check(sequence.root, nil)
    local first, last = math.floor(start / 3), math.floor(start * 2 / 3)
    local expected, actual, position = {}, {}, 0
    for _, item in ipairs(reference) do
      if position <= last and position + item.entry.row_count >= first then
        expected[#expected + 1] = { item.id, position }
      end
      position = position + item.entry.row_count
    end
    sequence:visit_range(first, last, function(node, row) actual[#actual + 1] = { node.id, row } end)
    eq(actual, expected, { fail_reason = "inclusive range traversal lost a block boundary" })
  end

  math.randomseed(4701)
  for iteration = 1, 500 do
    local position = math.random(0, #reference)
    local removed = math.random(0, math.min(4, #reference - position))
    local inserted = {}
    for offset = 1, math.random(0, 4) do
      inserted[offset] = entry(iteration .. ":" .. offset, math.random(0, 4))
    end
    sequence:begin()
    sequence:splice(position, removed, inserted)
    sequence:rollback()
    verify()
    sequence:splice(position, removed, inserted)
    for _ = 1, removed do table.remove(reference, position + 1) end
    for offset, item in ipairs(inserted) do table.insert(reference, position + offset, item) end
    verify()
  end
  sequence = Sequence.new()
  local batch = {}
  for index = 1, 10000 do batch[index] = entry(tostring(index), 1) end
  sequence:splice(0, 0, batch)
  sequence.visits = 0
  sequence:begin()
  sequence:update("5000", { row_count = 2, metadata = {} })
  local _, start = sequence:position("9999")
  assert(start == 9999)
  assert(sequence.visits < 64, "small update traversed unrelated blocks")
  sequence:rollback()
  assert(sequence:rows() == 10000)
  sequence.visits = 0
  local found = {}
  sequence:visit_range(5000, 5000, function(node) found[#found + 1] = node.id end)
  eq(found, { "5000", "5001" })
  assert(sequence.visits < 64, "local range lookup traversed unrelated blocks")
end

T["compact_runs_keep_identifiers_and_order_across_local_edits"] = function()
  local Sequence = require("forge.block_sequence")
  local entries = {}
  for i = 1, 2000 do entries[i] = { id = "file:" .. i, entry = { row_count = 1, compact = true } } end
  local sequence = Sequence.from(entries, nil, true)
  assert(vim.tbl_count(sequence.node) < 200, "materialized all row nodes before first use")
  for _, index in ipairs({ 1, 1000, 1999, 2000 }) do
    eq({ sequence:position("file:" .. index) }, { index - 1, index - 1 })
  end
  sequence:begin()
  sequence:splice(999, 1, { { id = "body", entry = { row_count = 17 } } })
  assert(not sequence.node["file:1000"])
  eq({ sequence:position("file:1750") }, { 1749, 1765 })
  sequence:rollback()
  eq({ sequence:position("file:1750") }, { 1749, 1749 })
  assert(not sequence.node.body and sequence:locate(999).id == "file:1000")
  sequence:splice(496, 40, { { id = "replacement", entry = { row_count = 3 } } })
  for i = 497, 536 do assert(not sequence.node["file:" .. i]) end
  for i = 537, 2000 do
    local offset = i - 1 - 37
    eq(sequence:locate(offset).id, "file:" .. i)
    eq({ sequence:position("file:" .. i) }, { i - 1 - 39, offset })
  end
end

return T
