-- Unit tests for `forge.review_walkthrough` (review_walkthrough.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

local scope = "file:00000000000000aa"

--- Build review source rows and the fragment that owns their blocks. Each entry is a block
--- suffix under `scope` and the head-commit rows it shows, or a complete block identity.
---@param entries {[1]: string, [2]: integer?, [3]: integer?, side?: string}[]
---@return table[] rows
---@return table fragment
local function source(entries)
  local rows, fragment = {}, { block = {} }
  for index, entry in ipairs(entries) do
    local block = entry[1]:find(":", 1, true) == 1 and scope .. entry[1] or entry[1]
    local span = entry[2] and { [entry.side or "after"] = { start = entry[2], ["end"] = entry[3] } }
    fragment.block[block] = { metadata = { source_anchor = span } }
    rows[index] = { block = block, source_line = index, position = { row = 0, column = 0 } }
  end
  return rows, fragment
end

---@param step table
---@return ForgeReviewWalkthrough
local function one_step(step)
  return { stale = false, step = { vim.tbl_extend("force", {
    path = "src/worker.rs", symbol = "Worker::run", title = "Start the run", comment = "Runs once.",
    side = "after", anchor = 12, first = 10, last = 20, scope = scope,
  }, step or {}) } }
end

---@return integer? source_line Row the only step's card follows.
local function placed(walkthrough, rows, fragment)
  local annotation = require("forge.review_walkthrough").annotations(walkthrough, rows, fragment)
  return annotation[1] and annotation[1].source_line
end

T["a card follows the row that ends the signature"] = function()
  local rows, fragment = source({
    { "section:Files:00000000000000aa:title" },
    { ":group:0", 9, 14 },
    { ":source:9:9", 9, 10 },
    { ":source:11:12", 12, 13 },
    { ":source:12:13", 13, 14 },
  })
  local annotation = require("forge.review_walkthrough").annotations(one_step(), rows, fragment)
  eq(#annotation, 1)
  eq(annotation[1].source_line, 4)
  eq(annotation[1].end_source_line, 4)
  eq(annotation[1].heading, "1/1 Start the run")
  eq(annotation[1].walkthrough_label, "Worker::run")
  eq(annotation[1].body, "Runs once.")
  eq({ annotation[1].readonly, annotation[1].transient, annotation[1].walkthrough_step }, { true, true, 1 })
end

T["a card falls back to the declaration heading, then the hunk, then any row of the declaration"] = function()
  -- A semantic diff folds the body, so the innermost enclosing declaration heading stands in.
  local rows, fragment = source({
    { ":declaration:outer", 0, 40 },
    { ":declaration:inner", 10, 21 },
    { ":declaration:sibling", 30, 35 },
  })
  eq(placed(one_step(), rows, fragment), 2)

  -- A full diff whose hunk misses the signature shows the first hunk that touches the declaration.
  rows, fragment = source({
    { ":group:0", 0, 4 },
    { ":source:1:1", 1, 2 },
    { ":group:1", 16, 22 },
    { ":source:16:16", 16, 17 },
    { ":group:2", 19, 24 },
  })
  eq(placed(one_step(), rows, fragment), 3)

  rows, fragment = source({ { ":source:1:1", 1, 2 }, { ":source:18:18", 18, 19 }, { ":source:19:19", 19, 20 } })
  eq(placed(one_step(), rows, fragment), 2)

  -- Rows of another file, of the other comparison side, and outside the declaration place nothing.
  rows, fragment = source({
    { "file:00000000000000bb:source:12:12", 12, 13 },
    { ":source:12:none", 12, 13, side = "before" },
    { ":source:30:30", 30, 31 },
  })
  eq(placed(one_step(), rows, fragment), nil)
  eq(placed(one_step({ side = "before" }), rows, fragment), 2)
end

T["a whole-file comment follows the file's first diff row"] = function()
  local rows, fragment = source({
    { "file:00000000000000bb:source:0:0", 0, 1 },
    { ":group:0", 4, 8 },
    { ":source:4:4", 4, 5 },
  })
  -- The host sends JSON null for an absent anchor and title.
  local walkthrough = one_step({ symbol = "", anchor = vim.NIL, title = vim.NIL, first = 0, last = 90 })
  local annotation = require("forge.review_walkthrough").annotations(walkthrough, rows, fragment)
  eq(annotation[1].source_line, 2)
  eq(annotation[1].heading, "1/1 Walkthrough")
  eq(annotation[1].walkthrough_label, "worker.rs")
end

T["cards keep their step numbers when an earlier step has no row"] = function()
  local review = require("forge.review_walkthrough")
  local rows, fragment = source({ { ":source:12:12", 12, 13 } })
  local walkthrough = one_step()
  table.insert(walkthrough.step, 1, vim.tbl_extend("force", walkthrough.step[1], { scope = "file:00000000000000cc" }))
  local annotation = review.annotations(walkthrough, rows, fragment)
  eq(#annotation, 1)
  eq({ annotation[1].id, annotation[1].heading }, { "walkthrough:2", "2/2 Start the run" })

  -- Placing again replaces the earlier cards and leaves the reviewer's comments alone.
  local list = { { id = "draft", source_line = 1, end_source_line = 1, body = "Mine" }, annotation[1] }
  review.sync(list, walkthrough, {}, fragment)
  eq(#list, 1)
  review.sync(list, walkthrough, rows, fragment)
  eq({ list[1].id, list[2].id, #list }, { "draft", "walkthrough:2", 2 })
  walkthrough.stale = true
  review.sync(list, walkthrough, rows, fragment)
  eq(#list, 1)
end

T["next and previous stop at either end"] = function()
  local review = require("forge.review_walkthrough")
  local walkthrough = one_step()
  walkthrough.step[2], walkthrough.step[3] = walkthrough.step[1], walkthrough.step[1]
  local state = { walkthrough = walkthrough, window = -1, replica = {} }
  eq({ review.target(state, true), review.target(state, false) }, { 1, 3 })
  state.walkthrough_step = 2
  eq({ review.target(state, true), review.target(state, false) }, { 3, 1 })
  state.walkthrough_step = 3
  eq(review.target(state, true), 3)
  state.walkthrough_step = 1
  eq(review.target(state, false), 1)
  eq(review.status(state), "Walkthrough 1/3")

  state.walkthrough_progress = "Writing"
  eq(review.status(state), "Walkthrough: Writing")
  state.walkthrough_progress = nil
  state.walkthrough = { stale = true, step = {} }
  eq(review.target(state, true), nil)
  eq(review.status(state), "Walkthrough outdated")
  state.walkthrough = nil
  eq(review.target(state, true), nil)
  eq(review.status(state), nil)
end

return T
