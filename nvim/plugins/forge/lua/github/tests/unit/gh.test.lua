local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["PR statuses survive reordered search results and partial GraphQL failures"] = function()
  local gh = require("github.gh")
  local first = "https://github.com/example/one/pull/42"
  local second = "https://github.com/example/two/pull/42"
  local items = { { url = first }, { url = second } }
  local replies = {}
  gh._backend = { system_async = function(_, input, callback)
    replies[#replies + 1] = callback
    local query = vim.json.decode(assert(input)).query
    eq(query:find("reviewDecision", 1, true), nil)
    eq(query:find("messageHeadline", 1, true), nil)
    eq(query:find(vim.json.encode(first), 1, true) ~= nil, true)
    eq(query:find(vim.json.encode(second), 1, true) ~= nil, true)
  end }

  local statuses, failure
  gh.pr_status_async(nil, items, function(result, message) statuses, failure = result, message end)
  eq(#replies, 1)
  items[1], items[2] = items[2], items[1]
  local commit = { oid = "123456789", statusCheckRollup = { state = "FAILURE" } }
  local pull = { headRefName = "orchard", isCrossRepository = true, commits = { nodes = { { commit = commit } } } }
  local response = { data = { pr1 = pull, pr2 = vim.NIL }, errors = { { message = "Access denied" } } }
  replies[1]({ code = 1, stdout = vim.json.encode(response), stderr = "", output = "" })
  eq(statuses, { [first] = { ci = "failed", commit = "123456789", branch = "orchard", fork = true } })
  eq(failure, "Access denied")
end

T["a stalled branch lookup fails instead of leaving Status loading"] = function()
  local gh = require("github.gh")
  local killed, expire, delay
  stub(vim, "system", function() return { kill = function() killed = true end } end)
  stub(vim, "defer_fn", function(callback, timeout_ms)
    expire, delay = callback, timeout_ms
    return { is_closing = function() return true end }
  end)
  local result
  gh.prs_for_branch_async("orchard", "pears", function(value) result = value end)
  eq({ result, delay }, { nil, 5000 })
  expire()
  eq(killed, true)
  eq(result.ok, false)
  assert(result.message:find("timed out", 1, true))
  gh.open_pulls_async("orchard", function() end)
  eq(delay, 30000)
end

return T
