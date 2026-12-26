-- Unit tests for `github.issue_index` (issue_index.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local notify = dofile("nvim/plugins/forge/tests/support/notify.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local eq = MiniTest.expect.equality

---@param handler fun(params: table, reply: fun(value?: table, failure?: string))
local function handle_storage(handler)
  stub(require("forge.client"), "request", function(spec, reply)
    eq(spec.method, "github.issue.list")
    handler(spec.params, reply)
  end)
end

local T = MiniTest.new_set({
  hooks = isolation.hooks({
    post_case = function()
      local index, cache = package.loaded["github.issue_index"], package.loaded["github.repo_cache"]
      if index then index._reset_for_test() end
      if cache then cache.set_data_dir_for_test(nil) end
    end,
  }),
})

T["search reaches older issues beyond the first sync page up to its limit"] = function()
  local index = require("github.issue_index")
  local records = {}
  for number = 1, 101 do
    records[number] = { number = number, title = "Orchard " .. number }
  end
  handle_storage(function(_, reply) reply({ issues = records }) end)
  index.load_open_issues("farm/trees", function() end)
  eq(#index.search("farm/trees", "orchard", { limit = 101 }), 101)
  eq(#index.search("farm/trees", "orchard", { limit = 10 }), 10)
end

T["open issues load once when first needed and survive a failed reload"] = function()
  local index = require("github.issue_index")
  local repo = "farm/trees"
  notify.capture()
  index._set_progress_enabled_for_test(false)
  vim.g.github_issue_index_hostname = require("github.repo_cache").hostname()
  MiniTest.finally(function() vim.g.github_issue_index_hostname = nil end)
  local queries = {}
  stub(require("forge.client"), "request", function(spec, reply)
    if spec.method == "github.issue.sync" then return reply({ refreshed = true, fetched = 1, pages = 1 }) end
    eq(spec.params.request, { operation = "open_issues" })
    queries[#queries + 1] = reply
  end)

  index.sync_repo(".", repo)
  eq(#queries, 0, { fail_reason = "sync loaded titles before a view needed them" })

  local loaded = 0
  local function on_loaded() loaded = loaded + 1 end
  eq(index.title(repo, 7, on_loaded), nil)
  index.load_open_issues("Farm/Trees", function() loaded = loaded + 1 end)
  eq({ #queries, loaded }, { 1, 0 })
  queries[1]({ issues = { { number = 7, title = "Graft pears" } } })
  eq({ loaded, index.title(repo, 7, on_loaded), index.title(repo, 8, on_loaded) }, { 2, "Graft pears", nil })
  eq(#queries, 1)

  index.sync_repo(".", repo)
  eq(index.title(repo, 7, on_loaded), "Graft pears")
  queries[2](nil, "database busy")
  eq(index.title(repo, 7, on_loaded), "Graft pears")
  index.sync_repo(".", repo)
  queries[3]({ issues = { { number = 7, title = "Graft cherries" } } })
  eq(index.title(repo, 7, on_loaded), "Graft cherries")
end

T["a sync reload replaces a slower title query"] = function()
  local index = require("github.issue_index")
  local repo = "farm/trees"
  index._set_progress_enabled_for_test(false)
  vim.g.github_issue_index_hostname = require("github.repo_cache").hostname()
  MiniTest.finally(function() vim.g.github_issue_index_hostname = nil end)
  local queries = {}
  stub(require("forge.client"), "request", function(spec, reply)
    if spec.method == "github.issue.sync" then return reply({ refreshed = true, fetched = 1, pages = 1 }) end
    queries[#queries + 1] = reply
  end)
  local loaded = 0
  index.load_open_issues(repo, function() loaded = loaded + 1 end)
  index.sync_repo(".", repo)
  queries[2]({ issues = { { number = 7, title = "New title" } } })
  queries[1]({ issues = { { number = 7, title = "Old title" } } })
  eq({ loaded, index.title(repo, 7, function() end) }, { 1, "New title" })
end

return T
