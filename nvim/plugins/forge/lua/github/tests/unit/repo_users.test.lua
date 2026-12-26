local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
local notify = dofile("nvim/plugins/forge/tests/support/notify.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["metadata refreshes are shared, checked, and tied to the current cache"] = function()
  local users = require("github.repo_users")
  local cache = require("github.repo_cache")
  local directory = temp.directory("cache")
  local notifications = notify.capture()
  cache.set_data_dir_for_test(directory)
  local host = mock_client.new()
  local method = require("forge.rpc").github.repository_metadata
  host:defer(method)
  local function refresh()
    users.ensure_metadata(directory, "Owner/Repo")
    return host:take(method)
  end

  local request = refresh()
  users.ensure_metadata(directory, "Owner/Repo")
  eq(#host.requests, 1, { fail_reason = "metadata requests were not coalesced" })
  eq(request.spec.params.cache_directory, cache.repo_dir("Owner/Repo"))
  eq(request.spec.params.request.repository, { hostname = cache.hostname(), owner = "Owner", name = "Repo" })
  request:fail("permission denied")
  assert(notifications[#notifications].message:find("permission denied", 1, true))

  for index, invalid in ipairs({ {}, { repo = "foreign/repo", fetched_at = os.time(), contributors = {} },
    { repo = "Owner/Repo", hostname = "foreign.example", fetched_at = os.time(), contributors = {} },
    { repo = "Owner/Repo", fetched_at = -1, contributors = {} } }) do
    refresh():reply(invalid)
    eq(#notifications, index + 1)
    assert(notifications[#notifications].message:find("invalid repository metadata", 1, true))
  end
  eq(cache.repo_for_cwd(directory), nil)

  local metadata = { repo = "owner/repo", hostname = cache.hostname(), fetched_at = os.time(), contributors = {} }
  request = refresh()
  cache.set_data_dir_for_test(temp.directory("cache-changed"))
  request:reply(metadata)
  eq(cache.repo_for_cwd(directory), nil, { fail_reason = "a late reply changed another cache" })
  cache.set_data_dir_for_test(directory)

  request = refresh()
  users.forget("Owner/Repo")
  request:reply(metadata)
  eq(cache.repo_for_cwd(directory), nil, { fail_reason = "a deleted cache was restored" })
  refresh():reply(metadata)
  eq(cache.repo_for_cwd(directory), "Owner/Repo")
  eq(vim.uv.fs_stat(cache.metadata_path("Owner/Repo")), nil, { fail_reason = "Lua wrote host-owned metadata" })
end

return T
