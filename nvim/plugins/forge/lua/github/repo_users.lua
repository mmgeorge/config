---Refresh the repository contributors that Forge caches on disk.
local cache = require("github.repo_cache")
local M = {}
local in_flight = {}

---@param metadata unknown
---@param repo string
---@param hostname string
---@return boolean
local function matches(metadata, repo, hostname)
  return type(metadata) == "table" and type(metadata.repo) == "string" and metadata.repo:lower() == repo:lower()
    and (metadata.hostname == nil or metadata.hostname == hostname)
    and type(metadata.fetched_at) == "number" and metadata.fetched_at >= 0 and metadata.fetched_at % 1 == 0
    and type(metadata.contributors) == "table"
end

---Refresh stale contributors once per repository, then remember the repository for the directory.
---@param cwd string
---@param repo string?
function M.ensure_metadata(cwd, repo)
  local normalized = cache.normalize_repo(repo)
  if not normalized or cache.metadata_fresh(normalized) then return end
  local directory, hostname = cache.repo_dir(normalized), cache.hostname()
  if in_flight[directory] then return end
  local request = {}
  in_flight[directory] = request
  local owner, name = normalized:match("^([^/]+)/([^/]+)$")
  require("forge.rpc").github.repository_metadata({
    cache_directory = directory,
    request = { repository = { hostname = hostname, owner = owner, name = name } },
  }, function(metadata, failure)
    if in_flight[directory] ~= request then return end
    in_flight[directory] = nil
    -- The directory includes the hostname, so this also rejects a changed GitHub host.
    if cache.repo_dir(normalized) ~= directory then return end
    if not failure and not matches(metadata, normalized, hostname) then
      failure = "Forge returned invalid repository metadata"
    end
    if failure then
      vim.notify("GitHub metadata refresh failed: " .. failure, vim.log.levels.ERROR, { title = "GitHub" })
      return
    end
    cache.remember_cwd_repo(cwd, normalized)
  end)
end

---Ignore a pending refresh after the repository's cache is deleted.
---@param repo string
function M.forget(repo)
  in_flight[cache.repo_dir(repo)] = nil
end

return M
