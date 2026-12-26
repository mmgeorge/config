local notifications = require("forge.infra.notifications")
local gh = require("github.gh")
local M = {}

---@class ForgeOpenPROptions
---@field started_at? integer
---@field cwd? string
---@field window? integer

---@param pr GithubPull
---@param opts? ForgeOpenPROptions
---@param mode {overview?: boolean, on_open?: fun(state: table), failure: string}
---@return table? state
local function open_document(pr, opts, mode)
  opts = opts or {}
  local owner, name = (pr.repo or ""):match("^([^/]+)/([^/]+)$")
  if not owner then
    notifications.error(mode.failure, "Forge")
    return nil
  end
  return require("forge.views.review.document").open({
    directory = opts.cwd or vim.fn.getcwd(), window = opts.window, started_at = opts.started_at,
    repository = { hostname = require("github.repo_cache").hostname(), owner = owner, name = name },
    number = pr.number, initial = pr.snapshot, overview = mode.overview, on_open = mode.on_open,
  })
end

---Open the pull request Overview.
---@param pr GithubPull
---@param opts? ForgeOpenPROptions
---@return table? state
function M.open_pr(pr, opts)
  return open_document(pr, opts, { overview = true,
    failure = "Forge PR open requires an owner/repository identity" })
end

---Load a pull request by number and open its Overview.
---@param number integer|string
---@param opts? {cwd?: string, repo?: string}
function M.open_pr_number(number, opts)
  opts = opts or {}
  local cwd = opts.cwd or vim.fn.getcwd()
  gh.pr_async(cwd, number, opts.repo, function(result)
    if not result.pr then
      notifications.error(result.message or "Unable to load GitHub pull request", "Forge")
      return
    end
    M.open_pr(result.pr, { cwd = cwd })
  end)
end

---Open the pull request and start a batched review.
---@param pr GithubPull
---@param opts? ForgeOpenPROptions
---@return table? state
function M.open_review(pr, opts)
  local state
  state = open_document(pr, opts, { failure = "Forge review open requires an owner/repository identity",
    on_open = function(opened)
      if opened == state and opened.active then require("forge.views.review.document").begin_batched(opened) end
    end })
  return state
end

return M
