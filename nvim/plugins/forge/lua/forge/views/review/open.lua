local notifications = require("forge.infra.notifications")
local gh = require("forge.integrations.gh")
local M = {}

local function review_document() return require("forge.views.review.document") end

---@class ForgeOpenPROptions
---@field started_at? integer
---@field cwd? string
---@field repo? string
---@field window? integer

--- Resolves the repository name string on a pull request descriptor.
---@param pr ForgeGhPR Pull request descriptor.
---@param opts? ForgeOpenPROptions Open PR options table.
---@return ForgeGhPR pr Updated pull request descriptor.
local function pr_with_resolved_repo(pr, opts)
  if pr.repo and pr.repo ~= "" then return pr end
  opts = opts or {}
  local repo = opts.repo and opts.repo ~= "" and opts.repo or gh.repo_from_pr_url(pr.url)
  if not repo then return pr end
  pr.repo = repo
  return pr
end

--- Converts a GitHub repository slug to the native review repository identity.
---@param pr ForgeGhPR Pull request descriptor.
---@param opts? ForgeOpenPROptions Open PR options table.
---@return table? repository
local function native_pr_repository(pr, opts)
  pr = pr_with_resolved_repo(pr, opts)
  local owner, name = tostring(pr.repo or ""):match("^([^/]+)/([^/]+)$")
  if not owner or not name then return nil end
  return { hostname = require("github.repo_cache").hostname(), owner = owner, name = name }
end

--- Opens the public pull-request overview through the native document owner.
---@param pr ForgeGhPR Pull request descriptor.
---@param opts? ForgeOpenPROptions Open PR options table.
---@return table? state Native review document state.
function M.open_pr(pr, opts)
  opts = opts or {}
  if not pr or not tonumber(pr.number) then return nil end
  local repository = native_pr_repository(pr, opts)
  if not repository then
    notifications.error("Forge PR open requires an owner/repository identity", "Forge")
    return nil
  end
  local cwd = opts.cwd or vim.fn.getcwd()
  return review_document().open({ directory = cwd, repository = repository, number = tonumber(pr.number), initial = pr.snapshot, window = opts.window,
    started_at = opts.started_at, overview = true })
end

--- Fetches pull request metadata by number and opens the PR overview buffer.
---@param number integer|string Pull request number or identifier.
---@param opts? ForgeOpenPROptions Open PR options table.
function M.open_pr_number(number, opts)
  opts = opts or {}
  local cwd = opts.cwd or vim.fn.getcwd()
  gh.pr_async(cwd, number, opts.repo, function(result)
    if not result.ok or not result.pr then
      notifications.error(result.message or "Unable to load GitHub pull request", "Forge")
      return
    end
    M.open_pr(result.pr, { cwd = cwd, repo = opts.repo })
  end)
end

--- Opens a native batched pull-request review document.
---@param pr ForgeGhPR Pull request descriptor.
---@param opts? ForgeOpenPROptions Open PR options table.
---@return table? state Native review document state.
function M.open_review(pr, opts)
  opts = opts or {}
  if not pr or not tonumber(pr.number) then return nil end
  local repository = native_pr_repository(pr, opts)
  if not repository then
    notifications.error("Forge review open requires an owner/repository identity", "Forge")
    return nil
  end
  local cwd = opts.cwd or vim.fn.getcwd()
  local state
  state = review_document().open({ directory = cwd, repository = repository, number = tonumber(pr.number), initial = pr.snapshot, window = opts.window, started_at = opts.started_at,
    on_open = function(opened)
      if opened == state and opened.active then review_document().begin_batched(opened) end
    end })
  return state
end

return M
