local M = {}

-- Use a normal window for initial document measurements. The picker and its
-- preview are temporary floats and can disappear while the host is loading.
local function source_window()
  for _, window in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
    if vim.api.nvim_win_get_config(window).relative == "" then return window end
  end
  return vim.api.nvim_get_current_win()
end

---@param item GithubSubject
---@return ForgeGithubRepositoryId?
function M.repository(item)
  local owner, name = item.repo:match("^([^/%s]+)/([^/%s]+)$")
  if owner then return { hostname = require("github.repo_cache").hostname(), owner = owner, name = name } end
end

---@param item GithubSubject
---@param cwd string
---@param background boolean
function M.open(item, cwd, background)
  if item.kind == "pr" and not background then
    require("forge.views.review.open").open_pr_number(item.number, { repo = item.repo, cwd = cwd })
    return
  end
  local repository = M.repository(item)
  if not repository then
    vim.notify("GitHub repository must use owner/repo", vim.log.levels.ERROR, { title = "GitHub" })
    return
  end
  if item.kind == "pr" then
    require("forge.views.review.document").open({
      repository = repository, number = item.number, directory = cwd,
      overview = true, window = source_window(), background = true,
    })
  else
    require("github.issue_document").open({
      kind = "issue", repository = repository, number = item.number, cwd = cwd,
      window = background and source_window() or nil, background = background,
    })
  end
end

return M
