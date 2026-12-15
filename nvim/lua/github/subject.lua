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
---@param cwd string
---@param background boolean
function M.open(item, cwd, background)
  if item.kind == "pr" and not background then
    require("forge").open_pr_number(item.number, { repo = item.repo, cwd = cwd })
    return
  end
  local owner, name = item.repo:match("^([^/%s]+)/([^/%s]+)$")
  if not owner then
    vim.notify("GitHub repository must use owner/repo", vim.log.levels.ERROR, { title = "GitHub" })
    return
  end
  local repository = { hostname = require("github.repo_cache").hostname(), owner = owner, name = name }
  if item.kind == "pr" then
    require("forge.review_document").open({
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
