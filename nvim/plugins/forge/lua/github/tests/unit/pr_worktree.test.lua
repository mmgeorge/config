local MiniTest = require("mini.test")
local T = MiniTest.new_set()

T["issue checkout uses the complete leading number from the directory rather than the branch"] = function()
  local git = require("forge.git.git_provider")
  local worktree = require("github.pr_worktree")
  local root = vim.fn.tempname()
  local path = root .. "/812-finch"
  local original = git.run_git_at_root_async
  MiniTest.finally(function()
    git.run_git_at_root_async = original
    pcall(vim.fn.delete, path, "d")
    pcall(vim.fn.delete, root, "d")
  end)
  vim.fn.mkdir(path, "p")
  local host = require("github.repo_cache").hostname()
  git.run_git_at_root_async = function(_, args, _, reply)
    local remote = "origin\thttps://" .. host .. "/aviary/birds.git (fetch)\n"
    local listing = "worktree " .. root .. "\0\0worktree " .. path .. "\0branch refs/heads/81-wing\0\0"
    reply({ ok = true, stdout = args[1] == "remote" and remote or listing })
  end
  local found
  worktree.scan_issues(root, {
    { repo = "aviary/birds", number = 81, url = "wing" },
    { repo = "aviary/birds", number = 812, url = "finch" },
  }, function(matches) found = matches end)
  MiniTest.expect.equality(found, { finch = { root = root, path = path, branch = "81-wing" } })
end

return T
