local git = require("forge.git.git_provider")
local notifications = require("forge.infra.notifications")
local sync = require("forge.views.status.worktree_sync")
local terminal = require("forge.views.status.worktree_terminal")
local worktree = require("forge.views.status.worktree")

local M = {}

---@class GithubLocalBranch
---@field name string
---@field commit string
---@field path? string
---@field behind? boolean

---@class GithubLocalRepository
---@field directory string
---@field remote string
---@field branches table<string,GithubLocalBranch>

local function failure(message)
  notifications.error(message, "GitHub worktree")
end

local function remotes(directory, done)
  git.run_git_at_root_async(directory, { "remote", "-v" }, nil, function(result)
    local names = {}
    if result.ok then
      for line in result.stdout:gmatch("[^\r\n]+") do
        local remote, url = line:match("^(%S+)%s+(.+) %(fetch%)$")
        local base = url and require("github.link").remote_base(url)
        if base then
          local key = base:lower()
          if not names[key] or remote == "origin" then names[key] = remote end
        end
      end
    end
    done(names)
  end)
end

local function read_branches(directory, done)
  git.run_git_at_root_async(directory, {
    "for-each-ref", "--format=%(refname:strip=2)%09%(objectname)%09%(worktreepath)", "refs/heads/",
  }, nil, function(result)
    if not result.ok then failure(result.output) return end
    local branches = {}
    for line in result.stdout:gmatch("[^\r\n]+") do
      local name, commit, path = line:match("^([^\t]+)\t(%x+)\t(.*)$")
      if name then branches[name] = { name = name, commit = commit, path = path ~= "" and path or nil } end
    end
    done(branches)
  end)
end

local function repository_key(item)
  local hostname = item.hostname or require("github.repo_cache").hostname()
  return ("https://" .. hostname .. "/" .. item.repo):lower()
end

local function directories_for(cwd)
  local directories = { cwd }
  for path in pairs(require("forge.infra.config").options.worktree.repositories) do
    local root = vim.fs.normalize(path)
    if root ~= cwd then directories[#directories + 1] = root end
  end
  return directories
end

---@class GithubIssueCheckout
---@field root string
---@field path string
---@field branch? string

---@param cwd string
---@param items GithubIssueActionTarget[]
---@param done fun(matches:table<string,GithubIssueCheckout>,directories:table<string,string>)
function M.scan_issues(cwd, items, done)
  local directories, needed, matches = directories_for(cwd), {}, {}
  local sources = {}
  for _, item in ipairs(items) do
    local key = repository_key(item)
    needed[key] = needed[key] or {}
    needed[key][tostring(item.number)] = item.url
  end
  local function scan(index)
    local directory = directories[index]
    if not directory or not next(needed) then return done(matches, sources) end
    remotes(directory, function(names)
      local targets = {}
      for key in pairs(names) do
        if needed[key] then
          for _, url in pairs(needed[key]) do sources[url] = directory end
          targets[#targets + 1], needed[key] = needed[key], nil
        end
      end
      if #targets == 0 then return scan(index + 1) end
      git.run_git_at_root_async(directory, { "worktree", "list", "--porcelain", "-z" }, nil, function(result)
        if not result.ok then
          failure(result.output)
          return scan(index + 1)
        end
        local root
        for _, record in ipairs(vim.split(result.stdout, "\0\0", { plain = true })) do
          local path = record:match("^worktree ([^%z]+)")
          root = root or path
          local number = path and vim.fs.basename(path):match("^%d+")
          if number and not record:find("\0bare", 1, true) and vim.fn.isdirectory(path) == 1 then
            for _, issues in ipairs(targets) do
              local url = issues[number]
              if url and not matches[url] then
                matches[url] = { root = root, path = path, branch = record:match("%zbranch refs/heads/([^%z]+)") }
              end
            end
          end
        end
        scan(index + 1)
      end)
    end)
  end
  scan(1)
end

---@param checkout GithubIssueCheckout
---@param close fun()
function M.open_issue(checkout, close)
  if vim.fn.isdirectory(checkout.path) ~= 1 then return failure("Missing worktree: " .. checkout.path) end
  local settings = require("forge.infra.config").options.worktree.repositories[checkout.root]
  terminal.open(checkout.root, checkout, function(reason)
    if reason then return failure(reason) end
    close()
  end, settings and settings.layout)
end

local function branch_name(item, status)
  return status.fork and ("pr/" .. item.number .. "-" .. status.branch) or status.branch
end

local function find_branch(repository, item, status)
  local alias = "pr/" .. item.number .. "-" .. status.branch
  return repository.branches[branch_name(item, status)] or repository.branches[alias]
end

---Read each matching repository once, including local branches without a checkout.
---@param cwd string
---@param items GithubGhItem[]
---@param statuses table<string,GithubGhPrStatus>
---@param done fun(matches:table<string,GithubLocalRepository>)
function M.scan(cwd, items, statuses, done)
  local directories, needed, matches = directories_for(cwd), {}, {}
  for _, item in ipairs(items) do
    if statuses[item.url] then needed[repository_key(item)] = true end
  end
  local function compare(index)
    while index <= #items do
      local item = items[index]
      local repository, status = matches[repository_key(item)], statuses[item.url]
      local branch = repository and status and find_branch(repository, item, status)
      if branch and branch.commit ~= status.commit then
        -- A local branch ahead of the PR already contains its tip.
        git.run_git_at_root_async(repository.directory, { "merge-base", "--is-ancestor", status.commit, branch.commit },
          nil, function(result)
            branch.behind = not result.ok
            compare(index + 1)
          end)
        return
      end
      index = index + 1
    end
    done(matches)
  end
  local function scan(index)
    local directory = directories[index]
    if not directory or not next(needed) then compare(1) return end
    remotes(directory, function(names)
      local found = {}
      for key, remote in pairs(names) do
        if needed[key] then found[key], needed[key] = remote, nil end
      end
      if not next(found) then scan(index + 1) return end
      read_branches(directory, function(branches)
        for key, remote in pairs(found) do
          matches[key] = { directory = directory, remote = remote, branches = branches }
        end
        scan(index + 1)
      end)
    end)
  end
  scan(1)
end

---@param page table
---@param item GithubGhItem
---@return string, string?
function M.column(page, item)
  local repository = page.repositories and page.repositories[repository_key(item)]
  local status = page.statuses and page.statuses[item.url]
  local branch = repository and status and find_branch(repository, item, status)
  if not branch then return " " end
  if branch.behind then return "↓", "DiagnosticError" end
  return "", "DiagnosticOk"
end

local function source(item, status)
  return status.fork and ("refs/pull/" .. item.number .. "/head") or ("refs/heads/" .. status.branch)
end

local function open(repository, item, status, branch)
  local directory = repository.directory
  if branch then
    worktree.open_branch(directory, { reference = "refs/heads/" .. branch.name, commit = branch.commit })
    return
  end
  terminal.preflight(function(reason)
    if reason then failure(reason) return end
    local remote = repository.remote
    local reference = "refs/remotes/" .. remote .. "/" .. status.branch
    local refspec = source(item, status)
    if not status.fork then refspec = refspec .. ":" .. reference end
    git.run_git_at_root_async(directory, { "fetch", "--no-tags", "--no-prune", "--no-write-fetch-head",
      "--no-recurse-submodules", "--refmap=", "--", remote, refspec }, nil, function(result)
      if not result.ok then failure(result.output) return end
      if not status.fork then
        worktree.open_branch(directory, { reference = reference, commit = status.commit })
        return
      end
      -- Fork heads do not have a tracking branch on the base repository's remote.
      local name = branch_name(item, status)
      git.run_git_at_root_async(directory, { "branch", "--no-track", "--", name, status.commit }, nil, function(created)
        if not created.ok then failure(created.output) return end
        worktree.open_branch(directory, { reference = "refs/heads/" .. name, commit = status.commit })
      end)
    end)
  end)
end

---Resolve the selected PR against a matching local remote before changing Git.
---@param page table
---@param item GithubGhItem
---@param action "open"|"pull"
---@param close fun()
---@param refresh fun()
function M.run(page, item, action, close, refresh)
  local status = page.statuses and page.statuses[item.url]
  if not status or not status.branch then failure("PR branch information is not available yet") return end
  local key = repository_key(item)
  local repository = page.repositories and page.repositories[key]
  if not repository then failure("No local repository found for " .. item.repo .. ". Open its checkout first.") return end
  local branch = find_branch(repository, item, status)
  if action == "pull" and not branch then failure("No local branch for " .. item.repo .. "#" .. item.number) return end
  if action == "open" then close() end
  remotes(repository.directory, function(names)
    if names[key] ~= repository.remote then failure("Repository remote changed. Reopen the picker.") return end
    if action == "open" then
      open(repository, item, status, branch)
      return
    end
    if not branch then return end
    sync.fast_forward(repository.directory, repository.directory, branch.path, branch.name, branch.commit,
      { remote = repository.remote, reference = source(item, status) }, function(success)
        if success then refresh() end
      end)
  end)
end

return M
