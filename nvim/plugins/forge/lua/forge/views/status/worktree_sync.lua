local control_keys = require("forge.shared.command_specs").controls
local notifications = require("forge.infra.notifications")
local rpc = require("forge.rpc")
local M = {}

---@type table<string,{behind:table<string,string>, updated?:number, waiting?:table<function,boolean>}>
local cache = {}
local pulling = {}
local listeners = {}

local function redraw(root)
  for callback in pairs(listeners[root] or {}) do callback() end
end

---@param cwd string
---@param done fun(behind:table<string,string>?, failure?:string)
function M.refresh(cwd, done)
  if vim.fn.executable("git") ~= 1 then done(nil, "Git is not installed") return end
  local function run(args, success)
    local ok, failure = pcall(vim.system, args, {
      cwd = cwd, text = true, stdout = true, stderr = true, env = { GIT_TERMINAL_PROMPT = "0" },
    }, vim.schedule_wrap(function(result)
      if result.code ~= 0 or result.signal ~= 0 then
        done(nil, ("git %s exited %d: %s"):format(args[2], result.code, result.stderr or ""))
        return
      end
      success(result.stdout)
    end))
    if not ok then done(nil, tostring(failure)) end
  end
  run({ "git", "fetch", "--all", "--no-tags", "--no-prune", "--no-write-fetch-head", "--no-recurse-submodules" }, function()
    run({ "git", "for-each-ref", "--format=%(refname:strip=2)%09%(objectname)%09%(upstream:trackshort)", "refs/heads" },
      function(output)
        local behind = {}
        for line in output:gmatch("[^\n]+") do
          local branch, commit, status = line:match("^([^\t]+)\t(%x+)\t(.*)$")
          if not branch then done(nil, "Invalid Git tracking result: " .. line) return end
          if status == "<" or status == "<>" then behind[branch] = commit end
        end
        done(behind)
      end)
  end)
end

---@param repository ForgeWorktreeList
---@param changed fun()
---@return fun()
function M.subscribe(repository, changed)
  local entry = cache[repository.root] or { behind = {} }
  cache[repository.root] = entry
  local callbacks = listeners[repository.root] or {}
  listeners[repository.root] = callbacks
  callbacks[changed] = true
  local function unsubscribe()
    callbacks[changed] = nil
    if not next(callbacks) then listeners[repository.root] = nil end
  end
  if entry.updated and vim.uv.now() - entry.updated < 60000 then return unsubscribe end
  if not entry.waiting then
    entry.waiting = {}
    vim.schedule(function()
      M.refresh(repository.source, function(behind, failure)
        local waiting = entry.waiting
        entry.waiting = nil
        if not behind then notifications.error(failure or "Cannot refresh upstreams", "ForgeStatus") return end
        entry.behind, entry.updated = behind, vim.uv.now()
        for callback in pairs(waiting) do callback() end
      end)
    end)
  end
  entry.waiting[changed] = true
  return function()
    unsubscribe()
    if entry.waiting then entry.waiting[changed] = nil end
  end
end

---@param root string
---@param branch string?
---@param commit string
function M.column(root, branch, commit)
  if branch and pulling[root] == branch then
    return "◉", { { "◉", "ForgeHarnessProgress" } }
  end
  local entry = cache[root]
  if branch and entry and entry.behind[branch] == commit then
    return "↓", { { "↓", "ForgePickerSelected" } }
  end
  return " ", {}
end

---@param message string
function M.failure(message)
  local popup = require("forge.infra.popup_window")
  local lines = vim.split(message, "\n", { plain = true })
  local width = math.max(1, math.min(80, vim.o.columns - 4))
  local height = 0
  for _, line in ipairs(lines) do
    height = height + math.max(1, math.ceil(vim.fn.strdisplaywidth(line) / width))
  end
  local buffer, window = popup.open({
    relative = "editor", title = "Pull failed", filetype = "ForgePullError",
    width = width, height = math.min(height, vim.o.lines - 4), wrap = true, zindex = 105,
  })
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, lines)
  vim.bo[buffer].modifiable = false
  for _, key in ipairs(control_keys.acknowledge) do
    vim.keymap.set("n", key, function() popup.close(window) end, { buffer = buffer, nowait = true, desc = "Dismiss" })
  end
end

---Fast-forward a local branch from its upstream or an explicit PR ref.
---@param root string
---@param cwd string
---@param path string?
---@param branch string
---@param commit string
---@param target {remote:string,reference:string}?
---@param done fun(success:boolean)
function M.fast_forward(root, cwd, path, branch, commit, target, done)
  if pulling[root] then done(false) M.failure("Pull already in progress") return end
  if vim.fn.executable("git") ~= 1 then done(false) M.failure("Git is not installed") return end
  local ref = "refs/heads/" .. branch
  pulling[root] = branch
  redraw(root)
  local function fail(message)
    pulling[root] = nil
    redraw(root)
    done(false)
    M.failure("Cannot pull " .. branch .. ": " .. message)
  end
  local function run(args, success)
    local ok, failure = pcall(vim.system, args, {
      cwd = path or cwd, text = true, stdout = true, stderr = true,
      env = { GIT_TERMINAL_PROMPT = "0" },
    }, vim.schedule_wrap(function(result)
      if result.code ~= 0 or result.signal ~= 0 then
        local message = vim.trim((result.stderr or "") .. "\n" .. (result.stdout or ""))
        fail(message ~= "" and message or ("git " .. args[2] .. " exited " .. result.code))
        return
      end
      success((result.stdout or ""):gsub("[\r\n]+$", ""))
    end))
    if not ok then fail(tostring(failure)) end
  end
  local function finish()
    pulling[root] = nil
    redraw(root)
    if cache[root] then cache[root].updated = nil end
    done(true)
  end
  run({ "git", "for-each-ref", "--format=%(refname)%09%(objectname)%09%(upstream:remotename)%09%(upstream:remoteref)", ref },
    function(output)
      local name, oid, remote, source = output:match("^([^\t]+)\t(%x+)\t([^\t]*)\t([^\n]*)$")
      if name ~= ref or oid ~= commit then fail("Branch changed since selection") return end
      if target then
        remote, source = target.remote, target.reference
      elseif remote == "" or not vim.startswith(source, "refs/heads/") then
        fail("No tracking branch")
        return
      end
      if not path then
        -- A non-forced fetch refuses non-fast-forwards and checked-out destinations.
        run({ "git", "fetch", "--no-tags", "--no-prune", "--no-recurse-submodules", "--refmap=", "--",
          remote, source .. ":" .. ref }, finish)
        return
      end

      run({ "git", "symbolic-ref", "HEAD" }, function(head)
        if head ~= ref then fail("Worktree switched branches") return end
        run({ "git", "status", "--porcelain", "--untracked-files=normal" }, function(status)
          if status ~= "" then fail("Worktree has local changes") return end
          run({ "git", "pull", "--ff-only", "--no-rebase", "--no-autostash", "--no-recurse-submodules",
            "--", remote, source }, finish)
        end)
      end)
    end)
end

---@param repository ForgeWorktreeList
---@param branch string
---@param commit string
---@param operation "worktree_list"|"worktree_branches"
---@param reload fun(updated:ForgeWorktreeList)
function M.pull(repository, branch, commit, operation, reload)
  local path
  for _, checkout in ipairs(repository.checkouts) do
    if checkout.branch == branch then path = checkout.path end
  end
  M.fast_forward(repository.root, repository.source, path, branch, commit, nil, function(success)
    if not success then return end
    rpc.repository_status_context({ operation = operation, workspace = repository.source }, function(updated, failure)
      if not updated then notifications.error(failure or "Cannot reload worktrees", "ForgeStatus") return end
      reload(updated)
    end)
  end)
end

return M
