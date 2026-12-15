local config = require("forge.infra.config")
local notifications = require("forge.infra.notifications")
local picker = require("forge.views.picker")
local rpc = require("forge.rpc")
local terminal = require("forge.views.status.worktree_terminal")

local M = {}

local function expand_home(value)
  if value:sub(1, 2) ~= "~/" then return value end
  return vim.fs.joinpath(assert(vim.uv.os_homedir()), value:sub(3))
end

local function repository_key(path)
  path = expand_home(path)
  path = vim.fs.normalize(vim.uv.fs_realpath(path) or path, { expand_env = false })
  return vim.fn.has("win32") == 1 and vim.fn.tolower(path) or path
end

---@return ForgeWorktreeConfig?
local function settings_for(root)
  local key = repository_key(root)
  local selected
  for path, settings in pairs(config.options.worktree.repositories) do
    if repository_key(path) == key then
      if selected then
        notifications.error("Multiple worktree configurations match " .. root, "ForgeStatus")
        return
      end
      selected = settings
    end
  end
  return selected or {}
end

---@param bases ForgeWorktreeBase[]
---@param default_branch? string
local function selected_base(bases, default_branch)
  local positions = {}
  for index, base in ipairs(bases) do positions[base.reference] = index end
  if not default_branch then return positions["refs/heads/main"] or positions["refs/heads/master"] end
  if default_branch:match("^refs/") then return positions[default_branch] or 0 end
  local local_branch = positions["refs/heads/" .. default_branch]
  local remote_branch = positions["refs/remotes/" .. default_branch]
  if local_branch and remote_branch then return 0 end
  return local_branch or remote_branch or 0
end

local function open_failure(path, failure)
  local key = require("forge.shared.keymaps").view_keys_for("status", "worktree_open")[1]
  local action = key and ("Run :ForgeWorktreeOpen or press " .. key .. " in ForgeStatus to retry.")
    or "Run :ForgeWorktreeOpen to retry."
  notifications.error(("Could not open %s\n%s\n%s"):format(path, failure, action), "ForgeStatus")
end

local function open(root, checkout)
  local settings = settings_for(root)
  if not settings then return end
  terminal.open(root, checkout, function(failure)
    if failure then open_failure(checkout.path, failure) end
  end, settings.layout)
end

---@param repository ForgeWorktreeList
---@param checkout ForgeCheckout
---@param resume fun(root:string, current:ForgeCheckout)
local function verify(repository, checkout, resume)
  rpc.repository_status_context({
    operation = "worktree_verify", workspace = repository.source, root = repository.root,
    source = repository.source, checkout = checkout,
  }, function(current, failure)
    if not current then open_failure(checkout.path, failure or "Missing worktree verification") return end
    ---@cast current ForgeCheckout
    resume(repository.root, current)
  end)
end

local function progress(path, message)
  local id = "forge-worktree-" .. path
  local notice = notifications.progress(id, "ForgeStatus", function() return message .. path end)
  return function()
    notice.finish()
    notifications.withdraw(id)
  end
end

local function retry(repository, checkout, phase, diagnostic, resume)
  notifications.error(("%s failed in %s\n%s"):format(phase, checkout.path, diagnostic), "ForgeStatus")
  require("forge.infra.confirm").open({ "Retry " .. phase:lower() .. " in this worktree?", vim.fn.strtrans(checkout.path) },
    function() verify(repository, checkout, function(_, current) resume(current) end) end,
    nil, { title = "ForgeStatus" })
end

---@param repository ForgeWorktreeList
---@param checkout ForgeCheckout
---@param command? string[]
local function setup(repository, checkout, command)
  if not command then open(repository.root, checkout) return end
  local finish = progress(checkout.path, "Setting up ")
  local function failed(diagnostic)
    retry(repository, checkout, "Setup", vim.inspect(command) .. "\n" .. diagnostic,
      function(current) setup(repository, current, command) end)
  end
  local program = command[1]
  if program:match("^%.%.?[/\\]") then program = vim.fs.joinpath(checkout.path, program) end
  if vim.fn.executable(program) ~= 1 then
    finish()
    failed("Cannot execute " .. program)
    return
  end
  local started, failure = pcall(vim.system, command, {
    cwd = checkout.path, text = true,
    env = {
      FORGE_REPOSITORY_ROOT = repository.root,
      FORGE_SOURCE_WORKTREE = repository.source,
      FORGE_WORKTREE_PATH = checkout.path,
      FORGE_WORKTREE_BRANCH = checkout.branch,
    },
  }, vim.schedule_wrap(function(result)
    finish()
    if result.code ~= 0 or result.signal ~= 0 then
      failed(("Exit %d, signal %d\n%s"):format(result.code, result.signal,
        vim.trim((result.stderr or "") .. "\n" .. (result.stdout or ""))))
      return
    end
    verify(repository, checkout, open)
  end))
  if not started then
    finish()
    failed(tostring(failure))
  end
end

local function available()
  local failure = terminal.check()
  if failure then notifications.error(failure, "ForgeStatus") return false end
  return true
end

---@param repository ForgeWorktreeList
---@param checkout ForgeCheckout
---@param settings ForgeWorktreeConfig
local function prepare(repository, checkout, settings)
  local command = settings.setup and vim.tbl_map(expand_home, settings.setup)
  if not settings.copy_paths or #settings.copy_paths == 0 then
    setup(repository, checkout, command)
    return
  end
  local finish = progress(checkout.path, "Copying files into ")
  local started = vim.uv.hrtime()
  rpc.repository_status_context({
    operation = "worktree_copy", root = repository.root, checkout = checkout, copy_paths = settings.copy_paths,
  }, function(current, failure)
    finish()
    require("forge.startup_log").write("worktree.copy.complete", {
      elapsed_ms = math.floor((vim.uv.hrtime() - started) / 1e6), paths = #settings.copy_paths, ok = current ~= nil,
    })
    if not current then
      retry(repository, checkout, "Copy", failure or "Missing worktree copy result",
        function(verified) prepare(repository, verified, settings) end)
      return
    end
    ---@cast current ForgeCheckout
    setup(repository, current, command)
  end)
end

local function create(repository, base, branch, settings)
  local finish = progress(vim.fs.joinpath(repository.root, branch), "Creating ")
  rpc.repository_status_context({
    operation = "worktree_create", workspace = repository.source, root = repository.root,
    source = repository.source, base = base, branch = branch,
  }, function(checkout, failure)
    finish()
    if not checkout then notifications.error(failure or "Missing Git worktree result", "ForgeStatus") return end
    ---@cast checkout ForgeCheckout
    prepare(repository, checkout, settings)
  end)
end

local function choose_base(repository, prefix, window, alive)
  local settings = settings_for(repository.root)
  if not settings then return end
  local choices = {}
  for _, base in ipairs(repository.bases) do
    choices[#choices + 1] = { id = base.reference, label = base.reference, value = base }
  end
  local selected = selected_base(repository.bases, settings.default_branch)
  if selected == 0 then
    notifications.warn("Cannot uniquely match default branch " .. settings.default_branch .. ". Choose a base.", "ForgeStatus")
  end
  picker.open({
    title = "Base branch", host = { window_list = { window } },
    page_list = { { id = "base", option_list = choices, selected_index = selected,
      search = { start_in_normal = true }, empty_text = "No matching branches" } },
    on_confirm = function(result)
      picker.close(false)
      if not alive() then return end
      local initial = settings.branch_prefix or prefix
      require("forge.views.status.dialogs").branch_name(initial, function(name)
        if not name or not alive() then return end
        local branch = vim.trim(name)
        if branch == "" or branch == initial then return end
        terminal.preflight(function(failure)
          if failure then notifications.error(failure, "ForgeStatus") return end
          if alive() then
            create(repository, result.option.value, branch, settings)
          end
        end)
      end, repository.root)
    end,
  })
end

local function choose_checkout(repository, window, alive)
  local choices = {}
  for _, checkout in ipairs(repository.checkouts) do
    choices[#choices + 1] = {
      id = checkout.path, value = checkout,
      label = (checkout.branch or "[detached]") .. "  " .. vim.fn.strtrans(checkout.path),
    }
  end
  picker.open({
    title = "Open worktree", host = { window_list = { window } },
    page_list = { { id = "checkout", option_list = choices, search = { start_in_normal = true },
      empty_text = "No matching worktrees" } },
    on_confirm = function(result)
      if alive() then verify(repository, result.option.value, open) end
    end,
  })
end

---@param action "new"|"open"
---@param info {workspace: string, branch_prefix?: string}
---@param window integer
---@param alive? fun():boolean
function M.pick(action, info, window, alive)
  if not available() then return end
  local buffer = vim.api.nvim_win_get_buf(window)
  alive = alive or function()
    return vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == buffer
  end
  local prefix = info.branch_prefix or ""
  rpc.repository_status_context({ operation = "worktree_list", workspace = info.workspace }, function(repository, failure)
    if not alive() or vim.api.nvim_get_current_win() ~= window or vim.api.nvim_win_get_buf(window) ~= buffer then return end
    if not repository then notifications.error(failure or "Missing worktree list", "ForgeStatus") return end
    ---@cast repository ForgeWorktreeList
    if action == "new" then choose_base(repository, prefix, window, alive)
    else choose_checkout(repository, window, alive) end
  end)
end

---Choose an existing worktree from the current window's working directory.
function M.open_current()
  M.pick("open", { workspace = vim.fn.getcwd() }, vim.api.nvim_get_current_win())
end

return M
