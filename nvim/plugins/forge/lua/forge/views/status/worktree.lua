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
local function settings_for(root, project)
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
  if not project then return selected or {} end
  local merged = vim.tbl_extend("force", selected or {}, project)
  local ok, failure = pcall(config.validate_worktree, { repositories = { [root] = merged } })
  if not ok then
    notifications.error("Invalid .forge/config.toml: " .. tostring(failure), "ForgeStatus")
    return
  end
  return merged
end

---@param bases ForgeWorktreeBase[]
---@param default_branch? string
local function selected_base(bases, default_branch)
  local positions = {}
  for index, base in ipairs(bases) do positions[base.reference] = index end
  if not default_branch then
    return positions["refs/heads/main"] or positions["refs/heads/trunk"] or positions["refs/heads/master"]
  end
  if default_branch:match("^refs/") then return positions[default_branch] or 0 end
  local local_branch = positions["refs/heads/" .. default_branch]
  local remote_branch = positions["refs/remotes/" .. default_branch]
  if local_branch and remote_branch then return 0 end
  return local_branch or remote_branch or 0
end

local function open_failure(path, failure)
  local key = require("forge.shared.keymap_setup").view_keys_for("status", "worktree_open")[1]
  local action = key and ("Run :ForgeWorktreeOpen or press " .. key .. " in ForgeStatus to retry.")
    or "Run :ForgeWorktreeOpen to retry."
  notifications.error(("Could not open %s\n%s\n%s"):format(path, failure, action), "ForgeStatus")
end

local function open(root, checkout, panes, handoff)
  local settings = settings_for(root)
  if not settings then return end
  terminal.open(root, checkout, function(failure)
    if failure then open_failure(checkout.path, failure)
    elseif handoff then notifications.info("Prompt submitted in " .. checkout.path, "ForgeHarness") end
  end, settings.layout, panes, handoff)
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
---@param ready fun(root:string, current:ForgeCheckout)
local function setup(repository, checkout, command, ready)
  if not command then ready(repository.root, checkout) return end
  local finish = progress(checkout.path, "Setting up ")
  local function failed(diagnostic)
    retry(repository, checkout, "Setup", vim.inspect(command) .. "\n" .. diagnostic,
      function(current) setup(repository, current, command, ready) end)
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
    verify(repository, checkout, ready)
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

local function link_directories(root, destination, links)
  for name, source in pairs(links) do
    local target = vim.fs.joinpath(root, source)
    local link = vim.fs.joinpath(destination, name)
    local stat = vim.uv.fs_lstat(target)
    if not stat or stat.type ~= "directory" then return "Expected a shared directory: " .. target end
    local existing = vim.uv.fs_lstat(link)
    if existing then
      if existing.type ~= "link" or repository_key(link) ~= repository_key(target) then
        return "Refusing to overwrite " .. link
      end
    else
      local ok, failure = vim.uv.fs_symlink(target, link, { dir = true, junction = vim.fn.has("win32") == 1 })
      if not ok then return failure end
    end
  end
end

---@param repository ForgeWorktreeList
---@param checkout ForgeCheckout
---@param settings ForgeWorktreeConfig
---@param ready fun(root:string, current:ForgeCheckout)
local function prepare(repository, checkout, settings, ready)
  local function initialize(current)
    local failure = link_directories(repository.root, current.path, settings.symlink_paths or {})
    if failure then
      retry(repository, current, "Link", failure, initialize)
      return
    end
    setup(repository, current, settings.setup and vim.tbl_map(expand_home, settings.setup), ready)
  end
  if not settings.copy_paths or #settings.copy_paths == 0 then
    initialize(checkout)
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
        function(verified) prepare(repository, verified, settings, ready) end)
      return
    end
    ---@cast current ForgeCheckout
    initialize(current)
  end)
end

local function create(repository, base, branch, settings, mode, ready)
  local finish = progress(vim.fs.joinpath(repository.root, branch), "Creating ")
  rpc.repository_status_context({
    operation = "worktree_create", workspace = repository.source, root = repository.root,
    source = repository.source, base = base, branch = branch, mode = mode,
  }, function(checkout, failure)
    finish()
    if not checkout then notifications.error(failure or "Missing Git worktree result", "ForgeStatus") return end
    ---@cast checkout ForgeCheckout
    prepare(repository, checkout, settings, ready or open)
  end)
end

local function branch_picker(repository, window, alive, selected, title, confirm)
  local markers = require("forge.views.picker.markers")
  local worktrees = require("forge.views.status.worktree_picker")
  local function marker(id)
    return worktrees.branch_marker(repository.root, id)
  end
  local closed, pending, hidden = false, nil, nil
  local spec
  local function refresh()
    if not closed and alive() then picker.update(spec()) end
  end
  local filters = require("forge.views.status.branch_filters").load(repository.root, refresh)
  if not filters then return end
  local function pin(context)
    local option = context.option
    if option and markers.set(marker(option.id), "pinned", not option.pinned) then refresh() end
  end
  local checked_out = {}
  local current
  local function remove(base)
    pending = base.reference
    worktrees.remove_branch(repository, base, function() return not closed and alive() end, function()
      hidden = base.reference
      refresh()
    end, function(removed)
      pending, hidden = nil, nil
      if removed then
        checked_out[base.reference] = nil
        if current == removed.branch then current = nil end
      end
      refresh()
    end)
  end
  local tips = repository.tips or {}
  for _, checkout in ipairs(repository.checkouts) do
    if checkout.branch then checked_out["refs/heads/" .. checkout.branch] = true end
    if checkout.path == repository.source then current = checkout.branch end
  end
  local columns_for = worktrees.columns
  local pulls = require("forge.views.status.worktree_pr")
  local sync = require("forge.views.status.worktree_sync")
  local rows, unsubscribe, cancel_sync
  local function fill(columns, segments, name, commit, remote)
    columns[5], segments[5] = pulls.column(pulls.lookup(repository.root, name, commit, remote))
  end
  local function page(id, label, prefix)
    local options = {}
    for _, base in ipairs(repository.bases) do
      if base.reference ~= hidden and vim.startswith(base.reference, prefix) then
        local label = base.reference:sub(#prefix + 1)
        local name = id == "remote" and label:gsub("^[^/]+/", "") or label
        local pinned = vim.fn.filereadable(marker(base.reference) .. ".pinned") == 1
        if filters.matches(name, pinned) then
          local revision = tips[base.reference]
          local display = id == "local" and label == current and "*" .. label or label
          local columns, segments = columns_for(display, base.commit, revision, checked_out[base.reference])
          fill(columns, segments, name, base.commit, id == "remote")
          local branch = id == "local" and name or nil
          columns[3], segments[3] = sync.column(repository.root, branch, base.commit)
          rows[#rows + 1] = { columns = columns, segments = segments, name = name, branch = branch, commit = base.commit }
          options[#options + 1] = {
            id = base.reference, label = label, value = base, pinned = pinned,
            columns = columns, column_segments = segments, search_text = label .. " " .. columns[4],
          }
        end
      end
    end
    table.sort(options, function(a, b)
      if a.pinned ~= b.pinned then return a.pinned end
      local left, right = tips[a.id].committed_at, tips[b.id].committed_at
      if left ~= right then return left > right end
      return a.id < b.id
    end)
    local index
    for i, option in ipairs(options) do
      if option.id == selected then index = i end
    end
    local actions = {
      { command = "toggle_pin", desc = "Pin or unpin branch", show_hint = "after_search", callback = pin },
    }
    if id == "local" then
      actions[#actions + 1] = { command = "pull_branch", show_hint = "after_search", callback = function(context)
        if not context.option or pending then return end
        local base = context.option.value
        sync.pull(repository, context.option.label, base.commit, "worktree_branches", function(updated)
          if closed or not alive() then return end
          repository.bases, repository.checkouts = updated.bases, updated.checkouts
          tips = updated.tips or {}
          refresh()
        end)
      end }
      actions[#actions + 1] = { command = "delete_entry", desc = "Delete local branch", show_hint = "after_search",
        callback = function(context)
          if not pending and context.option and vim.startswith(context.option.id, "refs/heads/") then
            remove(context.option.value)
          end
        end }
    end
    return { id = id, title = label, option_list = options, selected_index = index, action_list = actions,
      column_headers = { "Activity", "Branch", " ", "HEAD", "PR" },
      fixed_column = pulls.fixed_column,
      search = { start_in_normal = true }, empty_text = "No matching " .. id .. " branches" }
  end
  spec = function()
    rows = {}
    local right, highlight = filters.header()
    return {
      owner = "worktree-branches", title = title, host = { window_list = { window } }, page_navigation = "tabs",
      action_list = filters.actions, header_right = right, header_right_hl = highlight, show_page_counter = true,
      page_list = { page("local", "Local", "refs/heads/"), page("remote", "Remote", "refs/remotes/") },
      on_dispose = function()
        closed = true
        unsubscribe()
        cancel_sync()
      end,
      on_confirm = function(result)
        if pending == result.option.id then return false end
        return confirm(result)
      end,
    }
  end
  local initial = spec()
  if initial.page_list[2].selected_index then initial.initial_page = 2 end
  unsubscribe = pulls.subscribe(repository, function()
    if closed or not alive() then return end
    for _, row in ipairs(rows) do fill(row.columns, row.segments, row.name, row.commit, row.branch == nil) end
    picker.redraw("worktree-branches")
  end)
  cancel_sync = sync.subscribe(repository, function()
    if closed or not alive() then return end
    for _, row in ipairs(rows) do
      row.columns[3], row.segments[3] = sync.column(repository.root, row.branch, row.commit)
    end
    picker.redraw("worktree-branches")
  end)
  picker.open(initial)
end

local function branch_prefix(settings, prefix)
  return settings.branch_prefix or prefix or config.options.branch_prefix or ""
end

local function with_preferences(workspace, ready)
  require("forge.shared.diff_preferences").load(workspace, function(preferences)
    rpc.repository_status_context({ operation = "worktree_branches", workspace = workspace }, function(repository, failure)
      if repository and preferences.branch_prefix ~= nil then
        repository.worktree = vim.tbl_extend("force", { branch_prefix = preferences.branch_prefix }, repository.worktree or {})
      end
      ready(repository, failure)
    end)
  end)
end

local function initial_prefix(repository, settings)
  local prefix = require("forge.git.repo_config").read(repository.source).branch_prefix
  return branch_prefix(settings, type(prefix) == "string" and prefix ~= "" and prefix or nil)
end

---@param workspace string
---@param number integer
---@param title string
---@param prompt string
function M.for_issue(workspace, number, title, prompt)
  if not available() then return end
  with_preferences(workspace, function(repository, failure)
    if not repository then return notifications.error(failure or "Missing worktree list", "ForgeStatus") end
    ---@cast repository ForgeWorktreeList
    local settings = settings_for(repository.root, repository.worktree)
    if not settings then return end
    local function launch(root, checkout)
      terminal.open(root, checkout, function(reason)
        if reason then notifications.error(reason, "ForgeHarness") end
      end, settings.layout, nil, { workspace = checkout.path, initial_prompt = prompt })
    end
    local checkout
    for _, current in ipairs(repository.checkouts) do
      if vim.fs.basename(current.path):match("^%d+") == tostring(number) then
        if checkout then return notifications.error("Multiple worktrees match issue " .. number, "ForgeStatus") end
        checkout = current
      end
    end
    if checkout then return verify(repository, checkout, launch) end
    local stem = initial_prefix(repository, settings) .. number
    local branch, existing
    for _, base in ipairs(repository.bases) do
      local name = base.reference:match("^refs/heads/(.+)$")
      if name and (name == stem or vim.startswith(name, stem .. "_")) then
        if existing then return notifications.error("Multiple branches match issue " .. number, "ForgeStatus") end
        existing, branch = base, name
      end
    end
    terminal.preflight(function(reason)
      if reason then return notifications.error(reason, "ForgeStatus") end
      if existing then return create(repository, existing, branch, settings, "local", launch) end
      local index = selected_base(repository.bases, settings.default_branch)
      local base = index and repository.bases[index]
      if not base then return notifications.error("Cannot determine the default worktree branch", "ForgeStatus") end
      require("forge.views.harness.worktree").name_branch(repository.source, vim.json.encode(title), function(name)
        create(repository, base, stem .. "_" .. name, settings, nil, launch)
      end)
    end)
  end)
end

---Capture the current branch before releasing the originating session.
---@param workspace string
---@param start fun(create_branch:fun(name:string, handoff:ForgeWorktreeHandoff))
function M.from_current(workspace, start)
  if not available() then return end
  with_preferences(workspace, function(repository, failure)
    if not repository then notifications.error(failure or "Missing worktree list", "ForgeStatus") return end
    ---@cast repository ForgeWorktreeList
    local settings = settings_for(repository.root, repository.worktree)
    if not settings then return end
    local initial = initial_prefix(repository, settings)
    for _, checkout in ipairs(repository.checkouts) do
      if checkout.path == repository.source and checkout.branch then
        local base = { reference = "refs/heads/" .. checkout.branch, commit = checkout.commit }
        terminal.preflight(function(reason)
          if reason then notifications.error(reason, "ForgeStatus") return end
          start(function(name, handoff)
            create(repository, base, initial .. name, settings, nil, function(root, current)
              handoff.workspace = current.path
              open(root, current, nil, handoff)
            end)
          end)
        end)
        return
      end
    end
    notifications.error("Run /worktree from a checkout on a local branch.", "ForgeHarness")
  end)
end

local function choose_base(repository, prefix, window, alive)
  local settings = settings_for(repository.root, repository.worktree)
  if not settings then return end
  local selected = selected_base(repository.bases, settings.default_branch)
  if selected == 0 then
    notifications.warn("Cannot uniquely match default branch " .. settings.default_branch .. ". Choose a base.", "ForgeStatus")
  end
  local default = selected and repository.bases[selected]
  branch_picker(repository, window, alive, default and default.reference, "Base branch", function(result)
      picker.close(false)
      if not alive() then return end
      local initial = branch_prefix(settings, prefix)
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
  end)
end

local function open_branch(repository, base, settings, alive)
  local name = base.reference:match("^refs/heads/(.+)$")
  if name then
    for _, checkout in ipairs(repository.checkouts) do
      if checkout.branch == name then
        verify(repository, checkout, open)
        return
      end
    end
  end
  local branch = name or base.reference:match("^refs/remotes/[^/]+/(.+)$")
  if not branch then notifications.error("Invalid remote branch: " .. base.reference, "ForgeStatus") return end
  terminal.preflight(function(failure)
    if failure then notifications.error(failure, "ForgeStatus") return end
    if alive() then create(repository, base, branch, settings, name and "local" or "remote") end
  end)
end

local function choose_branch(repository, window, alive)
  local settings = settings_for(repository.root, repository.worktree)
  if not settings then return end
  branch_picker(repository, window, alive, nil, "Worktree from branch", function(result)
    picker.close(false)
    if alive() then open_branch(repository, result.option.value, settings, alive) end
  end)
end

---Open a verified PR branch through the same checkout and setup flow as the branch picker.
---@param workspace string
---@param base ForgeWorktreeBase
function M.open_branch(workspace, base)
  if not available() then return end
  local window, buffer = vim.api.nvim_get_current_win(), vim.api.nvim_get_current_buf()
  local function alive()
    return vim.api.nvim_get_current_win() == window and vim.api.nvim_get_current_buf() == buffer
  end
  rpc.repository_status_context({ operation = "worktree_branches", workspace = workspace }, function(repository, failure)
    if not alive() then return end
    if not repository then notifications.error(failure or "Missing worktree list", "ForgeStatus") return end
    ---@cast repository ForgeWorktreeList
    local settings = settings_for(repository.root, repository.worktree)
    if not settings then return end
    for _, candidate in ipairs(repository.bases) do
      if candidate.reference == base.reference and candidate.commit == base.commit then
        open_branch(repository, candidate, settings, alive)
        return
      end
    end
    notifications.error("PR branch changed. Reopen the picker.", "ForgeStatus")
  end)
end

---Start the pane read before Git and deliver it once, whichever reply arrives first.
---@return fun(consume:fun(active?:ForgeWorktreeActive, failure?:string, panes?:ForgeWorktreePane[]))
local function discover()
  local active, failure, panes, waiting
  terminal.workspaces(function(matches, reason, snapshot)
    active, failure, panes = matches, reason, snapshot
    if waiting then waiting(active, failure, panes) end
  end)
  return function(consume)
    if active or failure then consume(active, failure, panes) else waiting = consume end
  end
end

local function choose_checkout(repository, window, alive, workspaces, started)
  require("forge.views.status.worktree_picker").open(repository, window, alive, function(checkout)
    if not alive() then return end
    local selected = vim.uv.hrtime()
    local fresh = discover()
    verify(repository, checkout, function(root, current)
      require("forge.startup_log").write("worktree.verified", { elapsed_us = math.floor((vim.uv.hrtime() - selected) / 1000) })
      fresh(function(_, failure, panes)
        if failure then open_failure(current.path, failure) return end
        open(root, current, panes)
      end)
    end)
  end, workspaces, started)
end

---@param action "new"|"open"|"branch"
---@param info {workspace: string, branch_prefix?: string}
---@param window integer
---@param alive? fun():boolean
function M.pick(action, info, window, alive)
  local started = vim.uv.hrtime()
  if not available() then return end
  local buffer = vim.api.nvim_win_get_buf(window)
  alive = alive or function()
    return vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == buffer
  end
  local prefix = info.branch_prefix
  local operation = action == "open" and "worktree_list" or "worktree_branches"
  local workspaces = action == "open" and discover() or nil
  rpc.repository_status_context({ operation = operation, workspace = info.workspace }, function(repository, failure)
    if not alive() or vim.api.nvim_get_current_win() ~= window or vim.api.nvim_win_get_buf(window) ~= buffer then return end
    if not repository then notifications.error(failure or "Missing worktree list", "ForgeStatus") return end
    ---@cast repository ForgeWorktreeList
    if action == "new" then
      require("forge.shared.diff_preferences").load(info.workspace, function(preferences)
        if alive() then choose_base(repository, preferences.branch_prefix or prefix, window, alive) end
      end)
    elseif action == "branch" then choose_branch(repository, window, alive)
    else
      require("forge.startup_log").write("worktree.list", { elapsed_us = math.floor((vim.uv.hrtime() - started) / 1000) })
      choose_checkout(repository, window, alive, workspaces, started)
    end
  end)
end

---Choose an existing worktree from the current window's working directory.
function M.open_current()
  M.pick("open", { workspace = vim.fn.getcwd() }, vim.api.nvim_get_current_win())
end

return M
