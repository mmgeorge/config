local M = {}
local repo_cache = require("github.repo_cache")
local popup_window = require("forge.infra.popup_window")

local default_base_branch = "main"
local state_cache = nil
local state_path_for_test = nil
local progress = {
  id = "github_open_pr",
  timer = nil,
  spinner_index = 1,
  spinner = { "|", "/", "-", "\\" },
}

local function notify(message, level, opts)
  if type(level) == "string" then
    level = ({
      info = vim.log.levels.INFO,
      warn = vim.log.levels.WARN,
      error = vim.log.levels.ERROR,
    })[level] or vim.log.levels.INFO
  end

  opts = vim.tbl_extend("force", {
    id = progress.id,
    title = "ForgeGithubPRCreate",
  }, opts or {})
  vim.notify(message, level or vim.log.levels.INFO, opts)
end

local function stop_progress()
  if progress.timer and not progress.timer:is_closing() then
    progress.timer:stop()
    progress.timer:close()
  end
  progress.timer = nil
end

local function show_progress(message)
  stop_progress()
  progress.spinner_index = 1

  local function render()
    notify(message, "info", {
      icon = progress.spinner[progress.spinner_index],
      timeout = false,
    })
  end

  render()
  progress.timer = vim.uv.new_timer()
  progress.timer:start(120, 120, vim.schedule_wrap(function()
    progress.spinner_index = (progress.spinner_index % #progress.spinner) + 1
    render()
  end))
end

local function complete_progress(message)
  stop_progress()
  notify(message, "info", {
    icon = "OK",
    timeout = 3000,
  })
end

local function fail_progress(message)
  stop_progress()
  notify(message, "error", {
    icon = "!!",
    timeout = 8000,
  })
end

local function state_path()
  return state_path_for_test
end

---@param cwd string
---@return string
local function repo_key(cwd)
  local key = vim.fs.normalize(cwd)
  if vim.fn.has("win32") == 1 then
    key = key:lower()
  end
  return key
end

---@return table
local function read_state()
  if state_cache then
    return state_cache
  end

  local path = state_path()
  if not path then
    state_cache = { repos = {} }
    return state_cache
  end
  if vim.uv.fs_stat(path) == nil then
    state_cache = { repos = {} }
    return state_cache
  end

  local ok, lines = pcall(vim.fn.readfile, path)
  if not ok then
    state_cache = { repos = {} }
    return state_cache
  end

  local decoded_ok, decoded = pcall(vim.json.decode, table.concat(lines, "\n"))
  if not decoded_ok or type(decoded) ~= "table" then
    state_cache = { repos = {} }
    return state_cache
  end

  if type(decoded.repos) ~= "table" then
    decoded.repos = {}
  end
  state_cache = decoded
  return state_cache
end

---@param state table
---@return string?
local function write_state(state)
  local path = state_path()
  if not path then return "No GitHubOpenPR test state path configured" end
  local directory = vim.fs.dirname(path)
  local mkdir_ok, mkdir_err = pcall(vim.fn.mkdir, directory, "p")
  if not mkdir_ok or mkdir_err == 0 then
    return "Could not create state directory: " .. directory
  end

  local encode_ok, encoded = pcall(vim.json.encode, state)
  if not encode_ok then
    return "Could not encode state"
  end

  local write_ok, write_err = pcall(vim.fn.writefile, { encoded }, path)
  if not write_ok or write_err ~= 0 then
    return "Could not write state: " .. path
  end

  return nil
end

---@param cwd string
---@return string?
local function get_stored_base_branch(cwd)
  if not state_path_for_test then
    return repo_cache.get_base_branch(cwd)
  end
  local state = read_state()
  local branch = state.repos[repo_key(cwd)]
  if type(branch) == "string" and branch ~= "" then
    return branch
  end
  return nil
end

---@param cwd string
---@param branch string
local function set_base_branch(cwd, branch)
  if not state_path_for_test then
    local err = repo_cache.set_base_branch(cwd, branch)
    if err then notify(err, "warn") end
    return
  end
  local state = read_state()
  state.repos[repo_key(cwd)] = branch
  local err = write_state(state)
  if err then
    notify(err, "warn")
  end
end

local function command_error(result)
  local message = result.stderr
  if not message or vim.trim(message) == "" then
    message = result.stdout
  end
  if not message or vim.trim(message) == "" then
    message = "command exited with code " .. tostring(result.code)
  end
  return vim.trim(message)
end

local function run(args, opts, callback)
  local started, failure = pcall(vim.system, args, {
    cwd = opts and opts.cwd or nil,
    timeout = 30000,
    text = true,
    stdout = true,
    stderr = true,
  }, function(result)
    vim.schedule(function()
      if result.code ~= 0 then
        callback(nil, result.code == 124 and "Git command exceeded the 30-second deadline" or command_error(result))
        return
      end

      callback(result.stdout or "")
    end)
  end)
  if not started then vim.schedule(function() callback(nil, tostring(failure)) end) end
end

local function git(args, cwd, callback)
  run(vim.list_extend({ "git" }, args), { cwd = cwd }, callback)
end

local function normalized_base_branch(raw_branch)
  local branch = vim.trim(raw_branch)
  branch = branch:gsub("^remotes/", ""):gsub("^origin/", "")
  if branch == "" or branch == "HEAD" or branch:match("^HEAD%s*%->") then
    return nil
  end
  return branch
end

---@param output string
---@param current_branch string
---@return string[]
local function parse_base_branches(output, current_branch)
  local seen = {}
  local branches = {}

  for line in output:gmatch("[^\r\n]+") do
    local branch = normalized_base_branch(line)
    if branch and branch ~= current_branch and not seen[branch] then
      seen[branch] = true
      branches[#branches + 1] = branch
    end
  end

  table.sort(branches)
  return branches
end

---@param branches string[]
---@return string?
local function default_base_branch_from_branches(branches)
  for _, branch in ipairs(branches) do
    if branch == default_base_branch then return branch end
  end
  for _, branch in ipairs(branches) do
    if branch == "master" then return branch end
  end
  return nil
end

---@param lines string[]
---@param on_yes fun()
---@param on_no fun()
local function confirm(lines, on_yes, on_no)
  local body = vim.list_extend({}, lines)
  body[#body + 1] = ""
  body[#body + 1] = "  [y] yes    [n] no"
  local width = 32
  for _, line in ipairs(body) do
    width = math.max(width, #line + 4)
  end

  local buf, win = popup_window.open({
    relative = "editor",
    width = width,
    height = #body,
    title = "ForgeGithubPRCreate",
    filetype = "ForgeConfirm",
  })
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, body)
  vim.bo[buf].modifiable = false

  local function close()
    popup_window.close(win)
  end

  vim.keymap.set("n", "y", function()
    close()
    on_yes()
  end, { buffer = buf, nowait = true, silent = true, desc = "Use base branch" })

  vim.keymap.set("n", "n", function()
    close()
    on_no()
  end, { buffer = buf, nowait = true, silent = true, desc = "Select base branch" })

  for _, key in ipairs({ "q", "<Esc>" }) do
    vim.keymap.set("n", key, close, { buffer = buf, nowait = true, silent = true, desc = "Cancel PR creation" })
  end
end

---@param branches string[]
---@param current_base_branch string
---@param callback fun(branch: string?)
local function pick_base_branch(branches, current_base_branch, callback)
  if #branches == 0 then
    notify("No base branches available to select", "warn")
    callback(nil)
    return
  end

  if _G.Snacks and Snacks.picker and type(Snacks.picker.pick) == "function" then
    local origin = popup_window.capture_origin()
    local restored = false
    local function restore_origin()
      if restored then return end
      restored = true
      popup_window.restore_origin(origin)
    end
    Snacks.picker.pick({
      title = "Select PR base branch",
      items = vim.tbl_map(function(branch)
        return {
          text = branch,
          branch = branch,
        }
      end, branches),
      format = function(item)
        return {
          { item.text, item.branch == current_base_branch and "Function" or "Identifier" },
        }
      end,
      confirm = function(picker, item)
        if picker and picker.close then picker:close() end
        restore_origin()
        callback(item and item.branch or nil)
      end,
      on_close = restore_origin,
    })
    return
  end

  popup_window.select(branches, {
    prompt = "Select PR base branch",
  }, callback)
end

---@param cwd string
---@param current_branch string
---@param callback fun(branch: string?)
local function choose_base_branch(cwd, current_branch, callback)
  local stored_base_branch = get_stored_base_branch(cwd)
  if stored_base_branch then
    confirm({ "Base: " .. stored_base_branch }, function()
      callback(stored_base_branch)
    end, function()
      git({ "branch", "--list", "--all", "--format=%(refname:short)" }, cwd, function(output, branches_err)
        if branches_err then
          fail_progress("Could not list base branches: " .. branches_err)
          callback(nil)
          return
        end

        pick_base_branch(parse_base_branches(output, current_branch), stored_base_branch, function(selected)
          if not selected or selected == "" then
            return callback(nil)
          end

          set_base_branch(cwd, selected)
          callback(selected)
        end)
      end)
    end)
    return
  end

  git({ "branch", "--list", "--all", "--format=%(refname:short)" }, cwd, function(output, branches_err)
    if branches_err then
      fail_progress("Could not list base branches: " .. branches_err)
      callback(nil)
      return
    end

    local branches = parse_base_branches(output, current_branch)
    local current_base_branch = default_base_branch_from_branches(branches)
    confirm({ "Base: " .. (current_base_branch or "") }, function()
      callback(current_base_branch)
    end, function()
      pick_base_branch(branches, current_base_branch or "", function(selected)
        if not selected or selected == "" then
          return callback(nil)
        end

        set_base_branch(cwd, selected)
        callback(selected)
      end)
    end)
  end)
end

---@param cwd string
---@param branch string
---@param callback fun(commit: string?, failure: string?)
local function resolve_base(cwd, branch, callback)
  local function resolve(reference)
    git({ "rev-parse", "--verify", reference .. "^{commit}" }, cwd, function(commit, failure)
      if failure then callback(nil, "Could not resolve PR base: " .. failure) return end
      commit = vim.trim(commit)
      if not commit:match("^%x+$") or (#commit ~= 40 and #commit ~= 64) then
        callback(nil, "Invalid PR base commit") return
      end
      callback(commit)
    end)
  end
  git({ "remote", "get-url", "origin" }, cwd, function(_, remote_failure)
    if remote_failure then resolve("refs/heads/" .. branch) return end
    local reference = "refs/remotes/origin/" .. branch
    show_progress("Refreshing PR base " .. branch .. "...")
    git({ "fetch", "--no-tags", "origin", "+refs/heads/" .. branch .. ":" .. reference }, cwd, function(_, failure)
      if failure then callback(nil, "Could not refresh PR base: " .. failure) return end
      resolve(reference)
    end)
  end)
end

local function push_branch(cwd, branch, head, callback)
  show_progress("Pushing current branch...")
  require("forge.git.write").execute(cwd, { kind = "publish_branch", name = branch, head = head }, function(result)
    callback(result.output, not result.ok and result.output or nil)
  end, function(text)
    local latest = vim.trim(text)
    if latest ~= "" then show_progress(latest) end
  end)
end

local function create_pr(cwd, context, selected_base_branch, metadata)
  show_progress("Creating draft PR...")
  require("github.pr_creation").create(context, selected_base_branch, metadata, function(created, err)
    if err then
      fail_progress("Failed to create PR: " .. err)
      return
    end

    local pr_ref = created and created.html_url
    if type(pr_ref) ~= "string" or pr_ref == "" then
      fail_progress("Created PR receipt omitted its URL")
      return
    end
    show_progress("Opening PR in nvim...")
    require("forge.integrations.gh").pr_async(cwd, pr_ref, nil, function(result)
      if not result.ok or not result.pr then
        fail_progress("Created PR, but failed to open PR view: " .. (result.message or "Unable to load GitHub pull request"))
        return
      end

      require("forge").open_pr(result.pr, { cwd = cwd })
      complete_progress("Created draft PR: " .. pr_ref)
    end)
  end)
end

function M.open(options)
  options = options or {}
  git({ "rev-parse", "--show-toplevel" }, options.cwd, function(root, root_err)
    if root_err then
      fail_progress("Not in a git repository: " .. root_err)
      return
    end

    local cwd = vim.trim(root)
    require("github.pr_creation").context(cwd, function(context, branch_err)
      if branch_err then
        fail_progress("Could not determine current branch: " .. branch_err)
        return
      end

      local branch = context.branch
      if branch == "" then
        fail_progress("Cannot create a PR from a detached HEAD")
        return
      end

      choose_base_branch(cwd, branch, function(selected_base_branch)
        if not selected_base_branch then return end

        if branch == selected_base_branch then
          fail_progress("Cannot create a PR from " .. selected_base_branch)
          return
        end

        resolve_base(cwd, selected_base_branch, function(base_commit, base_failure)
          if base_failure then fail_progress(base_failure) return end
          show_progress("Preparing draft PR...")
          require("github.pr_creation").prepare(cwd, base_commit, context.head_commit, function(metadata, failure)
            if failure then fail_progress(failure) return end
            push_branch(cwd, branch, context.head_commit, function(_, push_err)
              if push_err then fail_progress("Failed to push branch: " .. push_err) return end
              create_pr(cwd, context, selected_base_branch, metadata)
            end)
          end)
        end)
      end)
    end)
  end)
end

M._parse_base_branches_for_test = parse_base_branches
M._set_base_branch_for_test = function(branch, cwd)
  if cwd then
    set_base_branch(cwd, branch)
  end
end
M._get_base_branch_for_test = function(cwd)
  return get_stored_base_branch(cwd)
end
M._default_base_branch_from_branches_for_test = default_base_branch_from_branches
M._set_state_path_for_test = function(path)
  state_path_for_test = path
  state_cache = nil
end
M._choose_base_branch_for_test = choose_base_branch

return M
