local M = {}
local opening = {}
local launched = {}
local windows = vim.fn.has("win32") == 1

local function identity(path)
  path = vim.fs.normalize(path, { expand_env = false })
  return windows and vim.fn.tolower(path) or path
end

local function command(arguments, callback)
  local argv = vim.list_extend({ "wezterm", "cli", "--no-auto-start" }, arguments)
  local ok, failure = pcall(vim.system, argv, { text = true, timeout = 5000 }, vim.schedule_wrap(function(result)
    local output = vim.trim(result.stdout or "")
    if result.code ~= 0 or result.signal ~= 0 then
      local diagnostic = vim.trim((result.stderr or "") .. "\n" .. output)
      callback(nil, ("WezTerm %s failed (%d): %s"):format(arguments[1], result.code, diagnostic))
    else
      callback(output)
    end
  end))
  if not ok then callback(nil, tostring(failure)) end
end

---@class ForgeWorktreePane
---@field pane_id integer
---@field window_id integer
---@field workspace string
---@field title string
---@field cwd string

---@param callback fun(panes?: ForgeWorktreePane[], failure?: string)
local function list(callback)
  command({ "list", "--format", "json" }, function(output, failure)
    if not output then callback(nil, failure) return end
    local valid, panes = pcall(vim.json.decode, output)
    if not valid or type(panes) ~= "table" or not vim.islist(panes) then
      callback(nil, "Invalid WezTerm pane list: " .. output)
      return
    end
    local live = {}
    for _, pane in ipairs(panes) do
      if type(pane) ~= "table" or type(pane.workspace) ~= "string" or type(pane.pane_id) ~= "number"
        or type(pane.window_id) ~= "number" then
        callback(nil, "Incomplete WezTerm pane record")
        return
      end
      live[pane.pane_id] = true
    end
    if not live[tonumber(vim.env.WEZTERM_PANE)] then
      callback(nil, "WezTerm cannot find the invoking pane.")
      return
    end
    for id in pairs(launched) do
      if not live[id] then launched[id] = nil end
    end
    callback(panes)
  end)
end

---@return string? diagnostic
function M.check()
  if not (vim.env.WEZTERM_PANE or ""):match("^%d+$") or vim.env.SSH_TTY or vim.env.SSH_CONNECTION or vim.env.TMUX then
    return "Run this command in a local WezTerm pane."
  end
  if vim.fn.executable("wezterm") ~= 1 then return "Cannot find the WezTerm CLI on PATH." end
end

---Check the live mux before changing Git, even when a stale pane ID was inherited.
---@param callback fun(failure?:string)
function M.preflight(callback)
  local failure = M.check()
  if failure then callback(failure) return end
  list(function(_, diagnostic) callback(diagnostic) end)
end

local function pane_directory(pane)
  if type(pane.cwd) ~= "string" then return end
  local path = pane.cwd:match("^file://[^/]*(/.*)$")
  if not path then return end
  path = vim.uri_decode(path)
  if windows then path = path:gsub("^/(%a:)", "%1") end
  return identity(path)
end

local function existing(panes, workspace, prefix, target)
  local window, collision
  for _, pane in ipairs(panes) do
    local exact = pane.workspace == workspace
    if exact then collision = true end
    if exact or vim.startswith(pane.workspace, prefix) then
      local directory = pane_directory(pane)
      local known = launched[pane.pane_id]
      if known and known.path == target and (not directory or directory == target) and vim.uv.kill(known.pid, 0) == 0 then
        return pane.pane_id
      end
      if directory == target then
        local title = type(pane.title) == "string" and pane.title:lower() or ""
        if title:find("%f[%w]nvim%f[%W]") or title:find("%f[%w]neovim%f[%W]") then return pane.pane_id end
        if exact or not window then window = pane.window_id end
      end
    end
  end
  if collision and not window then return nil, nil, "Cannot verify " .. workspace .. " belongs to " .. target end
  return nil, window
end

-- The CLI spawns with the GUI environment. Restore editor paths before loading init.lua.
local function editor_arguments(receipt)
  local paths = {}
  for _, key in ipairs({ "PATH", "XDG_CONFIG_HOME", "XDG_DATA_HOME", "XDG_STATE_HOME", "XDG_CACHE_HOME", "NVIM_APPNAME" }) do
    if vim.env[key] then paths[#paths + 1] = ("%s=%q"):format(key, vim.env[key]) end
  end
  local restore = "lua for k,v in pairs({" .. table.concat(paths, ",") .. "}) do vim.env[k]=v end"
  -- A pane ID only confirms that the mux accepted spawn. Acknowledge after editor startup.
  local confirm = ("lua local f=io.open(%q,'r+') if f then f:write(vim.env.WEZTERM_PANE,' ',vim.fn.getpid(),'\\n') f:close() end"):format(receipt)
  return { "--", vim.v.progpath, "--cmd", restore, "-c", confirm }
end

local function wait_for_editor(receipt, pane, target, callback)
  local deadline = vim.uv.now() + 5000
  local function poll()
    local file = io.open(receipt, "r")
    if file then
      local line = file:read("*l")
      file:close()
      local id, pid = (line or ""):match("^(%d+) (%d+)$")
      if tonumber(id) == pane then
        launched[pane] = { path = target, pid = tonumber(pid) }
        callback()
        return
      end
    end
    if vim.uv.now() >= deadline then
      callback("WezTerm created a pane but Neovim did not confirm startup.")
      return
    end
    vim.defer_fn(poll, 25)
  end
  poll()
end

-- Only the originating pane can redeem this one-use request. Without the
-- optional WezTerm handler the editor stays ready for a manual switch.
local function switch_workspace(pane)
  if not vim.api.nvim_ui_send then return end
  local directory = vim.fs.joinpath(assert(vim.uv.os_homedir()), ".cache", "wezterm", "forge")
  vim.fn.mkdir(directory, "p", 448)
  local request = pane .. "-" .. vim.text.hexencode(assert(vim.uv.random(16)))
  local path = vim.fs.joinpath(directory, vim.env.WEZTERM_PANE .. "-" .. request)
  local file = assert(vim.uv.fs_open(path, "wx", 384))
  vim.uv.fs_close(file)
  vim.defer_fn(function() vim.uv.fs_unlink(path) end, 5000)
  vim.api.nvim_ui_send("\027]1337;SetUserVar=FORGE_WORKTREE=" .. vim.base64.encode(request) .. "\007")
end

local function activate(pane, callback)
  command({ "activate-pane", "--pane-id", tostring(pane) }, function(_, failure)
    if failure then callback(failure) return end
    local sent, reason = pcall(switch_workspace, pane)
    if not sent then callback("Could not request a workspace switch: " .. tostring(reason)) return end
    callback()
  end)
end

---Build only the configured pane geometry. Every extra pane gets a native shell.
---@param tabs ForgeWorktreeTab[]
local function layout(tabs, path, editor, callback)
  local shell = windows and "cmd.exe" or "/bin/sh"
  local function create_tab(index, pane)
    local tab = tabs[index]
    local function split(position)
      local spec = (tab.panes or {})[position]
      if spec then
        command({ "split-pane", "--pane-id", pane, "--" .. spec.direction:lower(),
          "--percent", tostring(math.floor(spec.size * 100 + 0.5)), "--cwd", path, "--", shell }, function(_, failure)
          if failure then callback(failure) else split(position + 1) end
        end)
      elseif tabs[index + 1] then
        command({ "spawn", "--pane-id", pane, "--cwd", path, "--", shell }, function(next_pane, failure)
          if failure then callback(failure) else create_tab(index + 1, next_pane) end
        end)
      else
        activate(editor, callback)
      end
    end
    if not tab.title then split(1) return end
    command({ "set-tab-title", "--pane-id", pane, "--", tab.title }, function(_, failure)
      if failure then callback(failure) else split(1) end
    end)
  end
  create_tab(1, tostring(editor))
end

---@param root string
---@param checkout ForgeCheckout
---@param callback fun(failure?: string)
---@param tabs? ForgeWorktreeTab[]
function M.open(root, checkout, callback, tabs)
  local failure = M.check()
  if failure then callback(failure) return end
  local path = checkout.path
  local target = identity(path)
  if opening[target] then callback("Already opening " .. path) return end
  opening[target] = true
  local receipt
  local function finish(message)
    opening[target] = nil
    if receipt then vim.uv.fs_unlink(receipt) end
    callback(message)
  end
  local prefix = vim.fs.basename(root) .. ":"
  local branch = checkout.branch or ("detached:" .. vim.fs.joinpath(path:sub(#root + 2)))
  local workspace = prefix .. branch
  list(function(panes, diagnostic)
    if not panes then finish(diagnostic) return end
    local editor, window, conflict = existing(panes, workspace, prefix, target)
    if conflict then finish(conflict) return end
    if editor then activate(editor, finish) return end
    local spawn = { "spawn", "--cwd", path }
    if window then vim.list_extend(spawn, { "--window-id", tostring(window) })
    else vim.list_extend(spawn, { "--new-window", "--workspace", workspace }) end
    receipt = vim.fn.tempname()
    local descriptor, reason = vim.uv.fs_open(receipt, "wx", 384)
    if not descriptor then receipt = nil finish(reason) return end
    vim.uv.fs_close(descriptor)
    command(vim.list_extend(spawn, editor_arguments(receipt)), function(output, error_message)
      if not output then finish(error_message) return end
      local pane = tonumber(output)
      if not pane then finish("Invalid WezTerm pane ID: " .. output) return end
      wait_for_editor(receipt, pane, target, function(startup_error)
        if startup_error then finish(startup_error) return end
        if window or not tabs or #tabs == 0 then activate(pane, finish) return end
        layout(tabs, path, pane, finish)
      end)
    end)
  end)
end

return M
