local M = {}
local opening = {}
local launched = {}
local windows = vim.fn.has("win32") == 1

local function native()
  return vim.env.FORGE_WEZTERM_MUX == "1" and vim.api.nvim_ui_send ~= nil
end

local function timing(event, started)
  require("forge.startup_log").write("worktree." .. event, {
    elapsed_us = math.floor((vim.uv.hrtime() - started) / 1000), native = native(),
  })
end

---@alias ForgeMuxRequest {operation:"list"}|{operation:"activate",pane_id:integer}|{operation:"spawn",cwd:string,args:string[],workspace:string,window_id?:integer,background?:boolean}
---@alias ForgeMuxReply {panes?:ForgeWorktreePane[],pane_id?:integer}

---Send only a nonce over the terminal. The originating pane owns the one-use request.
---@param request ForgeMuxRequest
---@param done fun(reply?:ForgeMuxReply, failure?:string)
local function mux(request, done)
  local path
  local sent, reason = pcall(function()
    local directory = vim.fs.joinpath(assert(vim.uv.os_homedir()), ".cache", "wezterm", "forge")
    vim.fn.mkdir(directory, "p", 448)
    local nonce = vim.text.hexencode(assert(vim.uv.random(16)))
    local base = vim.fs.joinpath(directory, vim.env.WEZTERM_PANE .. "-" .. nonce)
    local data = vim.json.encode(request)
    local file = assert(vim.uv.fs_open(base .. ".json", "wx", 384))
    path = base
    local written, failure = vim.uv.fs_write(file, data, 0)
    vim.uv.fs_close(file)
    assert(written == #data, failure or "Incomplete WezTerm request")
    vim.api.nvim_ui_send("\027]1337;SetUserVar=FORGE_MUX=" .. vim.base64.encode(nonce) .. "\007")
  end)
  if not sent then
    if path then vim.uv.fs_unlink(path .. ".json") end
    done(nil, tostring(reason))
    return
  end
  local deadline = vim.uv.now() + 5000
  local function poll()
    local file = io.open(path .. ".reply", "rb")
    if not file then
      if vim.uv.now() < deadline then vim.defer_fn(poll, 5) return end
      vim.uv.fs_unlink(path .. ".json")
      done(nil, "WezTerm did not answer " .. request.operation .. ". Reload the WezTerm configuration.")
      return
    end
    local data = file:read("*a")
    file:close()
    vim.uv.fs_unlink(path .. ".reply")
    local valid, reply = pcall(vim.json.decode, data)
    if not valid or type(reply) ~= "table" then done(nil, "Invalid WezTerm reply: " .. tostring(reply))
    elseif reply.failure then done(nil, tostring(reply.failure))
    else done(reply) end
  end
  poll()
end

local function identity(path)
  path = vim.fs.normalize(path, { expand_env = false })
  return windows and vim.fn.tolower(path) or path
end

local function command(arguments, callback)
  local argv = vim.list_extend({ "wezterm", "cli", "--no-auto-start" }, arguments)
  local ok, failure = pcall(vim.system, argv, { text = true, stdout = true, stderr = true, timeout = 5000 }, vim.schedule_wrap(function(result)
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
---@field directory? string Normalized once for the full pane list.

local function pane_directory(pane)
  if type(pane.cwd) ~= "string" then return end
  local path = pane.cwd:match("^file://[^/]*(/.*)$")
  if not path then return end
  path = vim.uri_decode(path)
  if windows then path = path:gsub("^/(%a:)", "%1") end
  return identity(path)
end

---@param callback fun(panes?: ForgeWorktreePane[], failure?: string)
local function read_panes(callback)
  if native() then
    mux({ operation = "list" }, function(reply, failure)
      callback(reply and reply.panes, failure)
    end)
    return
  end
  command({ "list", "--format", "json" }, function(output, failure)
    if not output then callback(nil, failure) return end
    local valid, panes = pcall(vim.json.decode, output)
    if not valid then callback(nil, "Invalid WezTerm pane list: " .. output) return end
    callback(panes)
  end)
end

---@param callback fun(panes?: ForgeWorktreePane[], failure?: string)
local function list(callback)
  local started = vim.uv.hrtime()
  read_panes(function(panes, failure)
    timing("panes", started)
    if type(panes) ~= "table" or not vim.islist(panes) then callback(nil, failure or "Invalid WezTerm pane list") return end
    local live = {}
    for _, pane in ipairs(panes) do
      if type(pane) ~= "table" or type(pane.workspace) ~= "string" or type(pane.pane_id) ~= "number"
        or type(pane.window_id) ~= "number" then
        callback(nil, "Incomplete WezTerm pane record")
        return
      end
      pane.directory = pane_directory(pane)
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
  if not native() and vim.fn.executable("wezterm") ~= 1 then return "Cannot find the WezTerm CLI on PATH." end
end

---Check the live mux before changing Git, even when a stale pane ID was inherited.
---@param callback fun(failure?:string)
function M.preflight(callback)
  local failure = M.check()
  if failure then callback(failure) return end
  list(function(_, diagnostic) callback(diagnostic) end)
end

local function workspace_name(root, checkout)
  local prefix = vim.fs.basename(root) .. ":"
  local branch = checkout.branch or ("detached:" .. vim.fs.joinpath(checkout.path:sub(#root + 2)))
  return prefix .. branch, prefix
end

local function editor_title(pane)
  local title = type(pane.title) == "string" and pane.title:lower() or ""
  return title:find("%f[%w]nvim%f[%W]") or title:find("%f[%w]neovim%f[%W]")
end

local function existing(panes, root, checkout, find_editor)
  local workspace, prefix = workspace_name(root, checkout)
  local target = identity(checkout.path)
  local window, conflict
  local named_editor, named_window
  for _, pane in ipairs(panes) do
    local exact = pane.workspace == workspace
    if find_editor and pane.directory == target and require("forge.infra.pane_editor").lookup(pane.pane_id) then
      return pane.pane_id
    end
    if vim.startswith(pane.workspace, prefix) then
      local directory = pane.directory
      local matches = directory == target or (exact and directory and vim.startswith(directory, target .. "/"))
      local known = launched[pane.pane_id]
      if known and known.path == target and (not directory or matches) and vim.uv.kill(known.pid, 0) == 0 then
        return pane.pane_id
      end
      if matches then
        if editor_title(pane) or (find_editor and require("forge.infra.pane_editor").lookup(pane.pane_id)) then
          return pane.pane_id
        end
        if exact or not window then window = pane.window_id end
      elseif exact and (pane.cwd == nil or pane.cwd == "" or pane.cwd == vim.NIL) then
        -- Directly launched editors can leave WezTerm's cwd empty. Check the
        -- other panes for conflicting paths before relying on the name.
        if editor_title(pane) or (find_editor and require("forge.infra.pane_editor").lookup(pane.pane_id)) then
          named_editor = named_editor or pane.pane_id
        end
        named_window = named_window or pane.window_id
      elseif exact then
        conflict = true
      end
    end
  end
  if conflict then
    if window then return nil, window end
    return nil, nil, "Cannot verify " .. workspace .. " belongs to " .. target
  end
  return named_editor, window or named_window
end

---@alias ForgeWorktreeActive fun(root:string, checkout:ForgeCheckout):boolean

---Use the same workspace and path checks as opening, with one pane snapshot for the whole picker.
---@param callback fun(active?:ForgeWorktreeActive, failure?:string, panes?:ForgeWorktreePane[])
function M.workspaces(callback)
  list(function(panes, failure)
    if not panes then callback(nil, failure) return end
    callback(function(root, checkout)
      local editor, window = existing(panes, root, checkout)
      return editor ~= nil or window ~= nil
    end, nil, panes)
  end)
end

-- WezTerm spawns with the GUI environment. Restore editor paths before loading init.lua.
local function editor_arguments(receipt, background)
  local paths = {}
  for _, key in ipairs({ "PATH", "XDG_CONFIG_HOME", "XDG_DATA_HOME", "XDG_STATE_HOME", "XDG_CACHE_HOME", "NVIM_APPNAME" }) do
    if vim.env[key] then paths[#paths + 1] = ("%s=%q"):format(key, vim.env[key]) end
  end
  local restore = "lua for k,v in pairs({" .. table.concat(paths, ",") .. "}) do vim.env[k]=v end"
  -- A pane ID only confirms that the mux accepted spawn. Acknowledge after editor startup.
  local confirm = ("lua local f=io.open(%q,'r+') if f then f:write(vim.env.WEZTERM_PANE,' ',vim.fn.getpid(),'\\n') f:close() end"):format(receipt)
  if background then
    restore = restore .. (" vim.g.forge_worktree_receipt=%q"):format(receipt)
    confirm = "lua require('lazy').load({plugins={'forge-local'}}) require('forge.infra.pane_editor').receive_worktree_prompt(vim.g.forge_worktree_receipt)"
  end
  local arguments = { "--cmd", restore, "-c", confirm }
  local shell = vim.fn.exepath("nu")
  if shell == "" then return vim.list_extend({ vim.v.progpath }, arguments) end

  -- Keep the pane's interactive shell alive after Neovim exits. Pass the
  -- editor arguments as data so paths and startup commands stay literal.
  local payload = vim.base64.encode(vim.json.encode({ program = vim.v.progpath, arguments = arguments }))
  local launch = ([[
do {
  let editor = ('%s' | decode base64 | decode utf-8 | from json)
  run-external $editor.program ...$editor.arguments
}
]]):format(payload)
  return { shell, "--execute", launch }
end

local function wait_for_editor(receipt, pane, target, callback, background)
  local deadline = vim.uv.now() + (background and 30000 or 5000)
  local function poll()
    local file = io.open(receipt, "r")
    if file then
      local line = file:read("*l")
      file:close()
      local reason = line and line:match("^error (.+)$")
      if reason then callback(reason) return end
      local id, pid = (line or ""):match("^(%d+) (%d+)$")
      if tonumber(id) == pane then
        launched[pane] = { path = target, pid = tonumber(pid) }
        callback()
        return
      end
    end
    if vim.uv.now() >= deadline then
      callback(background and "Harness did not confirm prompt submission. Check the new worktree before retrying."
        or "WezTerm created a pane but Neovim did not confirm startup.")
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
  if native() then
    mux({ operation = "activate", pane_id = pane }, function(reply, failure)
      if not reply or reply.pane_id ~= pane then callback(failure or "Unexpected WezTerm pane") return end
      callback()
    end)
    return
  end
  command({ "activate-pane", "--pane-id", tostring(pane) }, function(_, failure)
    if failure then callback(failure) return end
    local sent, reason = pcall(switch_workspace, pane)
    if not sent then callback("Could not request a workspace switch: " .. tostring(reason)) return end
    callback()
  end)
end

---@param repository ForgeWorktreeList
---@param target ForgeCheckout
---@param done fun(checkout?:ForgeCheckout, destination?:ForgeWorktreePane, failure?:string)
function M.alternative(repository, target, done)
  list(function(panes, failure)
    if not panes then done(nil, nil, failure) return end
    local invoking
    for _, pane in ipairs(panes) do
      if pane.pane_id == tonumber(vim.env.WEZTERM_PANE) then invoking = pane.workspace end
    end
    for _, checkout in ipairs(repository.checkouts) do
      if checkout.path ~= target.path and not vim.startswith(checkout.path, target.path .. "/") then
        local editor, window = existing(panes, repository.root, checkout)
        for _, pane in ipairs(panes) do
          if pane.workspace ~= invoking and (pane.pane_id == editor
            or (not editor and pane.window_id == window and pane.workspace == workspace_name(repository.root, checkout))) then
            done(checkout, pane)
            return
          end
        end
      end
    end
    done(nil, nil, "Open another worktree from this repository in WezTerm before removing this one.")
  end)
end

-- Opening can fall back to a workspace name. Closing panes needs positive path evidence.
local function removal_targets(panes, root, checkout)
  local name, prefix = workspace_name(root, checkout)
  local path = identity(checkout.path)
  local targets, conflicts = {}, {}
  for _, pane in ipairs(panes) do
    local workspace, directory = pane.workspace, pane.directory
    if vim.startswith(workspace, prefix) then
      local known = launched[pane.pane_id]
      if directory == path or (directory and vim.startswith(directory, path .. "/")) then
        if workspace == name or directory == path then targets[workspace] = true end
      elseif directory or (type(pane.cwd) == "string" and pane.cwd ~= "") then
        conflicts[workspace] = true
      elseif known and known.path == path and vim.uv.kill(known.pid, 0) == 0 then
        targets[workspace] = true
      end
    end
  end
  for _, pane in ipairs(panes) do
    local workspace = pane.workspace
    if (workspace == name or targets[workspace]) and (not targets[workspace] or conflicts[workspace]) then
      return nil, "Cannot verify WezTerm workspace " .. workspace .. " belongs to " .. checkout.path
    end
  end
  return targets
end

---Keep the invoking editor alive to finish the confirmed write from the surviving workspace.
---@param root string
---@param checkout ForgeCheckout
---@param destination ForgeWorktreePane?
---@param done fun(failure?:string)
function M.close_workspace(root, checkout, destination, done)
  local source = tonumber(vim.env.WEZTERM_PANE)
  list(function(panes, failure)
    if not panes then done(failure) return end
    local targets, conflict = removal_targets(panes, root, checkout)
    if not targets then done(conflict) return end
    local move, found = false, false
    local pending = {}
    for _, pane in ipairs(panes) do
      if destination and pane.pane_id == destination.pane_id and pane.window_id == destination.window_id
        and pane.workspace == destination.workspace and pane.directory == destination.directory then found = true end
      if targets[pane.workspace] then
        if pane.pane_id == source then move = true
        else pending[pane.pane_id] = pane.workspace end
      end
    end
    if destination and (not found or targets[destination.workspace]) then
      done("The destination workspace changed. Reopen the picker.")
      return
    end
    if move and not destination then done("Cannot close the invoking workspace without a destination.") return end
    if not next(targets) and not destination then done() return end
    if vim.fn.executable("wezterm") ~= 1 then done("Cannot find the WezTerm CLI on PATH.") return end

    local deadline = vim.uv.now() + 5000
    local function check_closed()
      list(function(current, reason)
        if not current then done(reason) return end
        local remaining = false
        for _, pane in ipairs(current) do
          if targets[pane.workspace] then
            if pending[pane.pane_id] ~= pane.workspace then
              done("WezTerm workspace changed during closure: " .. pane.workspace)
              return
            end
            remaining = true
          end
        end
        if not remaining then done() return end
        if vim.uv.now() >= deadline then done("WezTerm did not close the worktree workspace.") return end
        vim.defer_fn(check_closed, 50)
      end)
    end
    local function close_panes(message)
      if message then done(message) return end
      local ids = vim.tbl_keys(pending)
      local function close_next(_, reason)
        if reason then done(reason) return end
        local id = table.remove(ids)
        if not id then check_closed() return end
        command({ "kill-pane", "--pane-id", tostring(id) }, close_next)
      end
      close_next()
    end
    if not destination then close_panes() return end
    activate(destination.pane_id, function(reason)
      if reason or not move then close_panes(reason) return end
      command({ "move-pane-to-new-tab", "--pane-id", tostring(source), "--window-id", tostring(destination.window_id) },
        function(_, error_message)
          if error_message then done(error_message) return end
          command({ "activate-pane", "--pane-id", tostring(destination.pane_id) }, function(_, diagnostic)
            close_panes(diagnostic)
          end)
        end)
    end)
  end)
end

---Build only the configured pane geometry. Every extra pane gets a native shell.
---@param tabs ForgeWorktreeTab[]
local function layout(tabs, path, editor, callback, background)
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
        if background then callback() else activate(editor, callback) end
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
---@param snapshot? ForgeWorktreePane[]
---@param handoff? ForgeWorktreeHandoff|ForgeNewWorktreePrompt
function M.open(root, checkout, callback, tabs, snapshot, handoff)
  local failure = M.check()
  if failure then callback(failure) return end
  local path = checkout.path
  local target = identity(path)
  if opening[target] then callback("Already opening " .. path) return end
  opening[target] = true
  local started = vim.uv.hrtime()
  local receipt, channel
  local background = handoff and handoff.session_id ~= nil
  local fresh = handoff and not background
  local function finish(message)
    opening[target] = nil
    if channel then vim.fn.chanclose(channel) end
    if receipt then
      vim.uv.fs_unlink(receipt)
      if handoff then vim.uv.fs_unlink(receipt .. ".prompt") end
    end
    callback(message)
  end
  local workspace = workspace_name(root, checkout)
  local function launch(panes, diagnostic)
    if not panes then finish(diagnostic) return end
    local editor, window, conflict = existing(panes, root, checkout, fresh)
    if conflict then finish(conflict) return end
    if background and (editor or window) then
      finish("A WezTerm workspace already exists for " .. path .. ". The prompt was not sent.")
      return
    end
    if editor and not fresh then
      activate(editor, function(message)
        if not message then timing("activate", started) end
        finish(message)
      end)
      return
    end
    receipt = vim.fn.tempname()
    local descriptor, reason = vim.uv.fs_open(receipt, "wx", 384)
    if not descriptor then receipt = nil finish(reason) return end
    vim.uv.fs_close(descriptor)
    if handoff then
      -- Keep prompt contents out of process arguments and the terminal protocol.
      local saved, diagnostic = pcall(function()
        local data = vim.json.encode(handoff)
        local file = assert(vim.uv.fs_open(receipt .. ".prompt", "wx", 384))
        local written, err = vim.uv.fs_write(file, data, 0)
        vim.uv.fs_close(file)
        assert(written == #data, err or "Incomplete worktree prompt")
      end)
      if not saved then finish(tostring(diagnostic)) return end
    end
    if editor then
      activate(editor, function(message)
        if message then return finish(message) end
        local ok, result = pcall(require("forge.infra.pane_editor").deliver, editor, receipt)
        if not ok then return finish(tostring(result)) end
        channel = result
        wait_for_editor(receipt, editor, target, finish, true)
      end)
      return
    end
    local function focused(pane, message)
      if message then finish(message) return end
      timing("spawn_focus", started)
      wait_for_editor(receipt, pane, target, function(startup_error)
        if startup_error then finish(startup_error) return end
        timing("editor_ready", started)
        if window or not tabs or #tabs == 0 then finish() return end
        layout(tabs, path, pane, finish, background)
      end, handoff ~= nil)
    end
    local arguments = editor_arguments(receipt, handoff ~= nil)
    if native() then
      mux({ operation = "spawn", cwd = path, workspace = workspace, window_id = window, args = arguments,
        background = background or nil },
        function(reply, message)
          if not reply or type(reply.pane_id) ~= "number" then finish(message or "Invalid WezTerm pane ID") return end
          focused(reply.pane_id)
        end)
      return
    end
    local spawn = { "spawn", "--cwd", path }
    if window then vim.list_extend(spawn, { "--window-id", tostring(window) })
    else vim.list_extend(spawn, { "--new-window", "--workspace", workspace }) end
    spawn[#spawn + 1] = "--"
    command(vim.list_extend(spawn, arguments), function(output, error_message)
      if not output then finish(error_message) return end
      local pane = tonumber(output)
      if not pane then finish("Invalid WezTerm pane ID: " .. output) return end
      if background then focused(pane) return end
      activate(pane, function(message) focused(pane, message) end)
    end)
  end
  if snapshot then launch(snapshot) else list(launch) end
end

return M
