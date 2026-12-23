local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })
local eq = MiniTest.expect.equality

local function session()
  local root = vim.fn.has("win32") == 1 and "D:/code/team project" or "/code/team project"
  local checkout = { path = root .. "/team/topic", branch = "team/topic" }
  local state = { panes = {}, commands = {}, launches = 0, now = 0, switches = {} }
  local terminal = require("forge.views.status.worktree_terminal")
  local home = temp.directory("worktree-home")
  stub(vim.uv, "os_homedir", function() return home end)
  stub(vim.api, "nvim_ui_send", function(sequence)
    local request = vim.base64.decode(assert(sequence:match("^\027%]1337;SetUserVar=FORGE_WORKTREE=(.+)\007$")))
    state.request = vim.fs.joinpath(home, ".cache", "wezterm", "forge", "12-" .. request)
    table.insert(state.switches, tonumber(request:match("^(%d+)%-%x+$")))
  end)
  local receipt = vim.fn.tempname()
  MiniTest.finally(function() pcall(vim.uv.fs_unlink, receipt) end)
  stub(vim.fn, "tempname", function() return receipt end)
  stub(vim.fn, "executable", function(program) return program == "wezterm" and 1 or 0 end)
  stub(vim.fn, "exepath", function(program)
    if program == "nu" and not state.without_nushell then return "/shell tools/nu" end
    return ""
  end)
  stub(vim, "env", { WEZTERM_PANE = "12", PATH = "bin", NVIM_APPNAME = "custom" })
  stub(vim.uv, "now", function() return state.now end)
  stub(vim.uv, "kill", function(pid, signal)
    if pid == vim.fn.getpid() and signal == 0 then return 0 end
  end)
  stub(vim, "defer_fn", function(callback) state.poll = callback end)
  stub(vim, "system", function(args, _, done)
    eq(vim.list_slice(args, 1, 3), { "wezterm", "cli", "--no-auto-start" })
    local command = vim.list_slice(args, 4)
    table.insert(state.commands, command)
    local output = ""
    if command[1] == "list" then
      output = vim.json.encode(state.panes)
    elseif command[1] == "spawn" then
      state.launches = state.launches + 1
      output = tostring(20 + state.launches)
      local editor = command
      if command[#command - 1] == "--execute" then
        local payload = assert(command[#command]:match("'([%w+/=]+)' | decode base64"))
        local launch = vim.json.decode(vim.base64.decode(payload))
        eq(launch.program, vim.v.progpath)
        editor = launch.arguments
      end
      if editor[#editor - 1] == "-c" and not state.unconfirmed and not state.failure then
        local source = vim.env
        vim.env = { WEZTERM_PANE = output }
        assert(loadstring(editor[#editor - 2]:sub(5)))()
        state.editor = vim.env
        assert(loadstring(editor[#editor]:sub(5)))()
        vim.env = source
      end
    end
    local failure = command[1] == "spawn" and state.failure or command[1] == "activate-pane" and state.activation_error
    done({ code = failure and 1 or 0, signal = 0, stdout = output, stderr = failure })
  end)
  function state.pane(id, workspace, title, path)
    local url = path and "file://host" .. (path:sub(1, 1) == "/" and "" or "/") .. path:gsub(" ", "%%20") .. "/"
    table.insert(state.panes, { pane_id = id, window_id = 7, workspace = workspace, title = title, cwd = url })
  end
  state.pane(12, "team project:main", "nvim", root .. "/main")
  function state.open()
    local result = {}
    terminal.open(root, checkout, function(failure)
      result.done, result.failure = true, failure
    end, state.layout)
    isolation.drain_scheduled_work()
    return result
  end
  state.target, state.receipt = checkout, receipt
  return state
end

T["requests a switch on spawn and expires an unused request"] = function()
  local state = session()
  eq(state.open(), { done = true })
  eq(state.commands[1], { "list", "--format", "json" })
  eq(vim.list_slice(state.commands[2], 1, 9), {
    "spawn", "--cwd", state.target.path, "--new-window", "--workspace", "team project:team/topic",
    "--", "/shell tools/nu", "--execute",
  })
  eq(state.editor, { WEZTERM_PANE = "21", PATH = "bin", NVIM_APPNAME = "custom" })
  eq(vim.fn.filereadable(state.receipt), 0)
  eq(state.commands[3], { "activate-pane", "--pane-id", "21" })
  eq(state.switches, { 21 })
  eq(vim.fn.filereadable(state.request), 1)
  state.poll()
  eq(vim.fn.filereadable(state.request), 0)
end

T["opens the editor directly when Nushell is unavailable"] = function()
  local state = session()
  state.without_nushell = true
  eq(state.open(), { done = true })
  eq(state.commands[2][8], vim.v.progpath)
  eq(state.switches, { 21 })
end

T["reuses a live editor after its pane title changes"] = function()
  local state = session()
  eq(state.open(), { done = true })
  state.pane(21, "team project:team/topic", "README.md", nil)
  eq(state.open(), { done = true })
  eq(state.commands[5], { "activate-pane", "--pane-id", "21" })
  eq(state.switches, { 21, 21 })
  eq(state.launches, 1)
end

T["uses a verified editor path even after detaching"] = function()
  local state = session()
  state.target.branch = nil
  state.pane(5, "team project:previous", "README - NVIM", state.target.path)
  eq(state.open(), { done = true })
  eq(state.commands[2], { "activate-pane", "--pane-id", "5" })
  eq(state.switches, { 5 })
  eq(state.launches, 0)
end

T["adds only an editor tab to a verified shell workspace"] = function()
  local state = session()
  state.pane(5, "team project:team/topic", "shell", state.target.path)
  state.layout = { { title = "main" }, { title = "tools" } }
  eq(state.open(), { done = true })
  eq(vim.list_slice(state.commands[2], 1, 8), {
    "spawn", "--cwd", state.target.path, "--window-id", "7", "--", "/shell tools/nu", "--execute",
  })
  eq(state.commands[3], { "activate-pane", "--pane-id", "21" })
  eq(state.switches, { 21 })
end

T["failed pane activation leaves the visible workspace alone"] = function()
  local state = session()
  state.activation_error = "pane closed"
  eq(state.open().failure:find("pane closed", 1, true) ~= nil, true)
  eq(state.switches, {})
end

T["one workspace snapshot recognizes shell subdirectories and rejects a same-name collision"] = function()
  local state = session()
  local root = vim.fs.dirname(vim.fs.dirname(state.target.path))
  state.pane(5, "team project:team/topic", "shell", state.target.path .. "/src")
  state.pane(6, "team project:other", "nvim", root .. "/other-copy")
  local active
  require("forge.views.status.worktree_terminal").workspaces(function(matches) active = matches end)
  isolation.drain_scheduled_work()
  eq(active(root, state.target), true)
  eq(active(root, { path = root .. "/other", branch = "other" }), false)
  eq(#state.commands, 1)
end

T["reuses another editor's named workspace when WezTerm omits the directory"] = function()
  local state = session()
  state.pane(7, "team project:team/topic", "nvim.exe", nil)
  eq(state.open(), { done = true })
  eq(state.switches, { 7 })
  eq(state.launches, 0)
end

T["a missing directory cannot mask a conflicting workspace path"] = function()
  local state = session()
  state.pane(7, "team project:team/topic", "nvim.exe", nil)
  state.pane(8, "team project:team/topic", "shell", state.target.path .. "-other")
  eq(state.open().failure:find("Cannot verify", 1, true) ~= nil, true)
  eq(#state.commands, 1)
end

T["rejects an unrelated checkout in a same-named workspace"] = function()
  local state = session()
  state.pane(9, "team project:team/topic", "nvim.exe", state.target.path .. "-other")
  eq(state.open().failure:find("Cannot verify", 1, true) ~= nil, true)
  eq(#state.commands, 1)
end

T["checks the invoking pane in the live mux before creating a worktree"] = function()
  local state = session()
  state.panes = {}
  local terminal = require("forge.views.status.worktree_terminal")
  local failure
  terminal.preflight(function(message) failure = message end)
  isolation.drain_scheduled_work()
  eq(failure, "WezTerm cannot find the invoking pane.")
  vim.env.SSH_CONNECTION = "remote"
  eq(terminal.check(), "Run this command in a local WezTerm pane.")
  eq(#state.commands, 1)
end

T["reports CLI errors and allows an explicit retry"] = function()
  local state = session()
  state.failure = "editor executable not found"
  eq(state.open().failure:find(state.failure, 1, true) ~= nil, true)
  eq(vim.fn.filereadable(state.receipt), 0)
  state.failure = nil
  eq(state.open(), { done = true })
end

T["a pane id alone cannot complete launch or allow duplicate spawns"] = function()
  local state = session()
  state.unconfirmed = true
  local first = state.open()
  eq(first.done, nil)
  eq(state.open().failure, "Already opening " .. state.target.path)
  eq(state.launches, 1)
  state.now = 5000
  state.poll()
  eq(first.failure, "WezTerm created a pane but Neovim did not confirm startup.")
  eq(state.switches, { 21 })
  eq(vim.fn.filereadable(state.receipt), 0)
end

T["creates a detached workspace with native shell splits and selects the editor"] = function()
  local state = session()
  state.target.branch = nil
  state.layout = { { title = "main", panes = { { direction = "Bottom", size = 0.25 } } }, { title = "tools" } }
  eq(state.open(), { done = true })
  eq(state.commands[2][6], "team project:detached:team/topic")
  eq(state.commands[3], { "activate-pane", "--pane-id", "21" })
  eq(state.commands[4], { "set-tab-title", "--pane-id", "21", "--", "main" })
  eq(state.commands[5], { "split-pane", "--pane-id", "21", "--bottom", "--percent", "25", "--cwd",
    state.target.path, "--", vim.fn.has("win32") == 1 and "cmd.exe" or "/bin/sh" })
  eq(state.commands[7], { "set-tab-title", "--pane-id", "22", "--", "tools" })
  eq(state.commands[8], { "activate-pane", "--pane-id", "21" })
  eq(state.switches, { 21, 21 })
end

return T
