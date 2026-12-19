local wezterm = require 'wezterm'
local M = {}

function M.setup(config)
  local environment = config.set_environment_variables or {}
  environment.FORGE_WEZTERM_MUX = '1'
  config.set_environment_variables = environment
end

function M.focus(caller, source, destination, tab, pane)
  local name = destination:get_workspace()
  if caller:active_workspace() ~= name then
    caller:perform_action(wezterm.action.SwitchToWorkspace { name = name }, source)
  end
  tab:activate()
  pane:activate()
  local gui = destination:gui_window()
  if gui then gui:focus() end
end

local function dispatch(window, source, request)
  if request.operation == 'list' then
    local panes = {}
    for _, destination in ipairs(wezterm.mux.all_windows()) do
      local workspace, id = destination:get_workspace(), destination:window_id()
      for _, tab in ipairs(destination:tabs()) do
        for _, pane in ipairs(tab:panes()) do
          local cwd = pane:get_current_working_dir()
          if cwd and type(cwd) ~= 'string' then
            cwd = cwd.scheme == 'file' and ('file://' .. cwd.path) or tostring(cwd)
          end
          panes[#panes + 1] = {
            pane_id = pane:pane_id(), window_id = id, workspace = workspace,
            title = pane:get_title(), cwd = cwd or '',
          }
        end
      end
    end
    return { panes = panes }
  end

  local destination, tab, pane
  if request.operation == 'activate' then
    pane = assert(wezterm.mux.get_pane(request.pane_id), 'Editor pane closed')
    destination, tab = pane:window(), pane:tab()
  elseif request.operation == 'spawn' then
    local launch = { cwd = request.cwd, args = request.args }
    if request.window_id then
      destination = assert(wezterm.mux.get_window(request.window_id), 'Workspace closed')
      tab, pane = destination:spawn_tab(launch)
    else
      launch.workspace = request.workspace
      tab, pane, destination = wezterm.mux.spawn_window(launch)
    end
  else
    error('Unknown worktree request')
  end
  if not request.background then M.focus(window, source, destination, tab, pane) end
  return { pane_id = pane:pane_id() }
end

local function handle(window, pane, nonce)
  if #nonce ~= 32 or not nonce:match('^%x+$') then return end
  local path = ('%s/.cache/wezterm/forge/%d-%s'):format(wezterm.home_dir, pane:pane_id(), nonce)
  local file = io.open(path .. '.json', 'rb')
  if not file then return end
  local data = file:read('*a')
  file:close()
  -- A terminal escape alone cannot supply a command or replay a request.
  if not os.remove(path .. '.json') then return end
  local ok, result = pcall(function()
    return dispatch(window, pane, wezterm.json_parse(data))
  end)
  local response = wezterm.json_encode(ok and result or { failure = tostring(result) })
  local reply = assert(io.open(path .. '.tmp', 'wb'))
  assert(reply:write(response))
  assert(reply:close())
  assert(os.rename(path .. '.tmp', path .. '.reply'))
end

-- Register on load so configurations that only require the module keep CLI switching.
wezterm.on('user-var-changed', function(window, pane, name, value)
  if name == 'FORGE_MUX' then
    local ok, reason = pcall(handle, window, pane, value)
    if not ok then window:toast_notification('Open worktree', tostring(reason), nil, 5000) end
    return
  end
  if name ~= 'FORGE_WORKTREE' then return end
  local id = value:match('^(%d+)%-%x+$')
  if not id then return end
  local path = ('%s/.cache/wezterm/forge/%d-%s'):format(wezterm.home_dir, pane:pane_id(), value)
  if not os.remove(path) then return end
  local destination = wezterm.mux.get_pane(tonumber(id)):window()
  window:perform_action(wezterm.action.SwitchToWorkspace { name = destination:get_workspace() }, pane)
  local gui = destination:gui_window()
  if gui then gui:focus() end
end)

return M
