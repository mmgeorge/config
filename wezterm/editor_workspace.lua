local wezterm = require 'wezterm'
local M = {}

local function normalize(path)
  path = path:gsub('\\', '/'):gsub('/$', '')
  if wezterm.target_triple:find('windows') then return path:lower() end
  return path
end

local function existing(request)
  local fallback
  local cwd = normalize(request.cwd)
  for _, window in ipairs(wezterm.mux.all_windows()) do
    local name = window:get_workspace()
    local exact = name == request.workspace
    local prefix = request.match_cwd_prefix
    if exact or (type(prefix) == 'string' and name:sub(1, #prefix) == prefix) then
      for _, tab in ipairs(window:tabs()) do
        for _, pane in ipairs(tab:panes()) do
          local url = not exact and pane:get_current_working_dir()
          local matches_path = url and url.file_path and normalize(url.file_path) == cwd
          if exact or matches_path then
            fallback = fallback or window
            local process = (pane:get_foreground_process_name() or ''):lower():match('[^/\\]+$')
            if process == 'nvim' or process == 'nvim.exe' then return window, tab, pane end
          end
        end
      end
    end
  end
  return fallback
end

local function open(caller, source, request)
  local destination, tab, pane = existing(request)
  if not pane then
    local spawn = { cwd = request.cwd, args = { request.editor }, set_environment_variables = request.paths }
    if destination then
      tab, pane = destination:spawn_tab(spawn)
    else
      spawn.workspace = request.workspace
      tab, pane, destination = wezterm.mux.spawn_window(spawn)
    end
  end
  local name = destination:get_workspace()
  if caller:active_workspace() ~= name then
    caller:perform_action(wezterm.action.SwitchToWorkspace { name = name }, source)
  end
  tab:activate()
  pane:activate()
  destination:gui_window():focus()
end

function M.handle(window, pane, nonce)
  -- Terminal output alone must not be able to supply a command or take focus.
  if #nonce ~= 36 or not nonce:match('^[0-9a-f%-]+$') then return end
  local path = ('%s/.cache/wezterm/open-editor/%d-%s.json'):format(wezterm.home_dir, pane:pane_id(), nonce)
  local file = io.open(path, 'r')
  if not file then return end
  local payload = file:read('*a')
  file:close()
  local ok, err = pcall(function()
    assert(os.remove(path))
    open(window, pane, wezterm.json_parse(payload))
  end)
  if not ok then window:toast_notification('Open worktree', tostring(err), nil, 5000) end
end

return M
