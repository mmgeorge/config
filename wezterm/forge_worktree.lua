local wezterm = require 'wezterm'

wezterm.on('user-var-changed', function(window, pane, name, value)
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
