-- Pull in the wezterm API
local wezterm                               = require 'wezterm'
-- Include sibling modules when this config is selected via WEZTERM_CONFIG_FILE.
package.path = wezterm.config_dir .. '/?.lua;' .. wezterm.config_dir .. '/?/init.lua;' .. package.path
local action                                = wezterm.action
local worktree                              = require 'worktree'

-- This will hold the configuration.
local config                                = wezterm.config_builder()
require('forge_worktree').setup(config)

config.front_end = "WebGpu"
config.webgpu_power_preference = "HighPerformance"

if wezterm.target_triple:find("windows") then
  config.default_cwd = "D:/"
  config.default_prog = { "nu" }
elseif wezterm.target_triple:find("darwin") then
  -- The macOS xterm-256color entry omits strikethrough. Use the installed WezTerm entry.
  config.term = "wezterm"
end
config.animation_fps = 30
config.max_fps = 120
config.scrollback_lines = 3000
-- Let Neovim map Ctrl-I and Tab separately.
config.enable_kitty_keyboard = true

config.font                                 = wezterm.font('Cascadia Code NF')
config.font_rules                           = {}

config.line_height                          = 1.0
config.cursor_blink_rate                    = 0

config.colors                               = {
  cursor_fg = 'black',
  cursor_bg = 'white',
  cursor_border = 'white',

  tab_bar = {
    background = 'black',
    active_tab = {
      bg_color = 'black',
      fg_color = 'white',
    },
    inactive_tab_edge = 'black',
    inactive_tab = {
      bg_color = 'black',
      fg_color = 'gray',
    },
    inactive_tab_hover = {
      bg_color = 'black',
      fg_color = 'white',
    },
    new_tab = {
      bg_color = 'black',
      fg_color = 'black',
    },
    new_tab_hover = {
      bg_color = 'black',
      fg_color = 'black',
    },
  },
}

config.window_decorations                   = "INTEGRATED_BUTTONS|RESIZE"

config.enable_tab_bar                       = true
config.hide_tab_bar_if_only_one_tab         = false
config.tab_and_split_indices_are_zero_based = true
config.show_tab_index_in_tab_bar            = false
config.show_new_tab_button_in_tab_bar       = false
-- Track workspace switches for quick toggle between last two workspaces
wezterm.on('update-status', function(window, pane)
  local current = window:active_workspace()
  local last = wezterm.GLOBAL.current_workspace

  if last and current ~= last then
    wezterm.GLOBAL.previous_workspace = last
  end
  wezterm.GLOBAL.current_workspace = current
  worktree.handle_update_status(window, pane)
end)

wezterm.on('user-var-changed', function(window, pane, name, value)
  if name == 'OPEN_LOCAL_EDITOR' then
    require('editor_workspace').handle(window, pane, value)
    return
  end
  worktree.handle_user_var_changed(window, pane, name, value)
end)

wezterm.on('format-tab-title', function(tab, tabs, panes, config, hover, max_width)
  local user_title = tab.active_pane.title
  local pwd = tab.active_pane.current_working_dir

  -- If a specific title hasn't been set by a process, use the directory
  if pwd then
    -- Convert the URL object to a local path string
    local path = pwd.file_path

    -- Handle the special case for the home directory (~)
    if path == wezterm.home_dir then
      return " ~ "
    end

    -- Match everything after the last slash
    local last_dir = path:match("([^/]+)$")
    if last_dir then
      return " " .. last_dir .. " "
    end
  end

  return " " .. user_title .. " "
end)

config.window_padding = {
  left = 4,
  right = 4,
  top = 2,
  bottom = 0,
}

config.window_frame   = {
  font = wezterm.font('Cascadia Code NF'),
  font_size = 10.0,
  active_titlebar_bg = 'black',
  inactive_titlebar_bg = 'black',
}

config.leader         = { key = 'n', mods = 'CTRL', timeout_milliseconds = 1000 }
config.keys           = {
  {
    key = 'y',
    mods = 'CTRL',
    action = action.PasteFrom 'Clipboard',
  },
  {
    key = '.',
    mods = 'CTRL',
    action = action.SendString '\x1b[46;5u',
  },
  {
    key = ',',
    mods = 'CTRL',
    action = action.SendString '\x1b[44;5u',
  },
  {
    key = 'c',
    mods = 'LEADER',
    action = wezterm.action.SpawnTab 'CurrentPaneDomain',
  },
  {
    key = '\'',
    mods = 'LEADER',
    action = wezterm.action.SplitVertical { domain = 'CurrentPaneDomain' },
  },
  {
    key = 'm',
    mods = 'LEADER',
    action = wezterm.action.TogglePaneZoomState,
  },
  {
    key = 's',
    mods = 'LEADER',
    action = wezterm.action.ShowLauncherArgs { flags = 'FUZZY|WORKSPACES' },
  },
  {
    key = 'w',
    mods = 'LEADER',
    action = worktree.menu(),
  },
  {
    key = 'j',
    mods = 'LEADER',
    action = worktree.remove_current_session(),
  },
  {
    key = 'S',
    mods = 'LEADER',
    action = wezterm.action_callback(function(window, pane)
      local prev = wezterm.GLOBAL.previous_workspace
      if prev then
        window:perform_action(wezterm.action.SwitchToWorkspace { name = prev }, pane)
      end
    end),
  },
  {
    key = 'y',
    mods = 'LEADER',
    action = wezterm.action.ActivateTabRelative(-1),
  },
  {
    key = 'z',
    mods = 'LEADER',
    action = wezterm.action.ActivateTabRelative(1),
  },
  { key = "n", mods = "LEADER", action = wezterm.action.ActivatePaneDirection("Left") },
  { key = "a", mods = "LEADER", action = wezterm.action.ActivatePaneDirection("Down") },
  { key = "e", mods = "LEADER", action = wezterm.action.ActivatePaneDirection("Up") },
  { key = "i", mods = "LEADER", action = wezterm.action.ActivatePaneDirection("Right") },
  {
    key = 'x',
    mods = 'LEADER',
    action = wezterm.action.CloseCurrentPane { confirm = false },
  },
  {
    key = 's',
    mods = 'ALT|SHIFT',
    action = wezterm.action.AdjustPaneSize { 'Up', 2 }
  },
  {
    key = 't',
    mods = 'ALT|SHIFT',
    action = wezterm.action.AdjustPaneSize { 'Down', 2 }
  },
  {
    key = 'o',
    mods = 'LEADER',
    action = wezterm.action.ActivatePaneDirection "Next"
  },
  {
    key = 'O',
    mods = 'LEADER',
    action = wezterm.action.PaneSelect {
      alphabet = 'rsthneai',
      mode = "SwapWithActiveKeepFocus"
    },
  },
  {
    key = ';',
    mods = 'LEADER',
    action = wezterm.action.ActivateCommandPalette,
  },
  {
    key = 'u',
    mods = 'LEADER',
    action = wezterm.action.PromptInputLine {
      description = 'Rename Workspace',
      action = wezterm.action_callback(function(window, pane, line)
        -- line will be `nil` if they hit escape without entering anything
        -- An empty string if they just hit enter
        -- Or the actual line of text they wrote
        if line then
          wezterm.mux.rename_workspace(
            wezterm.mux.get_active_workspace(),
            line
          )
        end
      end),
    },
  },
  {
    key = '.',
    mods = 'LEADER',
    action = wezterm.action.ActivateCopyMode,
  },
}

if wezterm.target_triple:find("darwin") then
  table.insert(config.keys, { key = 'phys:Equal', mods = 'CTRL', action = action.IncreaseFontSize })
  table.insert(config.keys, { key = 'phys:Equal', mods = 'CTRL|SHIFT', action = action.IncreaseFontSize })
  table.insert(config.keys, { key = 'phys:Minus', mods = 'CTRL', action = action.DecreaseFontSize })
  table.insert(config.keys, { key = '0', mods = 'CTRL', action = action.ResetFontSize })
end

config.key_tables     = {
  copy_mode = {
    -- Navigation
    { key = 'h', mods = 'NONE', action = action.CopyMode 'MoveForwardWordEnd' },
    { key = 'r', mods = 'NONE', action = action.CopyMode 'MoveBackwardWord' },
    { key = 't', mods = 'NONE', action = action.CopyMode 'MoveDown' },
    { key = 's', mods = 'NONE', action = action.CopyMode 'MoveUp' },
    { key = 'n', mods = 'NONE', action = action.CopyMode 'MoveLeft' },
    { key = 'i', mods = 'NONE', action = action.CopyMode 'MoveRight' },
    { key = 'f', mods = 'ALT',  action = action.CopyMode 'MoveForwardWord' },
    {
      key = ';',
      mods = 'NONE',
      action = action.CopyMode 'MoveToStartOfLineContent',
    },
    {
      key = '/',
      mods = 'NONE',
      action = action.CopyMode 'MoveToEndOfLineContent',
    },
    {
      key = 'Space',
      mods = 'NONE',
      action = action.CopyMode { SetSelectionMode = 'Cell' },
    },
    {
      key = 'Escape',
      mods = 'NONE',
      action = action.Multiple {
        { CopyMode = 'Close' },
      },
    },
    {
      key = 'q',
      mods = 'NONE',
      action = action.Multiple {
        { CopyMode = 'Close' },
      },
    },
    { key = ',', mods = 'NONE', action = action.CopyMode 'JumpReverse' },
    { key = '0', mods = 'NONE', action = action.CopyMode 'MoveToStartOfLine' },
    { key = ';', mods = 'NONE', action = action.CopyMode 'JumpAgain' },
    {
      key = 'k',
      mods = 'NONE',
      action = action.CopyMode 'MoveToScrollbackTop',
    },
    {
      key = 'K',
      mods = 'NONE',
      action = action.CopyMode 'MoveToScrollbackBottom',
    },
    {
      key = 'K',
      mods = 'SHIFT',
      action = action.CopyMode 'MoveToScrollbackBottom',
    },
    {
      key = 'p',
      mods = 'NONE',
      action = action.CopyMode { SetSelectionMode = 'Cell' },
    },
    {
      key = 'P',
      mods = 'NONE',
      action = action.CopyMode { SetSelectionMode = 'Line' },
    },
    {
      key = 'P',
      mods = 'SHIFT',
      action = action.CopyMode { SetSelectionMode = 'Line' },
    },
    {
      key = 'l',
      mods = 'NONE',
      action = action.Multiple {
        { CopyTo = 'ClipboardAndPrimarySelection' },
        { CopyMode = 'ClearSelectionMode' },
      },
    },
    {
      key = 'e',
      mods = 'NONE',
      action = action.Multiple {
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
      },
    },
    {
      key = 'a',
      mods = 'NONE',
      action = action.Multiple {
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
      },
    },
    {
      key = 'u',
      mods = 'NONE',
      action = action.Multiple {
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
        { CopyMode = 'MoveUp' },
      },
    },
    {
      key = 'o',
      mods = 'NONE',
      action = action.Multiple {
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
        { CopyMode = 'MoveDown' },
      },
    },
    { key = 'LeftArrow', mods = 'NONE', action = action.CopyMode 'MoveLeft' },
    {
      key = 'LeftArrow',
      mods = 'ALT',
      action = action.CopyMode 'MoveBackwardWord',
    },
    {
      key = 'RightArrow',
      mods = 'NONE',
      action = action.CopyMode 'MoveRight',
    },
    {
      key = 'RightArrow',
      mods = 'ALT',
      action = action.CopyMode 'MoveForwardWord',
    },
    { key = 'UpArrow',   mods = 'NONE', action = action.CopyMode 'MoveUp' },
    { key = 'DownArrow', mods = 'NONE', action = action.CopyMode 'MoveDown' },
    {
      key = "Enter",
      mods = "ALT",
      action = wezterm.action.DisableDefaultAssignment,
    },
  }
}


-- and finally, return the configuration to wezterm
return config
