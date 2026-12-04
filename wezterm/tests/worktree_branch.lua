local script_path = debug.getinfo(1, 'S').source:sub(2)
local tests_dir = script_path:match('^(.*)[/\\][^/\\]+$')
local wezterm_dir = tests_dir:match('^(.*)[/\\]tests$')
package.path = wezterm_dir .. '/?.lua;' .. package.path

local branch_source = require 'worktree_branch'

local function assert_equal(actual, expected, message)
  if actual ~= expected then
    error(message .. ': expected ' .. tostring(expected) .. ', got ' .. tostring(actual))
  end
end

local choices = branch_source.source_choices()
assert_equal(choices[1].id, 'local', 'local source must remain first')
assert_equal(choices[2].id, 'remote', 'remote source must remain second')

local fetch_args = branch_source.remote_fetch_args('origin')
assert_equal(table.concat(fetch_args, ' '),
  'fetch --prune --no-tags --no-recurse-submodules origin',
  'remote refresh must stay scoped to one remote')

assert_equal(branch_source.ref_namespace('remote', 'upstream'), 'refs/remotes/upstream',
  'remote namespace must stay scoped to the selected remote')
assert_equal(branch_source.ref_namespace('local'), 'refs/heads',
  'local namespace must avoid remote refs')
assert_equal(branch_source.logical_name('origin/feature/demo', 'remote'), 'feature/demo',
  'remote logical names must preserve branch slashes')
assert_equal(branch_source.logical_name('local-only', 'local'), 'local-only',
  'local logical names must remain unchanged')

assert_equal(branch_source.existing_remote_action({ local_exists = false }), 'create_tracking',
  'missing local branch must create a tracking branch')
assert_equal(branch_source.existing_remote_action({ local_exists = true, checked_out = true }),
  'blocked_checked_out', 'checked-out local branch must not move')
assert_equal(branch_source.existing_remote_action({ local_exists = true, same_tip = true }),
  'use_local', 'matching local branch must be reused')
assert_equal(branch_source.existing_remote_action({ local_exists = true }),
  'fast_forward', 'behind local branch must update to the selected remote')

local current_action
local command_history = {}
local fake_action = {}
local notifications = {}
local active_workspace = 'default'
local active_tab_title
local spawned_tabs = {}
local split_panes = {}
local startup_commands = {}
local focused_pane
local fake_repository = {
  common_dir = 'D:/repo/.git',
  pane_path = 'D:/repo',
  worktrees = 'worktree D:/repo\nHEAD abc123\nbranch refs/heads/main\n\n',
}

function fake_action.InputSelector(spec)
  return { kind = 'selector', spec = spec }
end

function fake_action.PromptInputLine(spec)
  return { kind = 'prompt', spec = spec }
end

function fake_action.SwitchToWorkspace(spec)
  return { kind = 'workspace', spec = spec }
end

local function command_contains(command, expected)
  return table.concat(command, ' '):find(expected, 1, true) ~= nil
end

package.preload.wezterm = function()
  return {
    GLOBAL = {},
    action = fake_action,
    action_callback = function(callback)
      return callback
    end,
    config_dir = tests_dir,
    executable_dir = wezterm_dir,
    home_dir = wezterm_dir,
    mux = {
      all_windows = function() return {} end,
      get_workspace_names = function()
        return { 'default' }
      end,
    },
    run_child_process = function(command)
      table.insert(command_history, command)
      if command_contains(command, 'rev-parse --path-format=absolute --git-common-dir') then
        return true, fake_repository.common_dir .. '\n', ''
      end
      if command_contains(command, 'worktree list --porcelain') then
        return true, fake_repository.worktrees, ''
      end
      if command_contains(command, 'worktree remove D:/code/test-wt/master') then
        if fake_repository.removal_error then
          return false, '', fake_repository.removal_error
        end
        if fake_repository.removal_hides_path then fake_repository.missing_worktree = true end
        fake_repository.worktrees = 'worktree ' .. fake_repository.common_dir .. '\nbare\n\n'
        return true, '', ''
      end
      if command[1] == 'powershell.exe' and command_contains(command, 'Get-Item -LiteralPath') then
        if fake_repository.inaccessible then return false, '', 'access denied' end
        return true, fake_repository.missing_worktree and 'missing\n' or 'available\n', ''
      end
      if command[1] == 'cmd.exe' then
        if fake_repository.inaccessible and command_contains(command, 'if exist "D:/code/test-wt/master"') then
          return false, '', 'access denied'
        end
        if fake_repository.missing_worktree and command_contains(command, 'if exist "D:/code/test-wt/master"') then
          return true, 'no\n', ''
        end
        return true, 'yes\n', ''
      end
      if command_contains(command, ' remote') then
        return true, 'origin\n', ''
      end
      if command_contains(command, 'for-each-ref') and fake_repository.branch_error then
        return false, '', fake_repository.branch_error
      end
      if command_contains(command, 'for-each-ref') and command_contains(command, 'refs/remotes/origin') then
        return true, 'origin\t100\trefs/remotes/origin/master\tEND\norigin/main\t100\t\tEND\norigin/master\t100\t\tEND\norigin/coworker/demo\t90\t\tEND\norigin/behind\t80\t\tEND\n', ''
      end
      if command_contains(command, 'for-each-ref') and command_contains(command, 'refs/heads') then
        return true, 'main\t100\t\tEND\nlocal-only\t90\t\tEND\n', ''
      end
      if command_contains(command, 'show-ref --verify --quiet refs/heads/coworker/demo') then
        return false, '', ''
      end
      if command_contains(command, 'show-ref --verify --quiet refs/heads/mmgeorge/progress')
        or command_contains(command, 'show-ref --verify --quiet refs/heads/mmgeorge/failed')
        or command_contains(command, 'show-ref --verify --quiet refs/heads/mmgeorge/healthy')
        or command_contains(command, 'show-ref --verify --quiet refs/heads/mmgeorge/recovered')
        or command_contains(command, 'show-ref --verify --quiet refs/heads/mmgeorge/named-storage')
      then
        return false, '', ''
      end
      if command_contains(command, 'rev-parse --verify origin/behind') then
        return true, 'remote-tip\n', ''
      end
      if command_contains(command, 'rev-list --left-right --count') then
        return true, (fake_repository.comparison or '0 1') .. '\n', ''
      end
      if command_contains(command, 'rev-parse --verify behind') then
        return true, 'local-tip\n', ''
      end
      return true, '', ''
    end,
    target_triple = 'x86_64-pc-windows-msvc',
    time = {
      call_after = function(_, callback)
        callback()
      end,
    },
  }
end

local worktree = require 'worktree'
assert_equal(worktree.settings.creation_runner_path, wezterm_dir .. '/../scripts/create-worktree.nu',
  'creation runner must resolve relative to the worktree module instead of the top-level config loader')
worktree.settings.debug = false
assert_equal(type(worktree.menu), 'function', 'worktree module must load with the branch-source model')
assert_equal(worktree.settings.branch_prefix, 'mmgeorge/', 'default branch prefix must use mmgeorge')
assert_equal(worktree.settings.layouts.by_repo.webgis.branch_prefix, 'matt9222/',
  'webgis repository must retain the matt9222 prefix')

local fake_window = {}
function fake_window:active_workspace()
  return active_workspace
end
function fake_window:active_tab()
  return {
    set_title = function(_, title)
      active_tab_title = title
    end,
  }
end
function fake_window:mux_window()
  return {
    spawn_tab = function(_, spec)
      local tab = {
        set_title = function(_, title)
          spec.title = title
        end,
      }
      local pane = {
        send_text = function(_, command)
          table.insert(startup_commands, command)
        end,
      }
      table.insert(spawned_tabs, spec)
      return tab, pane
    end,
  }
end
function fake_window:perform_action(action)
  current_action = action
end
function fake_window:toast_notification(_, message)
  table.insert(notifications, message)
end

local fake_pane = {}
function fake_pane:get_current_working_dir()
  return { file_path = fake_repository.pane_path }
end
function fake_pane:split(spec)
  table.insert(split_panes, spec)
  return {
    send_text = function(_, command)
      table.insert(startup_commands, command)
    end,
  }
end
function fake_pane:send_text(command)
  table.insert(startup_commands, command)
end
function fake_pane:activate()
  focused_pane = self
end

local function choose_id(id)
  assert_equal(current_action.kind, 'selector', 'expected a selector before choosing ' .. id)
  current_action.spec.action(fake_window, fake_pane, id)
end

local function command_history_contains(expected)
  for _, command in ipairs(command_history) do
    if command_contains(command, expected) then
      return true
    end
  end

  return false
end

local function current_spawn_contains(expected)
  local spawn = current_action.spec and current_action.spec.spawn
  local args = spawn and spawn.args or {}
  return table.concat(args, ' '):find(expected, 1, true) ~= nil
end

local function choice_by_id(id)
  for _, choice in ipairs(current_action.spec.choices) do
    if choice.id == id then
      return choice
    end
  end

  return nil
end

local function notification_contains(expected)
  for _, message in ipairs(notifications) do
    if message:find(expected, 1, true) then
      return true
    end
  end

  return false
end

local function open_branch_source(mode)
  command_history = {}
  notifications = {}
  worktree.menu()(fake_window, fake_pane)
  choose_id('create-current')
  choose_id(mode)
end

open_branch_source('new')
choose_id('remote')
assert_equal(command_history_contains('fetch --prune --no-tags --no-recurse-submodules origin'), true,
  'new branch remote source must refresh only the selected remote')
assert_equal(current_action.spec.title, 'Start point from origin for repo',
  'new branch remote source must show refreshed remote refs')
assert_equal(choice_by_id('origin'), nil,
  'remote source must omit the symbolic remote HEAD')
choose_id('origin/main')
assert_equal(current_action.kind, 'prompt', 'new branch start point must prompt for a branch name')
current_action.spec.action(fake_window, fake_pane, 'temp')
assert_equal(command_history_contains('worktree add -b mmgeorge/temp'), false,
  'existing branch collision must stop before git worktree add')
assert_equal(notification_contains('Branch mmgeorge/temp already exists'), true,
  'existing branch collision must explain how to use the local branch flow')

open_branch_source('new')
choose_id('local')
assert_equal(command_history_contains(' fetch '), false,
  'new branch local source must not fetch')
assert_equal(current_action.spec.title, 'Start point from local for repo',
  'new branch local source must show local refs')

choose_id('main')
worktree.settings.layouts.by_repo.repo = {
  tabs = worktree.settings.layouts.by_repo.webgis.tabs,
}
current_action.spec.action(fake_window, fake_pane, 'progress')
assert_equal(current_action.kind, 'workspace', 'new local branch must switch to a progress workspace immediately')
assert_equal(current_action.spec.name, 'repo:mmgeorge/progress',
  'progress workspace must use the future worktree branch name')
assert_equal(current_action.spec.spawn.cwd, 'D:/repo/.git',
  'progress runner must start from the existing repository path')
assert_equal(current_action.spec.spawn.args[1], 'nu',
  'progress workflow must use the cross-platform Nushell runner')
assert_equal(current_spawn_contains('--no-config-file'), false,
  'progress runner must not suppress the user Nushell configuration')
assert_equal(current_spawn_contains(
  'create-worktree.nu --repository-path D:/repo/.git --worktree-path D:/mmgeorge/progress --start-point main --new-branch mmgeorge/progress'), true,
  'progress workspace must receive the complete worktree creation request')
assert_equal(current_spawn_contains('--use-cached-remote-base'), true,
  'new branch from a local base must compare against its cached remote branch')
assert_equal(command_history_contains('worktree add -b mmgeorge/progress'), false,
  'Lua must not block on git worktree add before switching workspaces')

fake_repository.worktrees = table.concat({
  'worktree D:/repo',
  'HEAD abc123',
  'branch refs/heads/main',
  '',
  'worktree D:/mmgeorge/progress',
  'HEAD def456',
  'branch refs/heads/mmgeorge/progress',
  '',
}, '\n')
active_workspace = 'repo:mmgeorge/progress'
worktree.handle_user_var_changed(fake_window, fake_pane, 'WORKTREE_CREATE_READY', active_workspace)
assert_equal(active_tab_title, 'main',
  'successful creation must apply the layout without waiting for a status event')
assert_equal(#spawned_tabs, 1, 'WebGIS layout must create its Copilot tab')
assert_equal(spawned_tabs[1].title, 'copilot', 'second tab must use the WebGIS title')
assert_equal(spawned_tabs[1].cwd, 'D:/mmgeorge/progress', 'Copilot tab must start in the new worktree')
assert_equal(#split_panes, 1, 'WebGIS layout must create its development split')
assert_equal(split_panes[1].direction, 'Bottom', 'development split must remain below the editor')
assert_equal(focused_pane, fake_pane, 'WebGIS layout must focus the editor pane')
assert_equal(#startup_commands, 3, 'each configured WebGIS pane must receive its startup command')
assert_equal(startup_commands[1], 'nvim\n', 'editor startup must remain attached to the primary pane')
assert_equal(startup_commands[2],
  worktree.settings.layouts.by_repo.webgis.tabs[1].panes[1].first_run_commands.commands[1] .. '\n',
  'development startup must remain attached to the split pane')
assert_equal(startup_commands[3],
  worktree.settings.layouts.by_repo.webgis.tabs[2].first_run_commands.commands[1] .. '\n',
  'Copilot startup must retain its configured WebGIS instructions and skills')
worktree.handle_update_status(fake_window, fake_pane)
worktree.handle_user_var_changed(fake_window, fake_pane, 'WORKTREE_CREATE_READY', active_workspace)
assert_equal(#spawned_tabs, 1, 'later status and repeated readiness events must not duplicate tabs')
assert_equal(#split_panes, 1, 'later events must not duplicate splits')
assert_equal(#startup_commands, 3, 'later events must not rerun startup commands')
worktree.settings.layouts.by_repo.repo = nil
active_workspace = 'default'

open_branch_source('new')
choose_id('local')
choose_id('main')
current_action.spec.action(fake_window, fake_pane, 'failed')
active_workspace = 'repo:mmgeorge/failed'
worktree.handle_user_var_changed(fake_window, fake_pane, 'WORKTREE_CREATE_FAILED', active_workspace)
assert_equal(notification_contains('Worktree creation failed'), true,
  'failed progress runner completion must remain visible to the user')
assert_equal(#spawned_tabs, 1, 'failed creation must not create layout tabs')
active_workspace = 'default'

open_branch_source('existing')
choose_id('remote')
assert_equal(command_history_contains('fetch --prune --no-tags --no-recurse-submodules origin'), true,
  'existing remote source must refresh only the selected remote')
assert_equal(current_action.spec.title, 'Existing branch from origin for repo',
  'existing remote source must show refreshed remote refs')
choose_id('origin/coworker/demo')
local recorded_commands = {}
for _, command in ipairs(command_history) do
  table.insert(recorded_commands, table.concat(command, ' '))
end
assert_equal(current_action.kind, 'workspace',
  'newly discovered remote branch must open a progress workspace')
assert_equal(current_spawn_contains(
  '--start-point origin/coworker/demo --new-branch coworker/demo'), true,
  'newly discovered remote branch must pass its tracking branch request to the progress runner\n'
    .. table.concat(recorded_commands, '\n') .. '\nspawn: ' .. table.concat(current_action.spec.spawn.args, ' '))
assert_equal(current_spawn_contains('--use-cached-remote-base'), false,
  'explicit remote branch must remain the selected worktree start point')

open_branch_source('existing')
choose_id('remote')
local existing_remote_choice_ids = {}
for _, choice in ipairs(current_action.spec.choices) do
  table.insert(existing_remote_choice_ids, choice.id)
end
assert_equal(choice_by_id('origin/behind') ~= nil, true,
  'existing remote source must include origin/behind: ' .. table.concat(existing_remote_choice_ids, ', '))
choose_id('origin/behind')
recorded_commands = {}
for _, command in ipairs(command_history) do
  table.insert(recorded_commands, table.concat(command, ' '))
end
assert_equal(command_history_contains('fetch --no-tags --no-write-fetch-head --no-recurse-submodules . refs/remotes/origin/behind:refs/heads/behind'), true,
  'remote source must fast-forward a matching local branch that is behind\n' .. table.concat(recorded_commands, '\n'))

open_branch_source('existing')
choose_id('local')
assert_equal(command_history_contains(' fetch '), false,
  'existing local source must not fetch')
assert_equal(current_action.spec.title, 'Existing branch from local for repo',
  'existing local source must show local refs')
choose_id('local-only')
assert_equal(current_action.kind, 'workspace',
  'existing local branch must open a progress workspace')
assert_equal(current_spawn_contains('--start-point local-only --workspace-name repo:local-only'), true,
  'existing local branch must pass its local tip to the progress runner')
assert_equal(current_spawn_contains('--new-branch'), false,
  'existing local branch must not ask the progress runner to create a branch')
assert_equal(current_spawn_contains('--use-cached-remote-base'), false,
  'existing local branch must preserve its selected local tip')

fake_repository.worktrees = fake_repository.worktrees .. table.concat({
  '',
  'worktree D:/mmgeorge/local-only',
  'HEAD def456',
  'branch refs/heads/local-only',
  '',
}, '\n')
worktree.settings.layouts.by_repo.repo = {
  tabs = worktree.settings.layouts.by_repo.webgis.tabs,
}
worktree.handle_user_var_changed(fake_window, fake_pane, 'WORKTREE_CREATE_READY', 'repo:local-only')
assert_equal(#spawned_tabs, 1, 'background completion must not apply its layout to the current workspace')
active_workspace = 'repo:local-only'
worktree.handle_update_status(fake_window, fake_pane)
assert_equal(#spawned_tabs, 2, 'background completion must retain its layout for workspace activation')
assert_equal(#split_panes, 2, 'workspace activation must apply the deferred development split')
worktree.handle_update_status(fake_window, fake_pane)
assert_equal(#spawned_tabs, 2, 'deferred layout must also apply exactly once')
worktree.settings.layouts.by_repo.repo = nil
active_workspace = 'default'

fake_repository = {
  common_dir = 'D:/code/test-wt/.bare',
  pane_path = '/D:/code/test-wt',
  worktrees = table.concat({
    'worktree D:/code/test-wt/.bare',
    'bare',
    '',
    'worktree D:/code/test-wt/master',
    'HEAD abc123',
    'branch refs/heads/master',
    '',
  }, '\n'),
}
worktree.menu()(fake_window, fake_pane)
assert_equal(choice_by_id('create-current') ~= nil, true,
  'bare repository root must offer new worktree creation for the current repository')
assert_equal(command_history_contains('git -C D:/code/test-wt rev-parse'), true,
  'Windows file URL paths must lose their leading slash before Git runs')
local main_worktree_choice = choice_by_id('D:/code/test-wt/master')
assert_equal(main_worktree_choice ~= nil, true,
  'bare repository root must list its main worktree')
assert_equal(main_worktree_choice.label:sub(1, 2), '* ',
  'bare repository root must resolve its main worktree as current')
assert_equal(choice_by_id('D:/code/test-wt/.bare'), nil,
  'bare Git storage must not appear as a worktree')

open_branch_source('new')
choose_id('remote')
assert_equal(command_history_contains('git -C D:/code/test-wt/.bare remote'), true,
  'remote discovery must use Git storage even when the main worktree exists')
assert_equal(command_history_contains('git -C D:/code/test-wt/.bare fetch'), true,
  'remote refresh must use Git storage even when the main worktree exists')
assert_equal(command_history_contains('git -C D:/code/test-wt/.bare for-each-ref'), true,
  'branch listing must use Git storage even when the main worktree exists')
choose_id('origin/main')
current_action.spec.action(fake_window, fake_pane, 'healthy')
assert_equal(current_action.spec.spawn.cwd, 'D:/code/test-wt/.bare',
  'creation must use Git storage even when the main worktree exists')
assert_equal(current_spawn_contains('--repository-path D:/code/test-wt/.bare'), true,
  'Git creation commands must target storage instead of the main worktree')

fake_repository.pane_path = 'D:/code/test-wt/.bare'
worktree.menu()(fake_window, fake_pane)
assert_equal(choice_by_id('remove-current'), nil,
  'bare Git storage must not resolve as a removable current worktree')

-- A deleted linked worktree must not become the cwd for repository operations.
fake_repository.worktrees = fake_repository.worktrees:gsub(
  'branch refs/heads/master\n',
  'branch refs/heads/master\nprunable gitdir file points to non-existent location\n'
)
fake_repository.pane_path = 'D:/code/test-wt'
open_branch_source('new')
choose_id('remote')
assert_equal(command_history_contains('git -C D:/code/test-wt/.bare remote'), true,
  'remote discovery must use Git storage when all linked worktrees are stale')
assert_equal(command_history_contains('git -C D:/code/test-wt/master'), false,
  'stale worktree paths must not be used for Git commands')
assert_equal(choice_by_id('origin/main') ~= nil, true,
  'remote branches must populate when the main worktree was deleted')
assert_equal(choice_by_id('origin/master') ~= nil, true,
  'remote master must remain available alongside main')
choose_id('origin/main')
current_action.spec.action(fake_window, fake_pane, 'recovered')
assert_equal(current_action.kind, 'workspace',
  'a new branch from a bare repository must launch the creation runner')
assert_equal(current_action.spec.spawn.cwd, 'D:/code/test-wt/.bare',
  'the creation runner must start in the surviving bare repository')
assert_equal(current_spawn_contains('--repository-path D:/code/test-wt/.bare'), true,
  'the creation runner must run Git against the surviving bare repository')
worktree.menu()(fake_window, fake_pane)
assert_equal(choice_by_id('D:/code/test-wt/master'), nil,
  'stale linked worktrees must not be offered as switch targets')

fake_repository.worktrees = fake_repository.worktrees:gsub('refs/heads/master', 'refs/heads/main')
local stale_inventory = fake_repository.worktrees
fake_repository.missing_worktree = true
open_branch_source('existing')
assert_equal(command_history_contains('worktree remove D:/code/test-wt/master'), false,
  'browsing branches must not remove registrations')
assert_equal(command_history_contains('worktree remove --force'), false,
  'stale registration cleanup must never force removal')
choose_id('local')
assert_equal(choice_by_id('main') ~= nil, true,
  'a stale registration must not hide local main')
choose_id('main')
assert_equal(current_action.kind, 'workspace', 'local main must launch checkout after stale registration cleanup')

fake_repository.worktrees = stale_inventory
open_branch_source('existing')
choose_id('remote')
choose_id('origin/main')
assert_equal(current_action.kind, 'workspace', 'remote main must launch checkout after stale registration cleanup')

fake_repository.worktrees = stale_inventory
fake_repository.removal_error = 'registration cleanup failed'
open_branch_source('existing')
choose_id('local')
choose_id('main')
assert_equal(notification_contains('registration cleanup failed'), true,
  'failed registration cleanup must show the underlying Git error')
fake_repository.removal_error = nil

fake_repository.missing_worktree = false
open_branch_source('existing')
assert_equal(command_history_contains('worktree remove D:/code/test-wt/master'), false,
  'an existing directory must not be removed even if Git marks its registration prunable')
choose_id('remote')
choose_id('origin/main')
assert_equal(notification_contains('checkout requires'), true,
  'checkout must continue protecting a registered branch with an existing directory')


-- Fresh admission must switch to a live checkout rather than recreate it.
fake_repository.worktrees = stale_inventory:gsub('prunable gitdir file points to non%-existent location\n', '')
open_branch_source('existing')
choose_id('local')
choose_id('main')
assert_equal(current_action.kind, 'workspace', 'live local branch must switch to its worktree')
assert_equal(current_action.spec.name, 'test-wt:main', 'live checkout must select the existing branch workspace')
assert_equal(current_spawn_contains('create-worktree.nu'), false, 'switching must not run creation')
assert_equal(command_history_contains('worktree remove'), false, 'switching must not remove registrations')

fake_repository.worktrees = stale_inventory
fake_repository.inaccessible = true
open_branch_source('existing')
choose_id('local')
choose_id('main')
assert_equal(notification_contains('inaccessible'), true, 'path probe failures must be explicit')
assert_equal(command_history_contains('worktree remove'), false, 'path probe errors must not cause cleanup')
fake_repository.inaccessible = false

fake_repository.worktrees = stale_inventory:gsub('prunable gitdir file points to non%-existent location', 'locked keep offline')
fake_repository.missing_worktree = true
open_branch_source('existing')
choose_id('local')
choose_id('main')
assert_equal(notification_contains('locked'), true, 'locked missing worktrees must stay protected')
assert_equal(command_history_contains('worktree remove'), false, 'locked worktrees must not be cleaned')

-- A different branch must not clean unrelated missing registrations.
fake_repository.worktrees = stale_inventory
open_branch_source('existing')
choose_id('local')
choose_id('local-only')
assert_equal(current_action.kind, 'workspace', 'unrelated stale worktree must not block checkout')
assert_equal(command_history_contains('worktree remove'), false, 'cleanup must target only the selected branch or destination')

for _, comparison in ipairs({ '1 0', '1 1' }) do
  fake_repository.comparison = comparison
  open_branch_source('existing')
  choose_id('remote')
  choose_id('origin/behind')
  assert_equal(notification_contains('commits absent from the remote'), true, 'ahead and diverged branches must be preserved')
  assert_equal(command_history_contains('--no-write-fetch-head'), false, 'unsafe remote updates must not run')
  assert_equal(command_history_contains('branch --force'), false, 'checkout must never force a branch update')
end
fake_repository.comparison = nil

fake_repository.branch_error = 'ref database unavailable'
open_branch_source('existing')
choose_id('local')
assert_equal(notification_contains('ref database unavailable'), true, 'branch listing must retain the actual Git failure')
assert_equal(notification_contains('No local branches'), false, 'a listing failure is not an empty repository')
fake_repository.branch_error = nil

-- Bare detection must come from Git's inventory, not a directory spelling.
fake_repository.common_dir = 'D:/code/test-wt/storage.git'
fake_repository.worktrees = 'worktree D:/code/test-wt/storage.git\nbare\n\n'
worktree.settings.layouts.by_repo['test-wt'] = {
  new_worktree_setup = worktree.settings.layouts.by_repo.webgis.new_worktree_setup,
}
open_branch_source('new')
choose_id('local')
choose_id('main')
current_action.spec.action(fake_window, fake_pane, 'named-storage')
assert_equal(current_action.kind, 'workspace', 'arbitrarily named bare storage must support creation')
assert_equal(current_action.spec.spawn.cwd, 'D:/code/test-wt/storage.git', 'Git operations must use the actual common directory')
assert_equal(current_spawn_contains('--worktree-path D:/code/test-wt/mmgeorge/named-storage'), true,
  'bare worktree placement must not depend on the storage directory name')
assert_equal(current_spawn_contains('--seed-source D:/code/test-wt .forge.json'), true,
  'Root Forge settings must be copied from beside bare storage without a default-branch checkout')
local shared_forge
for _, spec in ipairs(worktree.settings.layouts.by_repo.webgis.new_worktree_setup.symlinks) do
  if spec.path == '.forge' then shared_forge = spec end
end
assert_equal(shared_forge and shared_forge.target, '.forge', 'WebGIS must link the shared Forge directory')
assert_equal(shared_forge and shared_forge.target_base, 'worktree_parent', 'Forge must resolve beside bare storage')
worktree.settings.layouts.by_repo['test-wt'] = nil


-- A bare layout has no protected primary checkout, even for main/master.
fake_repository = {
  common_dir = 'D:/code/test-wt/.bare',
  pane_path = 'D:/code/test-wt/master',
  worktrees = 'worktree D:/code/test-wt/.bare\nbare\n\nworktree D:/code/test-wt/master\nHEAD abc123\nbranch refs/heads/master\n\n',
  removal_hides_path = true,
}
active_workspace = 'test-wt:master'
command_history = {}
worktree.menu()(fake_window, fake_pane)
assert_equal(choice_by_id('remove-current') ~= nil, true, 'the preferred bare checkout must be removable')
choose_id('remove')
assert_equal(choice_by_id('D:/code/test-wt/master') ~= nil, true, 'the general removal picker must include the current checkout')
choose_id('D:/code/test-wt/master')
assert_equal(current_action.spec.title, 'Remove current worktree', 'current removal must ask for confirmation')
assert_equal(command_history_contains('worktree remove'), false, 'selecting a worktree must not remove it before confirmation')
choose_id('remove-current')
assert_equal(current_action.kind, 'workspace', 'removal must switch away before deleting')
assert_equal(current_action.spec.name, 'default', 'current worktree must switch to a different workspace')
local queued_removal = require('wezterm').GLOBAL.worktree_pending_removals.default
assert_equal(queued_removal.worktree_workspace_name, 'test-wt:master', 'queued removal must close the actual source workspace')
assert_equal(queued_removal.repo_git_path, 'D:/code/test-wt/.bare', 'queued removal must retain the common Git directory')
active_workspace = 'default'
worktree.handle_update_status(fake_window, fake_pane)
assert_equal(command_history_contains('git -C D:/code/test-wt/.bare worktree remove --force D:/code/test-wt/master'), true,
  'removal must execute against bare storage after switching workspaces')
assert_equal(command_history_contains('branch -D'), false, 'removing a worktree must retain its branch')

-- The actual primary worktree of an ordinary repository stays protected.
fake_repository = {
  common_dir = 'D:/repo/.git', pane_path = 'D:/repo',
  worktrees = 'worktree D:/repo\nHEAD abc123\nbranch refs/heads/main\n\n',
}
worktree.menu()(fake_window, fake_pane)
assert_equal(choice_by_id('remove-current'), nil, 'an ordinary repository primary worktree must stay protected')
notifications = {}
choose_id('remove')
assert_equal(notification_contains('No linked worktrees'), true, 'protected primary worktrees must be excluded from removal')
