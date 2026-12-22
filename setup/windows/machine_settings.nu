const smart_app_control = {key: 'SYSTEM\CurrentControlSet\Control\CI\Policy', name: 'VerifiedAndReputablePolicyState'}
const developer_mode = {key: 'SOFTWARE\Microsoft\Windows\CurrentVersion\AppModelUnlock', name: 'AllowDevelopmentWithoutDevLicense'}
const sudo = {key: 'SOFTWARE\Microsoft\Windows\CurrentVersion\Sudo', name: 'Enabled'}

# Administrator task names that change machine settings instead of installing packages.
export const setting_tasks = ['SmartAppControl' 'DevDriveAntivirus' 'DeveloperMode' 'Sudo']

# List the administrator tasks for machine settings that differ from the development defaults.
# Every check reads machine state without elevation and prints one status line.
export def pending-machine-settings [] {
  [
    (if (smart-app-control-active) { 'SmartAppControl' })
    (if (dev-drive-antivirus-attached) { 'DevDriveAntivirus' })
    (if (developer-mode-off) { 'DeveloperMode' })
    (if (sudo-disabled) { 'Sudo' })
  ] | compact
}

# Apply the named machine settings. Requires an elevated process.
export def apply-machine-settings [tasks: list<string>] {
  if 'SmartAppControl' in $tasks { disable-smart-app-control }
  if 'DevDriveAntivirus' in $tasks { detach-dev-drive-antivirus }
  if 'DeveloperMode' in $tasks { set-machine-value $developer_mode 1 }
  if 'Sudo' in $tasks { enable-sudo }
}

# Smart App Control hashes each new unsigned executable and queries its cloud
# reputation before the first launch, even in evaluation mode.
def smart-app-control-active [] {
  let state = registry query --hklm $smart_app_control.key $smart_app_control.name | get value
  if $state == 0 {
    print 'Smart App Control: off (skip)'
    return false
  }
  let mode = if $state == 2 { 'evaluation' } else { 'on' }
  print $"Smart App Control: ($mode) \(turn off)"
  true
}

def dev-drive-antivirus-attached [] {
  let policy = ^fsutil.exe devdrv query | complete
  if $policy.exit_code != 0 {
    error make {msg: $"Dev Drive policy detection failed: ($policy.stdout | str trim)"}
  }
  if ($policy.stdout | str contains 'may not be protected by antivirus filter') {
    print 'Dev Drive antivirus: detached (skip)'
    return false
  }
  print 'Dev Drive antivirus: attached (detach)'
  true
}

def developer-mode-off [] {
  if (optional-machine-value $developer_mode) == 1 {
    print 'Developer Mode: on (skip)'
    return false
  }
  print 'Developer Mode: off (turn on)'
  true
}

# An existing sudo mode is kept, whichever mode it is.
def sudo-disabled [] {
  if (optional-machine-value $sudo | default 0) != 0 {
    print 'Sudo: enabled (skip)'
    return false
  }
  print 'Sudo: disabled (enable in a new window)'
  true
}

# Windows creates these values when the setting is first turned on.
def optional-machine-value [setting: record] {
  try { registry query --hklm $setting.key $setting.name | get value } catch { null }
}

def disable-smart-app-control [] {
  set-machine-value $smart_app_control 0
  # CiTool waits for a key press unless it formats output as JSON.
  ^CiTool.exe --refresh -json
  if $env.LAST_EXIT_CODE != 0 { error make {msg: 'Code Integrity policy refresh failed.'} }
}

# The policy covers every Dev Drive and applies when each volume next mounts.
def detach-dev-drive-antivirus [] {
  ^fsutil.exe devdrv enable /disallowAv
  if $env.LAST_EXIT_CODE != 0 { error make {msg: 'Dev Drive antivirus policy update failed.'} }
}

def enable-sudo [] {
  ^sudo.exe config --enable forceNewWindow
  if $env.LAST_EXIT_CODE != 0 { error make {msg: 'Sudo configuration failed.'} }
}

def set-machine-value [setting: record, value: int] {
  ^reg.exe add $'HKLM\($setting.key)' /v $setting.name /t REG_DWORD /d $value /f
  if $env.LAST_EXIT_CODE != 0 { error make {msg: $"Failed to write ($setting.name)."} }
}
