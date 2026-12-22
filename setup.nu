use setup/dependencies.nu install-tools
use setup/windows/mod.nu setup-windows
use setup/windows/github.nu setup-github
use setup/kanata/mod.nu setup-kanata

const root = path self | path dirname

# Set up this checkout on Windows or macOS.
def main [
  --dry-run                 # Show planned changes without installing or configuring anything.
  --desktop                 # Windows only. Skip Kanata installation and startup.
  --apply-powertoys-config  # Windows only. Replace differing PowerToys settings after backup.
] {
  cd $root
  let windows = $nu.os-info.name == 'windows'
  if $nu.os-info.name not-in ['windows' 'macos'] {
    error make {msg: 'Setup supports Windows and macOS.'}
  }
  if not $windows and ($desktop or $apply_powertoys_config) {
    error make {msg: '--desktop and --apply-powertoys-config require Windows.'}
  }
  if $windows {
    if $dry_run { print 'Dry run (no changes)' }
    setup-windows --dry-run=$dry_run --desktop=$desktop --apply-powertoys-config=$apply_powertoys_config
    return
  }
  install-tools --dry-run=$dry_run
  if not $dry_run { print 'Setup completed.' }
}

# Sign in to GitHub interactively and configure Windows credentials.
def 'main github' [] {
  if $nu.os-info.name != 'windows' { error make {msg: 'GitHub setup requires Windows.'} }
  setup-github --interactive
}

# Install Kanata independently or validate a keyboard profile without changing startup.
def 'main kanata' [
  --executable: path  # Use an existing Kanata executable.
  --config: path      # Load only this profile instead of layer.kbd and default.kbd.
  --check             # Validate without installing or registering startup.
  --dry-run           # Show planned Windows installation, sign-in task and optional desktop shortcut.
  --desktop           # Also create a Windows desktop shortcut.
] {
  setup-kanata --paths {executable: $executable, config: $config} --check=$check --dry-run=$dry_run --desktop=$desktop
}
