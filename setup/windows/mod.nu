use ../dependencies.nu [missing-winget install-batch missing-cli-tools install-tui-test install-rust]
use ../kanata/mod.nu setup-kanata
use github.nu setup-github
use rust.nu [windows-target has-build-tools install-windows-rust]
use fonts.nu install-fonts
use powertoys.nu setup-powertoys
use native.nu [windows-info set-user-variable]
use machine_settings.nu pending-machine-settings

const root = path self ../..

export def setup-windows [--dry-run, --desktop, --apply-powertoys-config] {
  let started = date now
  let mode = if $dry_run { 'Dry run' } else { 'Setup' }
  print $"\n($mode) · Windows\n[1/3] Applications and machine prerequisites"
  let packages = missing-windows-apps
  let target = windows-target
  install-prerequisites $packages $target --dry-run=$dry_run
  print $"\n[2/3] Rust toolchain · (elapsed $started) elapsed"
  install-windows-rust $target --dry-run=$dry_run
  print $"\n[3/3] Tools and settings · parallel · (elapsed $started) elapsed"
  let jobs = [
    {name: 'Cargo tools', run: {|| install-rust --dry-run=$dry_run }}
    {name: 'Fonts', run: {|| install-fonts --dry-run=$dry_run }}
    {name: 'User paths', run: {|| configure-paths --dry-run=$dry_run }}
    {name: 'tui-test', run: {|| install-tui-test --dry-run=$dry_run }}
    {name: 'GitHub', run: {|| setup-github --dry-run=$dry_run }}
    {name: 'Windows utilities', run: {||
      setup-powertoys --dry-run=$dry_run --apply-config=$apply_powertoys_config
      if $desktop {
        print 'Kanata: skipped (desktop mode)'
      } else {
        setup-kanata --dry-run=$dry_run
      }
    }}
  ]
  let results = $jobs | par-each --keep-order {|task| run-step $task }
  report-results $results $mode $started
}

def run-step [task: record] {
  let started = date now
  print $"  →  ($task.name)"
  try {
    let result = do $task.run | default {}
    let pending = if $result != null { $result.pending? }
    let status = if $pending == null { '✓' } else { '…' }
    print $"  ($status)  ($task.name) · (elapsed $started)"
    {name: $task.name, failed: false, pending: $pending}
  } catch {|failure|
    print --stderr $"  ✗  ($task.name) · (elapsed $started) · ($failure.msg)"
    {name: $task.name, failed: true, pending: null}
  }
}

def report-results [results: list<record>, mode: string, started: datetime] {
  let failures = $results | where failed == true
  let pending = $results | get pending | compact
  let status = if ($failures | is-not-empty) { 'failed' } else if ($pending | is-not-empty) { 'needs attention' } else { 'complete' }
  print $"\n($mode) ($status) · (elapsed $started) · ($failures | length) failed · ($pending | length) pending"
  for message in $pending { print $"  ($message)" }
  if ($failures | is-not-empty) {
    error make {msg: $"Failed steps: ($failures.name | str join ', '). Resolve the errors above and rerun setup."}
  }
}

def elapsed [started: datetime] {
  let seconds = (((date now) - $started) | into int) / 1_000_000_000 | math round --precision 1
  $"($seconds)s"
}

def missing-windows-apps [] {
  if (which pwsh | is-empty) or (which winget.exe | is-empty) {
    error make {msg: 'Install PowerShell 7 and WinGet before running Windows setup.'}
  }
  const manifest = path self packages.json
  let packages = open $manifest
  let missing = $packages | each {|package|
    let command = $package.Command?
    if $command != null and (which $command | is-not-empty) {
      print $"($package.Name): installed \(skip)"
      return null
    }
    if $package.Id == 'OpenJS.NodeJS.LTS' and (which node.exe | is-not-empty) {
      let release = (^node.exe -p 'Boolean(process.release.lts)' | complete)
      if $release.exit_code != 0 or ($release.stdout | str trim) != 'true' {
        error make {msg: 'Existing Node.js is not a working LTS release. Resolve it before rerunning setup.'}
      }
      print 'Node.js LTS: installed (skip)'
      return null
    }
    {name: $package.Name, winget: $package.Id}
  }
  let packages = $missing | append (missing-cli-tools)
  missing-winget $packages
}

def --env install-prerequisites [packages: list<string>, target: record, --dry-run] {
  const machine_ids = [Nushell.Nushell OpenJS.NodeJS.LTS Valve.Steam DigitalScholar.Zotero wez.wezterm.nightly Neovim.Neovim GoLang.Go]
  let machine = $packages | where {|id| $id in $machine_ids }
  let user = $packages | where {|id| $id not-in $machine_ids }
  let installs = if not (has-build-tools $target) {
    $machine | append 'BuildTools'
  } else {
    print 'MSVC and Windows SDK: installed (skip)'
    $machine
  }
  let tasks = $installs | append (pending-machine-settings)
  if ($tasks | is-not-empty) {
    print $"Administrator tasks: ($tasks | str join ', ')"
    if not $dry_run { install-machine $tasks }
  }
  if $dry_run { return }
  if 'DevDriveAntivirus' in $tasks {
    print 'Dev Drive antivirus: restart Windows to detach filters from mounted Dev Drives.'
  }
  install-batch $user --scope user
  refresh-windows-path
}

def install-machine [tasks: list<string>] {
  const worker = path self machine.nu
  const launcher = path self native/elevate.ps1
  let executable = $nu.current-exe
  let code = if (is-admin) {
    ^$executable --no-config-file $worker ...$tasks
    $env.LAST_EXIT_CODE
  } else {
    print 'Approve the Windows administrator prompt to run the administrator tasks.'
    ^pwsh -NoProfile -NonInteractive -File $launcher $executable $worker ...$tasks | print -n
    $env.LAST_EXIT_CODE
  }
  match $code {
    0 => { print '✓  Administrator tasks completed' }
    2 => { error make {msg: 'Machine package installation failed. Check WinGet logs and rerun setup.'} }
    3 => { error make {msg: 'MSVC or Windows SDK setup failed. Check Visual Studio Installer and rerun setup.'} }
    4 => { error make {msg: 'Machine settings failed. Rerun setup from an elevated terminal to see the error.'} }
    1223 => { error make {msg: 'Administrator approval cancelled. Rerun setup to run the administrator tasks.'} }
    _ => { error make {msg: $"Machine setup failed with exit code ($code)."} }
  }
}

def configure-paths [--dry-run] {
  let current = windows-info
  let development = [$current.DEV_HOME $env.DEV_HOME? ($root | path dirname | path join code)]
    | where {|value| $value != null and ($value | str trim | is-not-empty) }
    | first
  let paths = {
    XDG_CONFIG_HOME: $root
    DEV_HOME: $development
    WEZTERM_CONFIG_FILE: ($root | path join wezterm wezterm.lua)
  }
  for setting in ($paths | transpose name value) {
    if ($current | get $setting.name) == $setting.value {
      print $"($setting.name): configured (skip)"
    } else {
      print $"($setting.name): ($setting.value) (configure)"
      if not $dry_run { set-user-variable $setting.name $setting.value }
    }
  }
  if ($development | path type) != 'dir' {
    print $"Development directory: ($development) (create)"
    if not $dry_run { mkdir $development }
  }
}

# WinGet updates the registered paths without changing the running shell.
def --env refresh-windows-path [] {
  let paths = (windows-info).paths
  $env.PATH = ($paths | compact | each {|line| $line | split row ';' } | flatten | append $env.PATH | uniq)
  for command in [nu pwsh node] {
    if (which $command | is-empty) {
      error make {msg: $"($command) is unavailable after installation. Open a new terminal and rerun setup."}
    }
  }
}
