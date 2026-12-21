use nushell/dependencies.nu [install-required install-winget]

const root = path self | path dirname

# Set up this checkout on Windows or macOS.
def main [
  --preview                 # Show planned changes without installing or configuring anything.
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
  if $preview { print 'Preview (no changes)' }
  let dry_run = if $preview { ['-DryRun'] } else { [] }
  if $windows {
    install-windows-apps --preview=$preview
    windows-step 'setup-rust.ps1' ...$dry_run
  }

  install-required --preview=$preview

  if $windows {
    let flags = if $preview { ['--preview'] } else { [] }
    ^$nu.current-exe --no-config-file nushell/setup-github.nu --token-writer os/windows/set-github-token.ps1 ...$flags
    if $env.LAST_EXIT_CODE != 0 { error make {msg: 'GitHub setup failed.'} }
    windows-step 'setup-environment.ps1' ...$dry_run
    windows-step 'setup-fonts.ps1' ...$dry_run
    let restore = if $apply_powertoys_config { ['-ApplyConfig'] } else { [] }
    windows-step 'setup-powertoys.ps1' ...$dry_run ...$restore
    if $desktop {
      print 'Kanata: skipped (desktop mode)'
    } else {
      ^$nu.current-exe --no-config-file kanata/setup-kanata.nu ...$flags
      if $env.LAST_EXIT_CODE != 0 { error make {msg: 'Kanata setup failed.'} }
    }
  }
  if not $preview { print 'Setup completed.' }
}

def --env install-windows-apps [--preview] {
  if (which pwsh | is-empty) or (which winget.exe | is-empty) {
    error make {msg: 'Install PowerShell 7 and WinGet before running Windows setup.'}
  }
  let packages = open os/windows/packages.json
  let missing = $packages | each {|package|
    let command = $package.Command?
    if $command != null and (which $command | is-not-empty) {
      print $'($package.Name): installed (skip)'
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
  install-winget $missing --preview=$preview
  if not $preview { refresh-windows-path }
}

# WinGet updates the registered paths without changing the running shell.
def --env refresh-windows-path [] {
  let paths = (^pwsh -NoProfile -NonInteractive -Command '[Environment]::GetEnvironmentVariable("Path","Machine"); [Environment]::GetEnvironmentVariable("Path","User")' | complete)
  if $paths.exit_code != 0 { error make {msg: $paths.stderr} }
  $env.PATH = ($paths.stdout | lines | each {|line| $line | split row ';' } | flatten | append $env.PATH | uniq)
  for command in [nu pwsh node] {
    if (which $command | is-empty) {
      error make {msg: $"($command) is unavailable after installation. Open a new terminal and rerun setup."}
    }
  }
}

def windows-step [script: string, ...arguments: string] {
  let path = $root | path join os windows $script
  ^pwsh -NoProfile -NonInteractive -File $path ...$arguments
  if $env.LAST_EXIT_CODE != 0 { error make {msg: $"($script) failed with exit code ($env.LAST_EXIT_CODE)."} }
}
