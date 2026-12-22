export const required = [
  { name: 'tree-sitter', winget: 'tree-sitter.tree-sitter-cli', brew: 'tree-sitter' }
  { name: 'lua-language-server', winget: 'LuaLS.lua-language-server', brew: 'lua-language-server' }
  { name: 'carapace', winget: 'rsteube.Carapace', brew: 'carapace' }
  { name: 'bat', winget: 'sharkdp.bat', brew: 'bat' }
  { name: 'btop', winget: 'aristocratos.btop4win', brew: 'btop' }
  { name: 'zoxide', winget: 'ajeetdsouza.zoxide', brew: 'zoxide' }
  { name: 'fzf', winget: 'junegunn.fzf', brew: 'fzf' }
  { name: 'rg', winget: 'BurntSushi.ripgrep.MSVC', brew: 'ripgrep' }
  { name: 'uv', winget: 'astral-sh.uv', brew: 'uv' }
  { name: 'go', winget: 'GoLang.Go', brew: 'go' }
  { name: 'pnpm', winget: 'pnpm.pnpm', brew: 'pnpm' }
  { name: 'delta', winget: 'dandavison.delta', brew: 'git-delta' }
  { name: 'jj', winget: 'jj-vcs.jj', brew: 'jj' }
  { name: 'jjui', winget: 'IbrahimDursun.jjui', brew: 'jjui' }
  { name: 'jq', winget: 'jqlang.jq', brew: 'jq' }
  { name: 'git-lfs', winget: 'GitHub.GitLFS', brew: 'git-lfs' }
  { name: 'sem', winget: 'AtaraxyLabs.sem', brew: 'sem-cli' }
]

const rust_tools = [
  {name: 'cargo-nextest', crate: 'cargo-nextest'}
  {name: 'docs-mcp', crate: 'docs-mcp'}
  {name: 'ast-grep', crate: 'ast-grep'}
  {name: 'ast-grep-mcp-server', crate: 'ast-grep-mcp'}
]

# Install missing command-line tools, tui-test, and Rust tools.
#
# Use WinGet on Windows or Homebrew on macOS for CLI packages.
# Missing Rust tools require a working Rust and Cargo installation.
# Run setup.nu for Windows desktop apps and machine settings.
export def install-tools [
  --dry-run  # Show installed counts and missing tools by group without installing anything.
] {
  if $dry_run {
    show-tool-plan
    return
  }
  install-package-dependencies
  install-tui-test
  install-rust
}

def show-tool-plan [] {
  print 'Dependency dry run · No changes'
  let windows = $nu.os-info.name == 'windows'
  let label = if $windows { 'CLI tools (WinGet)' } else { 'CLI tools (Homebrew)' }
  let candidates = missing-commands $required
  let packages = if $windows {
    let ids = unregistered-packages $candidates --quiet
    $candidates | where {|tool| $tool.winget in $ids }
  } else { $candidates }
  let standalone = if (which tui-test | is-empty) { [tui-test] } else { [] }
  let groups = [
    {label: $label, total: ($required | length), missing: ($packages | each {|tool| $tool.name })}
    {label: 'Standalone tools', total: 1, missing: $standalone}
    {label: 'Rust tools (Cargo)', total: ($rust_tools | length), missing: (missing-rust-tools | each {|tool| $tool.name })}
  ]
  let missing = $groups | each {|group| $group.missing | length } | math sum
  print-tool-groups $groups $missing
  if $missing == 0 {
    print 'All dependencies installed.'
    return
  }
  let installed = ($groups.total | math sum) - $missing
  let noun = if $missing == 1 { 'tool' } else { 'tools' }
  print $"($missing) ($noun) to install · ($installed) already installed"
}

def print-tool-groups [groups: table, missing: int] {
  let width = $groups.label | str length | math max
  let muted = ansi {fg: '#888888'}
  print ''
  for group in $groups {
    let installed = $group.total - ($group.missing | length)
    let count = $"($muted)· ($installed)/($group.total) installed(ansi reset)"
    if $missing == 0 {
      print $"(ansi green)✓ ($group.label | fill -a left -w $width)(ansi reset) ($count)"
      continue
    }
    print $"($group.label) ($count)"
    if ($group.missing | is-empty) {
      print $"  (ansi green)✓ All installed(ansi reset)"
    }
    for name in $group.missing { print $"  (ansi yellow)+ ($name)(ansi reset)" }
    print ''
  }
  if $missing == 0 { print '' }
}

export def --env install-rust [--dry-run] {
  let missing = missing-rust-tools
  if ($missing | is-empty) {
    print 'All Rust dependencies are installed.'
    return
  }

  if $dry_run {
    for dependency in $missing { print ($dependency.name + ': missing (install)') }
    return
  }

  if ((which cargo | is-empty) or (which rustc | is-empty)) {
    error make {msg: 'Install Rust and Cargo before running install-rust.'}
  }
  let cargo_status = (^cargo --version | complete)
  let rust_status = (^rustc --version | complete)
  if ($cargo_status.exit_code != 0 or $rust_status.exit_code != 0) {
    error make {msg: 'Rust and Cargo must have a working toolchain before running install-rust.'}
  }

  for dependency in $missing {
    print $'Installing ($dependency.name)...'
    ^cargo install $dependency.crate --locked
    if $env.LAST_EXIT_CODE != 0 {
      error make {msg: $'Failed to install ($dependency.name).'}
    }
  }
}

def --env missing-rust-tools [] {
  let cargo_bin = ($env.CARGO_HOME? | default ($nu.home-dir | path join '.cargo') | path join 'bin')
  if ($cargo_bin | path exists) {
    $env.PATH = ($env.PATH | prepend $cargo_bin | uniq)
  }
  missing-commands $rust_tools
}

def install-package-dependencies [] {
  let missing = missing-cli-tools
  if ($missing | is-empty) {
    return
  }
  if $nu.os-info.name == 'windows' {
    install-winget $missing | ignore
    return
  }
  for dependency in $missing { print ($dependency.name + ': missing (install)') }
  ^brew install ...$missing.brew
  if $env.LAST_EXIT_CODE != 0 {
    error make {msg: 'Homebrew installation failed. Check the output and rerun setup.'}
  }
}

export def missing-cli-tools [] {
  let missing = missing-commands $required
  print $"CLI tools: (($required | length) - ($missing | length)) of ($required | length) on PATH"
  $missing
}

def missing-commands [tools: table] {
  $tools | where {|tool|
    # Forge needs the standalone executable even when Mason supplies a .cmd wrapper.
    let command = if $nu.os-info.name == 'windows' and $tool.name == 'lua-language-server' {
      'lua-language-server.exe'
    } else {
      $tool.name
    }
    which $command | is-empty
  }
}

export def install-winget [missing: list<record>, --dry-run, --scope: string = ''] {
  let package = missing-winget $missing
  if $dry_run { return [] }
  install-batch $package --scope $scope
  $package
}

export def missing-winget [missing: list<record>] {
  if ($missing | is-empty) { return [] }
  print $"Checking ($missing | length) WinGet registrations…"
  unregistered-packages $missing
}

# Check registrations concurrently and finish detection before installing anything.
def unregistered-packages [missing: list<record>, --quiet] {
  let results = $missing | par-each --keep-order {|dependency|
    let installed = (^winget list --id $dependency.winget --exact --source winget --accept-source-agreements --disable-interactivity | complete)
    if not $quiet and $installed.exit_code == 0 { print ($dependency.name + ': installed (skip)') }
    {dependency: $dependency, result: $installed}
  }
  mut package = []
  for item in $results {
    let dependency = $item.dependency
    let installed = $item.result
    if $installed.exit_code == 0 { continue }
    if $installed.exit_code not-in [-1978335212 2316632084] {
      error make {msg: $'Cannot check ($dependency.name): ($installed.stdout)($installed.stderr)'}
    }
    $package = ($package | append $dependency.winget)
    if not $quiet { print ($dependency.name + ': missing (install)') }
  }
  $package
}

export def install-batch [package: list<string>, --scope: string = ''] {
  if ($package | is-empty) { return }
  let options = if $scope == '' { [] } else { ['--scope' $scope] }
  print $"Installing ($package | length) packages with WinGet…"
  ^winget install ...$package ...$options --exact --source winget --silent --no-upgrade --accept-source-agreements --accept-package-agreements --disable-interactivity | print
  if $env.LAST_EXIT_CODE != 0 {
    error make {msg: 'WinGet installation failed. Check the output and rerun setup.'}
  }
}

export def install-tui-test [--dry-run] {
  if (which tui-test | is-not-empty) {
    print 'tui-test: installed (skip)'
    return
  }
  print 'tui-test: missing (install)'
  if $dry_run { return }

  if $nu.os-info.name == 'windows' {
    ^pwsh -NoProfile -NonInteractive -Command 'Invoke-RestMethod -Uri https://tui-test.dev/install.ps1 -ErrorAction Stop | Invoke-Expression -ErrorAction Stop'
  } else {
    ^brew tap microsoft/tui-test https://github.com/microsoft/tui-test
    if $env.LAST_EXIT_CODE != 0 {
      error make {msg: 'Could not add the microsoft/tui-test Homebrew tap.'}
    }
    ^brew install tui-test
  }
  if $env.LAST_EXIT_CODE != 0 {
    error make {msg: 'tui-test installation failed. Check the installer output and rerun setup.'}
  }
}

export def 'update dev' [] {
  if $nu.os-info.name == 'windows' {
    ^winget upgrade ...$required.winget --accept-source-agreements --accept-package-agreements -h
  } else {
    ^brew update
    if $env.LAST_EXIT_CODE != 0 {
      error make {msg: 'Homebrew update failed.'}
    }
    ^brew upgrade ...$required.brew
  }
}
