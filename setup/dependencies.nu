export const required = [
  { name: 'tree-sitter', winget: 'tree-sitter.tree-sitter-cli', brew: 'tree-sitter' }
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

export def install-required [--preview] {
  install-package-dependencies --preview=$preview
  install-tui-test --preview=$preview
  install-rust --preview=$preview
}

export def --env install-rust [--preview] {
  let cargo_bin = ($env.CARGO_HOME? | default ($nu.home-dir | path join '.cargo') | path join 'bin')
  if ($cargo_bin | path exists) {
    $env.PATH = ($env.PATH | prepend $cargo_bin | uniq)
  }

  let rust_dependency = [
    {name: 'cargo-nextest', crate: 'cargo-nextest'}
    {name: 'docs-mcp', crate: 'docs-mcp'}
    {name: 'ast-grep', crate: 'ast-grep'}
    {name: 'ast-grep-mcp-server', crate: 'ast-grep-mcp'}
  ]
  let missing = ($rust_dependency | where {|dependency| (which $dependency.name | is-empty) })
  if ($missing | is-empty) {
    print 'All Rust dependencies are installed.'
    return
  }

  if $preview {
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

def install-package-dependencies [--preview] {
  let missing = missing-cli-tools
  if ($missing | is-empty) {
    return
  }
  if $nu.os-info.name == 'windows' {
    install-winget $missing --preview=$preview | ignore
    return
  }
  for dependency in $missing { print ($dependency.name + ': missing (install)') }
  if $preview { return }
  ^brew install ...$missing.brew
  if $env.LAST_EXIT_CODE != 0 {
    error make {msg: 'Homebrew installation failed. Check the output and rerun setup.'}
  }
}

export def missing-cli-tools [] {
  let missing = $required | where {|dependency| (which $dependency.name | is-empty) }
  print $"CLI tools: (($required | length) - ($missing | length)) of ($required | length) on PATH"
  $missing
}

export def install-winget [missing: list<record>, --preview, --scope: string = ''] {
  let package = missing-winget $missing
  if $preview { return [] }
  install-batch $package --scope $scope
  $package
}

# Check registrations concurrently and finish detection before installing anything.
export def missing-winget [missing: list<record>] {
  if ($missing | is-empty) { return [] }
  print $"Checking ($missing | length) WinGet registrations…"
  let results = $missing | par-each --keep-order {|dependency|
    let installed = (^winget list --id $dependency.winget --exact --source winget --accept-source-agreements --disable-interactivity | complete)
    if $installed.exit_code == 0 { print ($dependency.name + ': installed (skip)') }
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
    print ($dependency.name + ': missing (install)')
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

export def install-tui-test [--preview] {
  if (which tui-test | is-not-empty) {
    print 'tui-test: installed (skip)'
    return
  }
  print 'tui-test: missing (install)'
  if $preview { return }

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
