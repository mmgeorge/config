use native.nu windows-info

export def windows-target [] {
  let windows = windows-info
  let target = match $windows.architecture {
    'X64' => {host: 'x86_64', sdk: 'x64', compiler: 'x86.x64'}
    'Arm64' => {host: 'aarch64', sdk: 'arm64', compiler: 'ARM64'}
    _ => { error make {msg: $"Unsupported Windows architecture: ($windows.architecture)"} }
  }
  let component = $"Microsoft.VisualStudio.Component.VC.Tools.($target.compiler)"
  $target | merge {component: $component, program_files: $windows.program_files}
}

# Prepare the user's Rust toolchain after machine prerequisites are ready.
export def --env install-windows-rust [target: record, --preview] {
  let cargo_bin = ($env.CARGO_HOME? | default ($nu.home-dir | path join .cargo) | path join bin)
  $env.PATH = ($env.PATH | prepend $cargo_bin | uniq)
  let host = $"($target.host)-pc-windows-msvc"
  if (which rustup.exe | is-empty) {
    if (which rustc.exe | is-not-empty) {
      error make {msg: 'Rust exists without rustup. Resolve the existing installation before rerunning setup.'}
    }
    print 'Rust: missing (install stable MSVC)'
    if $preview { return }
    install-package Rustlang.Rustup --no-upgrade --override $"-y --default-host ($host) --default-toolchain stable --profile default"
  }
  configure-toolchain $host --preview=$preview
}

export def install-build-tools [target: record] {
  let options = $"--wait --quiet --norestart --add ($target.component) --add Microsoft.VisualStudio.Component.VC.Tools.x86.x64 --add Microsoft.VisualStudio.Component.Windows11SDK.26100 --addProductLang En-us"
  install-package Microsoft.VisualStudio.2022.BuildTools --force --override $options
  if not (has-build-tools $target) {
    error make {msg: 'MSVC C++ tools or Windows SDK remain unavailable. Check Visual Studio Installer and rerun setup.'}
  }
}

export def has-build-tools [target: record] {
  let locator = $target.program_files | path join 'Microsoft Visual Studio' Installer vswhere.exe
  let libraries = $target.program_files | path join 'Windows Kits' '10' Lib
  if not ($locator | path exists) or not ($libraries | path exists) { return false }
  let found = ^$locator -latest -products '*' -requires $target.component -property installationPath | complete
  if $found.exit_code != 0 { error make {msg: $"Visual Studio detection failed: ($found.stderr)"} }
  if ($found.stdout | str trim | is-empty) { return false }
  ls $libraries | where type == dir | any {|entry|
    ($entry.name | path join um $target.sdk kernel32.lib | path exists) and ($entry.name | path join ucrt $target.sdk ucrt.lib | path exists)
  }
}

def --wrapped install-package [id: string, ...options: string] {
  ^winget.exe install --id $id --exact --source winget --silent --accept-source-agreements --accept-package-agreements --disable-interactivity ...$options
  if $env.LAST_EXIT_CODE != 0 {
    error make {msg: $"($id) installation failed or requires a restart. Exit code ($env.LAST_EXIT_CODE)."}
  }
}

def configure-toolchain [host: string, --preview] {
  if (which rustup.exe | is-empty) {
    error make {msg: 'Rustup is unavailable after installation. Open a new terminal and rerun setup.'}
  }
  let toolchain = ^rustup default | complete
  if $toolchain.exit_code != 0 {
    print 'Rust default toolchain: missing (configure stable MSVC)'
    if $preview { return }
    ^rustup default $"stable-($host)"
    if $env.LAST_EXIT_CODE != 0 { error make {msg: 'Rust stable MSVC toolchain setup failed.'} }
  } else {
    print 'Rust: installed (skip)'
  }
  if $preview { return }
  ^rustc --version
  if $env.LAST_EXIT_CODE != 0 { error make {msg: 'Rust compiler verification failed.'} }
  ^cargo --version
  if $env.LAST_EXIT_CODE != 0 { error make {msg: 'Cargo verification failed.'} }
}
