# env.nu
#
# Installed by:
# version = "0.109.1"
#
# Previously, environment variables were typically configured in `env.nu`.
# In general, most configuration can and should be performed in `config.nu`
# or one of the autoload directories.
#
# This file is generated for backwards compatibility for now.
# It is loaded before config.nu and login.nu
#
# See https://www.nushell.sh/book/configuration.html
#
# Also see `help config env` for more options.
#
# You can remove these comments if you want or leave
# them for future reference.
use ../setup/dependencies.nu [install-required 'update dev']

def cache-completion [target: path, program: string, ...args: string] {
  let executable = which $program | where type == external | get -o 0.path
  if $executable == null {
    if $program == 'bob' {
      if ($target | path exists) { rm --force $target }
    } else {
      print --stderr $"Cannot find ($program) to generate ($target)"
    }
    return
  }
  let binary = $executable | path expand
  if ($target | path exists) {
    let cached = ls -D $target | first
    if $cached.size > 0b and $cached.modified >= (ls -D $binary | get 0.modified) { return }
  }
  let generated = run-external $executable ...$args | complete
  if $generated.exit_code != 0 or ($generated.stdout | is-empty) {
    print --stderr $"($program) completions unavailable: ($generated.stderr | str trim)"
    return
  }
  # Other shells can source the previous version during regeneration.
  let temporary = $"($target).(random uuid).tmp"
  $generated.stdout | save $temporary
  mv --force $temporary $target
}

$env.CARAPACE_BRIDGES = 'zsh,fish,bash,inshellisense' # optional
mkdir $"($nu.cache-dir)"
mkdir ($nu.config-path | path dirname | path join 'completions')
cache-completion ($nu.home-dir | path join '.zoxide.nu') zoxide init nushell
cache-completion ($nu.cache-dir | path join 'carapace.nu') carapace _carapace nushell
cache-completion ($nu.config-path | path dirname | path join 'completions/uv-completions.nu') uv generate-shell-completion nushell
cache-completion ($nu.cache-dir | path join 'bob-completions.nu') bob complete nushell
