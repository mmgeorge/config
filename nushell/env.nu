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
use dependencies.nu [install-required 'update dev']

zoxide init nushell | save -f ~/.zoxide.nu

$env.CARAPACE_BRIDGES = 'zsh,fish,bash,inshellisense' # optional
mkdir $"($nu.cache-dir)"
carapace _carapace nushell | save --force $"($nu.cache-dir)/carapace.nu"

mkdir ($nu.config-path | path dirname | path join 'completions')
uv generate-shell-completion nushell | save --force ($nu.config-path | path dirname | path join 'completions/uv-completions.nu')

let bob_completions = ($nu.cache-dir | path join 'bob-completions.nu')
if (which bob | is-not-empty) {
  let generated = (^bob complete nushell | complete)
  if $generated.exit_code == 0 {
    $generated.stdout | save --force $bob_completions
  } else {
    print --stderr $"Bob completions unavailable: ($generated.stderr | str trim)"
  }
} else if ($bob_completions | path exists) {
  rm $bob_completions
}
