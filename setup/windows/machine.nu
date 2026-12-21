use ../dependencies.nu install-batch
use rust.nu [windows-target install-build-tools]

# Keep user configuration out of the elevated process.
def main [...tasks: string] {
  if not (is-admin) { error make {msg: 'Machine installation requires administrator approval.'} }
  let packages = $tasks | where {|id| $id not-in ['BuildTools' 'Nushell.Nushell'] }
  try {
    # The Nushell MSI does not declare a WinGet scope.
    if 'Nushell.Nushell' in $tasks { install-batch ['Nushell.Nushell'] }
    install-batch $packages --scope machine
  } catch {|failure|
    print --stderr $failure.msg
    exit 2
  }
  if 'BuildTools' in $tasks {
    try {
      install-build-tools (windows-target)
    } catch {|failure|
      print --stderr $failure.msg
      exit 3
    }
  }
}
