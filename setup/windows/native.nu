const adapter = path self native/environment.ps1

# Read registered Windows paths independently of the current shell's environment.
export def windows-info [] {
  if $nu.os-info.name != 'windows' { error make {msg: 'This command requires Windows.'} }
  let result = ^pwsh -NoProfile -NonInteractive -File $adapter | complete
  if $result.exit_code != 0 { error make {msg: $result.stderr} }
  $result.stdout | from json
}

export def set-user-variable [name: string, value: string] {
  ^pwsh -NoProfile -NonInteractive -File $adapter -Name $name -Value $value
  if $env.LAST_EXIT_CODE != 0 { error make {msg: $"Failed to save ($name)."} }
}
