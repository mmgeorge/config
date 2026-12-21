def prompt-host [message: string, fallback: string] {
  loop {
    let answer = (input $"($message) [($fallback)]: " | str trim | str lowercase)
    let hostname = if ($answer | is-empty) { $fallback } else { $answer }
    if $hostname =~ '^[a-z0-9]([a-z0-9.-]*[a-z0-9])?$' {
      return $hostname
    }
    print 'Enter a hostname without a URL scheme, port, or path.'
  }
}

def confirm [message: string] {
  loop {
    let answer = (input $"($message) [y/N]: " | str trim | str lowercase)
    if $answer in ['y' 'yes'] { return true }
    if $answer in ['' 'n' 'no'] { return false }
    print 'Enter yes or no.'
  }
}

def login-host [hostname: string] {
  let existing = (^gh auth status --active --hostname $hostname | complete)
  let protocol = (^gh config get git_protocol --host $hostname | complete)
  if $existing.exit_code == 0 and $protocol.exit_code == 0 and ($protocol.stdout | str trim) == 'ssh' {
    print ($hostname + ': authenticated, SSH protocol configured (skip)')
    return
  }
  print $"Authenticate to ($hostname) and complete the SSH key generation/upload prompts."
  ^gh auth login --hostname $hostname --git-protocol ssh --web
  if $env.LAST_EXIT_CODE != 0 {
    error make {msg: $"GitHub login failed for ($hostname). No token was saved for this login."}
  }
  let status = (^gh auth status --hostname $hostname | complete)
  if $status.exit_code != 0 {
    error make {msg: $"GitHub authentication verification failed for ($hostname)."}
  }
}

def persist-token [hostname: string, name: string, writer: path] {
  let existing = (^pwsh -NoProfile -NonInteractive -File $writer -Name $name -Check | complete)
  if $existing.exit_code != 0 {
    error make {msg: $"Could not check whether ($name) is set."}
  }
  if ($existing.stdout | str trim) == 'set' {
    print ($name + ': set (skip)')
    return
  }
  let result = (^gh auth token --hostname $hostname | complete)
  if $result.exit_code != 0 or ($result.stdout | str trim | is-empty) {
    error make {msg: $"Could not retrieve the credential for ($hostname). ($name) was preserved."}
  }
  let saved = ($result.stdout | str trim | ^pwsh -NoProfile -NonInteractive -File $writer -Name $name | complete)
  if $saved.exit_code != 0 {
    error make {msg: $"Could not persist ($name) for the Windows user."}
  }
  print $"Saved ($name) from ($hostname)."
}

export def setup-github [--preview, --interactive] {
  const token_writer = path self native/set-github-token.ps1
  hide-env --ignore-errors GH_TOKEN GITHUB_TOKEN GH_ENTERPRISE_TOKEN GITHUB_ENTERPRISE_TOKEN
  if not $interactive { $env.GH_PROMPT_DISABLED = '1' }
  let available = (which gh | is-not-empty)
  let authenticated = $available and ((^gh auth status --active --hostname github.com | complete).exit_code == 0)
  if not $authenticated and not $interactive {
    if not $available and not $preview {
      error make {msg: 'GitHub CLI is unavailable after installation. Reopen the terminal and rerun setup.'}
    }
    return {pending: 'GitHub sign-in pending. Run nu --no-config-file setup.nu github'}
  }
  if $preview {
    print 'GitHub login: authenticated (skip)'
    for name in ['GITHUB_PERSONAL_ACCESS_TOKEN' 'GH_ENTERPRISE_AGENT_TOKEN'] {
      let status = (^pwsh -NoProfile -NonInteractive -File $token_writer -Name $name -Check | complete)
      if $status.exit_code != 0 {
        error make {msg: $"Could not check whether ($name) is set."}
      }
      if ($status.stdout | str trim) == 'set' {
        print ($name + ': set (skip)')
      } else if $name == 'GH_ENTERPRISE_AGENT_TOKEN' {
        print ($name + ': missing (optional; existing login is preserved)')
      } else {
        print ($name + ': missing (configure)')
      }
    }
    return
  }
  if not ($token_writer | path exists) {
    error make {msg: $"Missing Windows token adapter: ($token_writer)"}
  }
  for command in ['gh' 'pwsh'] {
    if (which $command | is-empty) {
      error make {msg: $"Required command ($command) is missing. Install Git, GitHub CLI, and PowerShell, then reopen the terminal."}
    }
  }
  if $authenticated {
    print 'GitHub login: authenticated (skip)'
    persist-token 'github.com' 'GITHUB_PERSONAL_ACCESS_TOKEN' $token_writer
    return
  }
  for command in ['ssh' 'ssh-keygen'] {
    if (which $command | is-empty) {
      error make {msg: $"Required command ($command) is missing. Install Git, then reopen the terminal."}
    }
  }
  mut authenticated_host = []
  loop {
    let hostname = (prompt-host 'GitHub hostname' 'github.com')
    login-host $hostname
    if $hostname == 'github.com' {
      persist-token $hostname 'GITHUB_PERSONAL_ACCESS_TOKEN' $token_writer
    }
    $authenticated_host = ($authenticated_host | append $hostname | uniq)
    if not (confirm 'Add another GitHub host?') { break }
  }
  if (confirm 'Add GH_ENTERPRISE_AGENT_TOKEN?') {
    let hostname = (prompt-host 'Enterprise hostname' 'devtopia.esri.com')
    if $hostname not-in $authenticated_host { login-host $hostname }
    persist-token $hostname 'GH_ENTERPRISE_AGENT_TOKEN' $token_writer
  }
  print 'GitHub setup completed. Sign out of Windows and back in so applications inherit the saved tokens.'
}
