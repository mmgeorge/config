export def get_git_branch [] {
  let branch_res = (do { git branch --show-current } | complete)
  if $branch_res.exit_code != 0 or ($branch_res.stdout | str trim | is-empty) {
    return ""
  }
  let branch_name = ($branch_res.stdout | str trim)

  let status_res = (do { git status --porcelain } | complete)
  let has_changes = ($status_res.stdout | str trim | is-empty | not $in)
  let indicator = if $has_changes { "*" } else { "" }

  $"(ansi { fg: "white" })\(($branch_name)($indicator)\)(ansi reset) "
}

export def create_left_prompt [] {
  let git_root_res = (do { git rev-parse --show-toplevel } | complete)
  let dir = if $git_root_res.exit_code == 0 {
    let root = ($git_root_res.stdout | str trim)
    let repo_name = ($root | path basename)
    let relative = ($env.PWD | path relative-to $root)
    if ($relative | str trim | is-empty) or $relative == "." {
      $repo_name
    } else {
      $repo_name | path join $relative
    }
  } else {
    $env.PWD
  }
  let git = (get_git_branch)

  $"(ansi white_bold)($dir)(ansi reset) ($git)\n"
}
