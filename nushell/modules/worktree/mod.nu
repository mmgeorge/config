use worktree-open.nu

def --wrapped git-output [...arguments: string] {
  let result = (^git ...$arguments | complete)
  if $result.exit_code != 0 { error make {msg: ($result.stderr | str trim)} }
  $result.stdout | str trim --right
}

def head-branch [directory: string] {
  let result = (^git --git-dir $directory symbolic-ref --quiet HEAD | complete)
  if $result.exit_code == 1 { return null } # Detached HEAD
  if $result.exit_code != 0 { error make {msg: ($result.stderr | str trim)} }
  $result.stdout | str trim
}

def keep-reason [directory: string, worktree: string] {
  for marker in [locked index.lock MERGE_HEAD CHERRY_PICK_HEAD REVERT_HEAD BISECT_START rebase-apply rebase-merge sequencer] {
    if ($directory | path join $marker | path exists) { return $"found ($marker)" }
  }

  if ($worktree | path exists) {
    if (git-output -C $worktree rev-parse --absolute-git-dir | path expand) != $directory {
      return "directory no longer matches the registration"
    }
  } else if not ($directory | path join index | path exists) {
    return "no index to verify"
  }
  null
}

def changes-at-risk [directory: string, worktree: string, tip: string] {
  if not ($worktree | path exists) {
    # rm removes the checkout, but Git still holds its index in the registration.
    return (git-output --git-dir $directory --work-tree . diff --cached --name-only --no-ext-diff $tip -- | lines)
  }
  let result = (^git --no-optional-locks -C $worktree status --porcelain=v1 -z --untracked-files=all --ignored=no --ignore-submodules=none | complete)
  if $result.exit_code != 0 { error make {msg: ($result.stderr | str trim)} }
  let output = if ($result.stdout | describe) == "binary" { $result.stdout | decode utf-8 } else { $result.stdout }
  mut files = []
  mut skip_source = false
  for entry in ($output | split row (char nul) | compact --empty) {
    # In porcelain -z, a rename or copy lists its destination before its source.
    if $skip_source {
      $skip_source = false
      continue
    }
    let status = ($entry | str substring 0..<2)
    $skip_source = ($status =~ '[RC]')
    let priority = if $status == '??' { 2 } else if ($status | str starts-with ' ') { 1 } else { 0 }
    let path = ($entry | str substring 3..)
    $files = ($files | append {priority: $priority, path: $path})
  }
  $files | sort-by priority path | each {|file| $file.path } | uniq | each {|path|
    if $path =~ '[\x00-\x1f\x7f]' { $path | to json --raw } else { $path }
  }
}

def uncommitted-files [count: int] {
  if $count == 1 { "1 uncommitted file" } else { $"($count) uncommitted files" }
}

def checkout-path [directory: string] {
  # Git backlinks may be absolute or relative to this particular registration.
  let link = (open --raw ($directory | path join gitdir) | str trim --right)
  if ($link | path basename) != '.git' { error make {msg: $"Invalid gitdir in ($directory)"} }
  $directory | path join $link | path dirname | path expand
}

def display-path [worktree: string, project: string] {
  let base = ($project | path split)
  let parts = ($worktree | path split)
  if ($parts | first ($base | length)) == $base {
    $parts | skip ($base | length) | str join '/'
  } else { $worktree }
}

def matches-prefix [prefixes: list<string>, branch: string, worktree: string, relative: string] {
  let leaf = ($worktree | path basename)
  let name = if $relative == $worktree { $leaf } else { $relative }
  $prefixes | any {|prefix|
    [$branch $name $leaf] | any {|value| $value | str starts-with --ignore-case $prefix }
  }
}

def removal-candidates [merged_only: bool, prefixes: list<string>, invert: bool, exact_path?: string] {
  let current = (git-output rev-parse --absolute-git-dir | path expand)
  let common = (git-output rev-parse --path-format=absolute --git-common-dir | path expand)
  let primary_branch = (head-branch $common)
  let filter = if $merged_only { ['--merged=HEAD'] } else { [] }
  let branches = (git-output for-each-ref ...$filter '--format=%(objectname) %(refname)' refs/heads | lines | parse "{tip} {ref}")
  let registrations = ($common | path join worktrees)
  mut candidates = []

  if ($registrations | path exists) {
    for directory in (ls -a $registrations | where type == dir | get name) {
      if $directory == $current { continue }
      let ref = (head-branch $directory)
      if $ref == null or $ref == $primary_branch { continue }
      let match = ($branches | where ref == $ref)
      if ($match | is-empty) { continue }
      let tip = $match.0.tip
      let branch = ($ref | str replace 'refs/heads/' '')
      let worktree = (checkout-path $directory)
      if $exact_path != null and $worktree != $exact_path { continue }
      let relative = (display-path $worktree ($common | path dirname))
      if ($prefixes | is-not-empty) and ((matches-prefix $prefixes $branch $worktree $relative) == $invert) {
        continue
      }
      if (keep-reason $directory $worktree) != null { continue }
      $candidates = ($candidates | append {directory: $directory, worktree: $worktree, relative: $relative, ref: $ref, branch: $branch, tip: $tip})
    }
  }
  $candidates
}

def pick-worktree [candidates: list, execute: bool] {
  let choices = ($candidates | enumerate | each {|row|
    let item = $row.item
    let label = if $item.relative == $item.branch { $item.relative } else { $"($item.relative)  [($item.branch)]" }
    $"($row.index)(char tab)($label)"
  } | str join (char nul))
  let action = if $execute { "Enter: remove" } else { "Enter: preview" }
  let result = ($choices | ^fzf --read0 --print0 --no-multi --delimiter (char tab) --with-nth '2..' --preview="" --height 40% --layout=reverse --border --prompt 'Worktree > ' --header $"($action) · Esc: cancel" | complete)
  if $result.exit_code in [1 130] { return null }
  if $result.exit_code != 0 { error make {msg: $"fzf: ($result.stderr | str trim)"} }
  let index = ($result.stdout | split row (char tab) | first | into int)
  $candidates | get $index
}

def report-header [command: string, summary: string] {
  print $"($command) · dry run\n($summary)\n"
}

def report-apply [invocation: string] {
  print $"\nApply: ($invocation) --execute"
}

def committed-changes-at-risk [tip: string] {
  let base = (^git merge-base --all HEAD $tip | complete)
  if $base.exit_code == 1 { return true }
  if $base.exit_code != 0 { error make {msg: ($base.stderr | str trim)} }
  let bases = ($base.stdout | lines)
  if ($bases | length) != 1 { return true }

  # A squash can preserve every changed path without preserving the branch's commit IDs.
  # Include both sides of renames and use Git's quoted names consistently in both lists.
  let changed = (git-output diff --no-renames --name-only $bases.0 $tip -- | lines)
  if ($changed | is-empty) { return false }
  git-output diff --no-renames --name-only HEAD $tip -- | lines | any {|path| $path in $changed }
}

def run-removal [selected: list, execute: bool, merged_only: bool, invocation: string] {
  let command = if $merged_only { "worktree prune" } else { "worktree remove" }
  let candidates = ($selected | each {|item|
    let loss = (changes-at-risk $item.directory $item.worktree $item.tip)
    if not $merged_only or ($loss | is-empty) { $item | insert loss $loss }
  })
  let total = ($candidates | length)
  if $total == 0 {
    print $"($command): nothing to remove."
    return
  }
  if not $execute {
    let items = if $total == 1 { "1 worktree and its local branch" } else { $"($total) worktrees and their local branches" }
    let summary = if $merged_only {
      $"Remove ($items) · merged into (git-output rev-parse --abbrev-ref HEAD)"
    } else { $"Remove ($items)" }
    let merged_refs = if $merged_only { [] } else {
      git-output for-each-ref --merged=HEAD '--format=%(refname)' refs/heads | lines
    }
    report-header $command $summary
    for candidate in $candidates {
      print $"  ($candidate.branch)"
      if $candidate.relative != $candidate.branch { print $"    path: ($candidate.relative)" }
      if not $merged_only and ($candidate.ref not-in $merged_refs) and (committed-changes-at-risk $candidate.tip) {
        print "    ! Cannot confirm all committed changes are in HEAD."
      }
      if ($candidate.loss | is-not-empty) {
        let count = ($candidate.loss | length)
        print $"    ! Would discard (uncommitted-files $count)"
        for path in ($candidate.loss | first 4) {
          print $"      ($path)"
        }
        if $count > 4 { print $"      ...and ($count - 4) more" }
      }
    }
    report-apply $invocation
    return
  }
  for row in ($candidates | enumerate) {
    let item = $row.item
    let progress = $"[($row.index + 1)/($total)]"
    if (head-branch $item.directory) != $item.ref or (checkout-path $item.directory) != $item.worktree or (git-output rev-parse --verify $item.ref) != $item.tip {
      error make {msg: $"Worktree changed since inspection: ($item.worktree)"}
    }
    let reason = (keep-reason $item.directory $item.worktree)
    if $reason != null { error make {msg: $"Stopped before removing ($item.worktree): ($reason)"} }
    let loss = (changes-at-risk $item.directory $item.worktree $item.tip)
    if ($loss | is-not-empty) {
      let summary = (uncommitted-files ($loss | length))
      if $merged_only { error make {msg: $"Stopped before removing ($item.worktree): found ($summary)."} }
      print --stderr $"WARNING: removing ($item.worktree) will discard ($summary)."
    }
    let force = if $merged_only { [] } else { ['--force'] }
    let start = (date now)
    print --stderr $"($progress) Removing ($item.branch)…"
    git-output worktree remove ...$force -- $item.worktree | ignore
    if (git-output rev-parse --verify $item.ref) != $item.tip {
      error make {msg: $"Removed ($item.worktree) but kept ($item.branch): its tip moved"}
    }
    # Prefix removal permits unmerged tips. Prune uses HEAD, not Git's upstream-based -d check.
    git-output branch -D -- $item.branch | ignore
    let elapsed = ((date now) - $start)
    print $"($progress) Removed ($item.branch) \(($elapsed)\)"
  }
}

# Manage Git worktrees. Alias: wt.
#
#   worktree open <root>   Pick a local checkout and switch to Neovim.
#   worktree init <url>    Clone a bare repo and create its first checkout.
#   worktree remove        Pick a worktree to remove, or select by branch or directory.
#   worktree prune         Select clean worktrees with branches merged into HEAD.
#
# Remove and prune preview by default. Add --execute to remove the selected
# worktrees and their local branches. Run any subcommand with --help for examples.
@example "Pick a worktree and preview its removal" 'worktree remove'
export def worktree [] { help worktree }

def worktree-root-completions [] {
  let roots = $env.WORKTREE_ROOTS? | default {}
  $roots | transpose value description
}

# Open an existing checkout in Neovim and switch to its WezTerm workspace. Alias: wt open.
#
# Set $env.WORKTREE_ROOTS to a record of names and project paths. Tab
# completes those names. You can also pass a repository path directly.
# Omit <worktree> to pick from local checkouts, newest directory first.
# This command does not create worktrees, install dependencies, or build.
@example "Pick a checkout from a configured repository" 'worktree open sdk'
@example "Open a known branch directly" 'wt open sdk feature/demo'
@example "Register a repository name" '$env.WORKTREE_ROOTS = {sdk: "~/Developer/sdk"}'
export def "worktree open" [
  root: string@worktree-root-completions # Registered name or path to a Git repository.
  worktree?: string # Exact branch or checkout path. Omit for the fzf picker.
] {
  let roots = $env.WORKTREE_ROOTS? | default {}
  let mapped = $roots | transpose name path | where name == $root | get -o 0.path
  worktree-open ($mapped | default $root) $worktree
}

# Clone a bare repo and set it up for linked checkouts. Alias: wt init.
#
# Store the repository in <dir>/.bare and create the initial checkout
# beside it. Omit <dir> to use the repository name from the URL.
@example "Clone and check out the main branch" 'worktree init https://example.com/team/project.git --branch main'
export def "worktree init" [
  url: string   # Git URL to clone.
  dir?: string  # Project directory.
  --branch: string # Initial branch. Defaults to the remote HEAD.
  --no-worktree # Clone the repository without creating an initial checkout.
] {
  let project_dir = if $dir == null {
    $url | path basename | str replace -r '\.git$' ''
  } else {
    $dir
  }

  print $"→ Cloning bare repo into ($project_dir)/.bare"
  git clone --bare $url $"($project_dir)/.bare"

  print $"→ Creating .git pointer file"
  "gitdir: ./.bare" | save $"($project_dir)/.git"

  print $"→ Fixing fetch refspec"
  git -C $project_dir config remote.origin.fetch "+refs/heads/*:refs/remotes/origin/*"

  print $"→ Fetching all branches"
  git -C $project_dir fetch origin

  if not $no_worktree {
    let target = if $branch == null {
      git -C $"($project_dir)/.bare" symbolic-ref --short HEAD | str trim
    } else {
      $branch
    }
    print $"→ Creating worktree for ($target)"
    git -C $project_dir worktree add $target $target
    print $"\n✓ Ready! → cd ($project_dir)/($target)"
  } else {
    print $"\n✓ Ready! Project at ($project_dir)/"
  }
}

# Preview removal of clean linked worktrees with branches merged into HEAD. Alias: wt prune.
@example "See what would be removed without deleting it" 'worktree prune'
export def "worktree prune" [
  --execute  # Remove the listed worktrees, registrations, and local branches.
] {
  run-removal (removal-candidates true [] false) $execute true "worktree prune"
}

# Preview removal of linked worktrees and their local branches. Alias: wt remove.
#
# Run without a selector to pick one worktree with fzf. A prefix can select
# more than one, including unmerged branches. Use --directory for an exact path.
# Pass --execute only when you are ready to discard any uncommitted changes.
@example "Pick a single worktree to preview" 'worktree remove'
@example "Preview removal by branch or directory prefix" 'worktree remove feature/demo'
@example "Remove one exact checkout and its branch" 'worktree remove --directory ./feature/demo --execute'
export def "worktree remove" [
  names?: string # Comma-separated, case-insensitive prefixes. Trailing slashes are ignored. Omit to pick with fzf.
  --not          # Select only worktrees that match none of the prefixes.
  --directory: string # Select one exact worktree path instead of matching prefixes.
  --execute      # Remove the selected worktrees and local branches, discarding uncommitted changes.
] {
  if $directory != null and ($names != null or $not or ($directory | is-empty)) {
    error make {msg: "Use --directory with a nonempty path, without prefixes or --not."}
  }
  if $names == null {
    if $not { error make {msg: "--not requires at least one prefix."} }
    let candidates = if $directory == null {
      removal-candidates false [] false
    } else {
      removal-candidates false [] false ($directory | path expand)
    }
    if ($candidates | is-empty) {
      print "worktree remove: nothing to remove."
      return
    }
    let item = if $directory == null { pick-worktree $candidates $execute } else { $candidates | first }
    if $item == null { return }
    run-removal [$item] $execute false $"worktree remove --directory ($item.worktree | to json --raw)"
    return
  }
  let prefixes = ($names | split row ',' | each {|name| $name | str trim | str trim --right --char '/' })
  if ($prefixes | is-empty) or ('' in $prefixes) {
    error make {msg: "Provide nonempty comma-separated prefixes, e.g. worktree remove --not yaro,main"}
  }
  let argument = if $names =~ '^[a-zA-Z_][a-zA-Z0-9_./,-]*$' { $names } else { $names | to json --raw }
  let selector = if $not { $"--not ($argument)" } else { $"($argument)" }
  run-removal (removal-candidates false $prefixes $not) $execute false $"worktree remove ($selector)"
}

export alias wt = worktree
export alias "wt open" = worktree open
export alias "wt init" = worktree init
export alias "wt prune" = worktree prune
export alias "wt remove" = worktree remove

# Preview unused local branches that are fully merged into the current HEAD.
export def "gt branch prune" [
  --execute  # Delete the listed local branches without removing any worktrees.
] {
  let common = (git-output rev-parse --path-format=absolute --git-common-dir)
  let primary = (head-branch $common)
  # Git emits a row only for direct local refs that have no registered checkout.
  let format = '%(if)%(worktreepath)%(symref)%(then)%(else)%(objectname) %(refname)%(end)'
  let candidates = (git-output for-each-ref --merged=HEAD $"--format=($format)" refs/heads
    | lines | parse "{tip} {ref}" | where ref != $primary)
  let total = ($candidates | length)
  if $total == 0 {
    print "gt branch prune: nothing to remove."
    return
  }
  if not $execute {
    let items = if $total == 1 { "1 local branch" } else { $"($total) local branches" }
    report-header "gt branch prune" $"Remove ($items) · merged into (git-output rev-parse --abbrev-ref HEAD) · not checked out"
    for candidate in $candidates {
      print $"  ($candidate.ref | str replace 'refs/heads/' '')"
    }
    report-apply "gt branch prune"
    return
  }

  for row in ($candidates | enumerate) {
    let ref = $row.item.ref
    let branch = ($ref | str replace 'refs/heads/' '')
    if (git-output rev-parse --verify $ref) != $row.item.tip {
      error make {msg: $"Stopped before deleting ($branch): its tip moved."}
    }
    let progress = $"[($row.index + 1)/($total)]"
    print --stderr $"($progress) Removing ($branch)…"
    # -d tests the configured upstream instead of HEAD. Git still refuses -D for branches in use.
    git-output branch -D -- $branch | ignore
    print $"($progress) Removed ($branch)"
  }
}
