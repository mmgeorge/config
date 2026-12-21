def checkout-list [root: path, repo_path: path, workspace_prefix: string] {
  let entries = ^git -C $root worktree list --porcelain -z | into string | split row $"(char nul)(char nul)"
  let repo_parts = $repo_path | path split
  $entries | where {|entry| $entry != '' } | each {|entry|
    let fields = $entry | split row (char nul)
    let directory = $fields.0 | str replace --regex '^worktree ' ''
    if 'bare' in $fields or ($fields | any {|field| $field =~ '^prunable(?: |$)' }) or ($directory | path type) != 'dir' {
      return null
    }

    let branch = $fields | parse 'branch refs/heads/{name}' | get -o 0.name
    let relative = if ($directory | path split | first ($repo_parts | length)) == $repo_parts {
      $directory | path relative-to $repo_path
    } else { $directory }
    let name = $branch | default $"detached:($relative)"
    let label = if $branch == null { $"($relative)  [detached]" } else if $branch == $relative {
      $branch
    } else { $"($branch)  [($relative)]" }
    {
      workspace: $"($workspace_prefix)($name)"
      cwd: ($directory | path expand --strict)
      relative: $relative
      branch: $branch
      label: $label
      modified: (ls -D $directory | get 0.modified)
    }
  } | sort-by --reverse modified
}

def pick-checkout [choices: list<record>] {
  let rows = $choices | enumerate | each {|row|
    let timestamp = $row.item.modified | format date '%Y-%m-%d %H:%M'
    let label = $row.item.label | str replace --all --regex '[\x00-\x1f\x7f]' ' '
    $"($row.index)(char tab)($timestamp)  ($label)"
  } | str join "\n"
  let picked = $rows | ^fzf --no-multi --no-sort --preview="" --height 40% --layout=reverse --border --margin=0,1,1,1 --delimiter (char tab) --with-nth '2..' --header 'Directory modified (newest first)  /  Worktree' --prompt 'Worktree > ' | complete
  if $picked.exit_code in [1 130] { return null }
  if $picked.exit_code != 0 { error make {msg: $"Worktree picker failed: ($picked.stderr | str trim)"} }
  $choices | get ($picked.stdout | split row (char tab) | first | into int)
}

def focus-checkout [source: string, choice: record, workspace_prefix: string] {
  let editor = which nvim | where type == external | get -o 0.path
  if $editor == null { error make {msg: 'Cannot find nvim on the launching shell PATH.'} }
  let paths = [PATH XDG_CONFIG_HOME XDG_DATA_HOME XDG_STATE_HOME XDG_CACHE_HOME NVIM_APPNAME] | reduce --fold {} {|key, values|
    if $key in $env { $values | insert $key ($env | get $key) } else { $values }
  }
  let request = {
    workspace: $choice.workspace
    cwd: $choice.cwd
    match_cwd_prefix: (if $choice.branch == null { $workspace_prefix })
    editor: $editor
    paths: ($paths | update PATH ($paths.PATH | str join (char esep)))
  }
  let directory = $nu.home-dir | path join '.cache' wezterm open-editor
  mkdir $directory
  let nonce = random uuid
  let file = $directory | path join $"($source)-($nonce).json"
  $request | to json --raw | save $file
  print -n $"\u{1b}]1337;SetUserVar=OPEN_LOCAL_EDITOR=($nonce | encode base64)\u{7}"
  let deadline = (date now) + 5sec
  while ($file | path exists) {
    if (date now) >= $deadline {
      rm --force $file
      error make {msg: 'WezTerm did not receive the open request. Reload the WezTerm configuration and retry.'}
    }
    sleep 25ms
  }
}

export def main [root: path, worktree?: string] {
  let source = $env.WEZTERM_PANE? | default ''
  if $source !~ '^[0-9]+$' { error make {msg: 'Run worktree open in a local WezTerm pane.'} }
  let root = $root | path expand --strict
  let common = ^git -C $root rev-parse --path-format=absolute --git-common-dir | str trim
  let repo_path = if ($common | path basename) in ['.git' '.bare'] { $common | path dirname } else { $common }
  let workspace_prefix = $"($repo_path | path basename):"
  let choices = checkout-list $root $repo_path $workspace_prefix
  if ($choices | is-empty) {
    print --stderr $"No local worktrees to open for ($root)."
    return
  }
  let choice = if $worktree == null {
    pick-checkout $choices
  } else {
    let absolute = $repo_path | path join $worktree | path expand
    let matches = $choices | where {|entry| $entry.branch == $worktree or $entry.cwd == $absolute or $entry.relative == $worktree }
    if ($matches | length) != 1 {
      error make {msg: $"Expected one worktree matching ($worktree), found ($matches | length). Omit it to open the picker."}
    }
    $matches | first
  }
  if $choice != null { focus-checkout $source $choice $workspace_prefix }
}
