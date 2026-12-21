# Emit the Keyhelp Lua catalog to stdout. Keep curated entries across updates.
# Visual mode lists differences from Normal mode. Terminal has no command table.
def main [] {
  const path = path self | path dirname | path join ../../keyhelp/lua/keyhelp/builtins.lua | path expand
  let previous = if ($path | path exists) { read-catalog $path } else { {} }
  let sections = read-sections
  let groups = [i completion n x o c] | each {|mode|
    let commands = $sections | where {|section| $mode in $section.modes } | get commands | flatten
    if ($commands | is-empty) { error make {msg: $"No indexed commands for mode ($mode)"} }
    let existing = $previous | get -o $mode | default {}
    render-mode $mode (by-command $commands) $existing
  }
  ["return {" ...$groups "}"] | str join (char nl)
}

def read-catalog [path: path] {
  let reader = 'lua local ok, data = pcall(dofile, vim.fn.argv(0)) if not ok then io.stderr:write(data) vim.cmd("cquit") end io.write(vim.json.encode(data))'
  let result = ^nvim --clean --headless -i NONE -n -c $reader -c 'qa!' -- $path | complete
  if $result.exit_code != 0 { error make {msg: $result.stderr} }
  $result.stdout | from json --strict
}

def render-mode [mode: string, commands: record, existing: record] {
  let removed = $existing | columns | where {|key| $key not-in $commands }
  for key in $removed { print --stderr $"Removed ($mode) ($key)" }
  let entries = $commands | items {|key, command|
    let entry = $existing | get -o ([$key] | into cell-path) | default {name: '<TODO>', desc: $command.description}
    let name = $entry.name | to json --raw
    let desc = $entry.desc | to json --raw
    $'    [($key | to json --raw)] = { name = ($name), desc = ($desc) },'
  }
  [$'  ($mode) = {' ...$entries '  },'] | str join (char nl)
}

def read-sections [] {
  let index = ^nvim --clean --headless -i NONE -n -c 'lua io.write(vim.api.nvim_get_runtime_file("doc/index.txt", false)[1])' -c 'qa!' | complete
  if $index.exit_code != 0 or ($index.stdout | is-empty) {
    error make {msg: $"Cannot locate Neovim's doc/index.txt. ($index.stderr)"}
  }

  open --raw $index.stdout
    | str replace --all "\r" ""
    | str replace 'commands in completion mode' "======\ncompletion mode"
    | split row --regex '(?m)^=+\n'
    | each {|section|
        let modes = section-modes ($section | lines | first)
        if ($modes | is-not-empty) {
          {modes: $modes, commands: (parse-commands $section)}
        }
      }

}

def section-modes [heading: string] {
  match $heading {
    $title if $title =~ '^1\. Insert mode' => [i]
    $title if $title =~ '^completion mode' => [completion]
    $title if $title =~ '^2\.1 Text objects' => [x o]
    $title if $title =~ 'Operator-pending mode' => [o]
    $title if $title =~ '^2\.' => [n]
    $title if $title =~ '^3\. Visual mode' => [x]
    $title if $title =~ '^4\. Command-line editing' => [c]
    _ => []
  }
}

def parse-commands [section: string] {
  # Wrapped lines can carry the entire description, including the motion/undo note.
  let rows = $section | parse --regex '(?m)^\|(?P<tag>[^|\n]+)\|\t+(?P<keys>[^\t\n]+)\t+(?P<action>[^\n]*(?:\n\t+[^\n]*)*)'
  # Command-line CTRL-R CTRL-R and CTRL-R CTRL-O share one description.
  let literal_register = $rows | where tag == 'c_CTRL-R_CTRL-O' | get action
  $rows
    | each {|row|
        let action = if $row.tag == 'c_CTRL-R_CTRL-R' and ($row.action | str trim | is-empty) {
          $literal_register | first
        } else { $row.action }
        let description = $action | str replace --regex '^\s*([12]  +)?' '' | str replace --all --regex '\s+' ' ' | str trim
        let command = $row.keys
          | str replace --regex '^\[("x|count)\]' ''
          | str replace '"``"' '``'
          | str replace --regex '^(.+?) *\{(char|char1|motion|filter|mark|register|regname|pattern|mode|expr|[aA0-9]-[^}]*)\}.*$' '$1'
          | str replace 'CTRL-<Tab>' '<C-Tab>'
          | str replace --all --regex 'CTRL-SHIFT-(.)' '<C-S-$1>'
          | str replace --all --regex 'CTRL-(.)' '<C-$1>'
          | str replace --all ' ' ''
        {command: $command, description: $description}
      }
}

def by-command [commands: table] {
  $commands | group-by command | items {|command, variants|
    {command: $command, entry: {description: ($variants.description | str join ' ')}}
  } | transpose --header-row --as-record
}
