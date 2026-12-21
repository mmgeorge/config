use std/util "path add"
if (which bob | is-not-empty) {
  let selected = (^bob which | complete)
  let executable = ($selected.stdout | str trim)
  if $selected.exit_code == 0 and ($executable | is-not-empty) and ($executable | path type) == "file" {
    path add ($executable | path dirname)
  }
}


const dotfiles_root = path self ..
if "XDG_CONFIG_HOME" not-in ($env | columns) { $env.XDG_CONFIG_HOME = $dotfiles_root }
if "XDG_BASE" not-in ($env | columns) { $env.XDG_BASE = ($env.XDG_CONFIG_HOME | path dirname) }
$env.XDG_CACHE_HOME = $env.XDG_BASE  | path join ".cache"
$env.XDG_DATA_HOME = $env.XDG_BASE  | path join ".local/share"
$env.XDG_STATE_HOME = $env.XDG_BASE  | path join ".local/state"
$env.BIN_HOME = $env.XDG_BASE  | path join ".bin"
if (which nvim | is-not-empty) {
  $env.EDITOR = "nvim"
  $env.config.buffer_editor = "nvim"
}
$env.PAGER = "delta"
$env.ZELLIJ_CONFIG_FILE = $env.XDG_BASE  | path join "config" "zellij" "config.kdl"
$env.CLAUDE_CODE_MAX_OUTPUT_TOKENS = 64000
if $nu.os-info.name == "windows" {
  $env.CLAUDE_CODE_USE_POWERSHELL_TOOL = 1
}
 
alias mux = zellij
alias cls = clear
alias dc = detect columns
alias select = select --ignore-case
alias gc = gcloud
alias tf = terraform
alias top = btop
alias h = yazi
alias python = python3

use ../setup/dependencies.nu install-rust
use modules/commands.nu *
use modules/prompt.nu *
use modules/screenshots.nu *
use modules/worktree/mod.nu *
use ../setup/windows/powertoys.nu ['powertoys backup' 'powertoys restore']

const webgis_module = $nu.home-dir | path join 'Developer' 'webgis' 'scripts' 'webgis-commands.nu'
use (if ($webgis_module | path exists) { $webgis_module } else { 'no-local-module.nu' }) *

$env.PROMPT_COMMAND = {|| create_left_prompt }
$env.PROMPT_COMMAND_RIGHT = { || "" }
$env.PROMPT_INDICATOR = {|| $"(ansi white_bold) ╰─ " }
$env.PROMPT_INDICATOR_VI_INSERT = {|| $"(ansi white_bold)> " }
$env.PROMPT_INDICATOR_VI_NORMAL = {|| $"(ansi white_bold): " }

$env.config.shell_integration.osc7 = true
# WezTerm on Windows scrolls on each keystroke when OSC 133 markers are enabled.
# https://github.com/wezterm/wezterm/discussions/5859
if $nu.os-info.name == 'windows' and ($env.TERM_PROGRAM? == 'WezTerm') {
  $env.config.shell_integration.osc133 = false
}

$env.config.history = {
  file_format: "sqlite",
  sync_on_enter: true, # Not sure this does anything when sqlite mode enabled.
  isolation: true,
  max_size: 100000
}

# Commands to avoid keeping history for.
$env.NO_HISTORY = [ 'cd' ]

$env.config.hooks = {
  pre_execution: [
    {
      $env.LAST_COMMAND = (commandline);

      for command in ($env.NO_HISTORY? | default []) {
        if ((commandline) | str starts-with $command) {
          $env.DELETE_FROM_HISTORY = $command
        }
      }
    }
  ],
  pre_prompt: [
    {
      # Hide blocked commands.
      if ($env.DELETE_FROM_HISTORY? != null) {
        let escaped_cmd = ($env.DELETE_FROM_HISTORY | str replace --all "'" "''")
        open $nu.history-path
        | query db $"DELETE FROM history WHERE command_line LIKE '($escaped_cmd)%'"
        hide-env DELETE_FROM_HISTORY
        hide-env LAST_COMMAND
        return;
      }
    }
  ]
}

$env.config.edit_mode = "emacs"
$env.config.keybindings ++= [
  {
    name: move_word_left
    modifier: alt
    keycode: char_r
    mode: [emacs, vi_normal, vi_insert]
    event: { edit: MoveWordLeft }
  }
  {
    name: move_word_right
    modifier: alt
    keycode: char_h
    mode: [emacs, vi_normal, vi_insert]
    event: { edit: MoveWordRight }
  }
  {
    name: move_left
    modifier: alt
    keycode: char_n
    mode: [emacs, vi_normal, vi_insert]
    event: { edit: MoveLeft }
  }
  {
    name: move_right
    modifier: alt
    keycode: char_i
    mode: [emacs, vi_normal, vi_insert]
    event: { edit: MoveRight }
  }
  {
    name: move_up
    modifier: alt
    keycode: char_s
    mode: [emacs, vi_normal, vi_insert]
    event: { until: [ { send: MenuUp } { send: Up } ] }
  }
  {
    name: move_down
    modifier: alt
    keycode: char_t
    mode: [emacs, vi_normal, vi_insert]
    event: { until: [ { send: MenuDown } { send: Down } ] }
  }
  {
    name: move_line_start
    modifier: alt
    keycode: 'char_;'
    mode: [emacs, vi_normal, vi_insert]
    event: { edit: MoveToLineStart }
  }
  {
    name: move_line_end
    modifier: alt
    keycode: 'char_/'
    mode: [emacs, vi_normal, vi_insert]
    event: { edit: MoveToLineEnd }
  }
  {
    name: home_to_line_start
    modifier: none
    keycode: home
    mode: [emacs, vi_normal, vi_insert]
    event: { edit: MoveToLineStart }
  }
  {
    name: end_to_line_end
    modifier: none
    keycode: end
    mode: [emacs, vi_normal, vi_insert]
    event: { edit: MoveToLineEnd }
  }
  # Search file
  {
    name: fzf_file_search
    modifier: control
    keycode: char_h
    mode: [emacs, vi_normal, vi_insert]
    event: {
      send: executehostcommand
      cmd: "commandline edit --insert (fd --type f --hidden --exclude .git | fzf --preview=\"\" --height 40% --layout=reverse --border | str trim)"
    }
  }
  # Search directory
  {
    name: fzf_directory_search
    modifier: control
    keycode: char_t
    mode: [emacs, vi_normal, vi_insert]
    event: {
      send: executehostcommand
      cmd: "commandline edit --insert (^fd --type d --hidden --exclude .git | ^fzf --preview=\"\" --height 40% --layout=reverse --border | str trim)"
    }
  }
]

$env.config.show_banner = false

$env.config.table = {
  mode: none
  index_mode: never
  trim: {
    methodology: truncating
  }
}


$env.config.color_config.shape_datetime = "white"
$env.config.color_config.datetime = "white"
$env.config.color_config.duration = "white"
$env.config.color_config.header = "white"

$env.config.menus ++= [
  {
    name: completion_menu
    only_buffer_difference: false
    marker: "| "
    type: {
      layout: ide
      columns: 1
      col_width: 25
      selection_rows: 20
      description_rows: 20
      page_size: 40
    }
    style: {
    },

  },
  {
    name: history_menu
    only_buffer_difference: false
    source: { |buffer, position|
      history
      | where command =~ $buffer
      | where ($it.command | str length) > 8
      | sort-by start_timestamp --reverse
      | uniq-by "command"
      | each { |it| {value: $it.command, description: ($it.start_timestamp | into datetime | format date "%Y-%m-%d")} }
    }
    marker: "? "
    type: {
      layout: list
      page_size: 10,
    }
    style: {
      text: green
      selected_text: green_reverse
      description_text: yellow
    }
  }
]

use ($nu.config-path | path dirname | path join 'completions/uv-completions.nu') *
const bob_completions = $nu.cache-dir | path join 'bob-completions.nu'
source (if ($bob_completions | path exists) { $bob_completions } else { null })
source ~/.zoxide.nu
const config_path = ("~/.config.nu" | path expand)
const optional_config = (if ($config_path | path exists) { $config_path } else { null })
source $optional_config

const cargo_path = ("~/.cargo/env.nu" | path expand)
const cargo_config = (if ($cargo_path | path exists) { $cargo_path } else { null })
source $cargo_config

source $"($nu.cache-dir)/carapace.nu"
let carapace_completer = {|spans|
  let last_arg = ($spans | last)

  # Handle @-prefix file completion with fuzzy matching
  if ($last_arg | str starts-with '@') {
    let pattern = ($last_arg | str substring 1..)
    let files = fd --type f --hidden --exclude .git | lines

    if ($pattern | is-empty) {
      $files | each {|f| { value: $f, description: "file" } }
    } else {
      # Convert pattern to fuzzy regex: "con.nu" -> "c.*o.*n.*\..*n.*u"
      let regex = ($pattern | split chars | each {|c|
        if $c in ['.', '*', '+', '?', '[', ']', '(', ')', '{', '}', '|', '^', '$', '\'] {
          $"\\($c)"
        } else {
          $c
        }
      } | str join '.*')

      let lower_pattern = ($pattern | str lowercase)
      $files
      | where {|f| $f =~ ('(?i)' + $regex) }
      | sort-by {|f|
        let lower_f = ($f | str lowercase)
        let basename = ($f | path basename | str lowercase)
        # Score: prefer contiguous matches in basename, then in full path, then by length
        if ($basename | str contains $lower_pattern) {
          0
        } else if ($lower_f | str contains $lower_pattern) {
          1
        } else {
          2 + ($f | str length)
        }
      }
      | each {|f| { value: $f, description: "file" } }
    }
  } else {
    let native_commands = ["gcloud", "uv"]
    if ($spans.0 in $native_commands) {
      null
    } else {
      carapace $spans.0 nushell ...$spans | from json
    }
  }
}
$env.config.completions.external = {
  enable: true
  completer: $carapace_completer
}
$env.config.completions.algorithm = "fuzzy"
$env.config.completions.case_sensitive = false

let fzf_colors = [
    "fg:#bebebe,fg+:#d0d0d0,bg:#000000,bg+:#000000"
    "hl:#5f87af,hl+:#5fd7ff,info:#a29a9a,marker:#87ff00"
    "prompt:#d7005f,spinner:#fcfcfc,pointer:#ffffff,header:#87afaf"
    "border:#232323,label:#aeaeae,query:#d9d9d9"
] | str join ","

$env.FZF_DEFAULT_OPTS = [
    $"--color=($fzf_colors)"
    "--preview=\"bat -p --color=always {}\"",
    "--border=\"none\""
    "--border-label-pos=\"0\""
    "--preview-window=\"border-rounded\""
    "--margin=\"1\""
    "--prompt=\"> \""
    "--marker=\">\""
    "--pointer=\"◆\""
    "--separator=\"─\""
    "--scrollbar=\"|\""
    "--layout=\"reverse\""
] | str join " "
