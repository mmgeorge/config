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
# Problem for nvim:
# $env.SHELL = "nu"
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
# $env.CODEX_HOME = $env.XDG_CONFIG_HOME | path join "codex"
# $env.COPILOT_CUSTOM_INSTRUCTIONS_DIRS = $env.XDG_CONFIG_HOME | path join "copilot"
 



alias mux = zellij
alias cls = clear
alias dc = detect columns
alias select = select --ignore-case
alias gc = gcloud
alias tf = terraform
alias top = btop
alias h = yazi
alias python = python3

def --env install-rust [] {
  let cargo_bin = ($env.CARGO_HOME? | default ($nu.home-dir | path join '.cargo') | path join 'bin')
  if ($cargo_bin | path exists) {
    $env.PATH = ($env.PATH | prepend $cargo_bin | uniq)
  }

  let rust_dependency = [
    {name: 'docs-mcp', crate: 'docs-mcp'}
    {name: 'ast-grep', crate: 'ast-grep'}
    {name: 'ast-grep-mcp-server', crate: 'ast-grep-mcp'}
  ]
  let missing = ($rust_dependency | where {|dependency| (which $dependency.name | is-empty) })
  if ($missing | is-empty) {
    print 'All Rust dependencies are installed.'
    return
  }

  if ((which cargo | is-empty) or (which rustc | is-empty)) {
    error make {msg: 'Install Rust and Cargo before running install-rust.'}
  }
  let cargo_status = (^cargo --version | complete)
  let rust_status = (^rustc --version | complete)
  if ($cargo_status.exit_code != 0 or $rust_status.exit_code != 0) {
    error make {msg: 'Rust and Cargo must have a working toolchain before running install-rust.'}
  }

  for dependency in $missing {
    print $'Installing ($dependency.name)...'
    ^cargo install $dependency.crate --locked
    if $env.LAST_EXIT_CODE != 0 {
      error make {msg: $'Failed to install ($dependency.name).'}
    }
  }
}

def wg [
    command?: string  # winget subcommand (install, upgrade, list, search, etc.)
    ...rest: string   # remaining args passed through to winget
] {
    if $command == null {
        winget --help
        return
    }

    # Auto-add unattended flags only for state-changing commands
    let auto_flags = if $command in ["install" "upgrade" "uninstall"] {
        [
            "--silent"
            "--disable-interactivity"
            "--accept-package-agreements"
            "--accept-source-agreements"
        ]
    } else {
        []
    }

    winget $command ...$auto_flags ...$rest
}

# Show the available WebGIS development commands.
def webgis [] {
  help webgis
}

# Pick a spec file and insert its pnpm test command into the command line.
def "webgis test" [
  mode?: string # Pass "run" for "pnpm core:test" instead of "pnpm core:test-watch".
  --all # Include spec files whose paths contain "3d" or "widget"; filtered out by default.
] {
  let prefix = if $mode == "run" { "pnpm core:test " } else { "pnpm core:test-watch " }
  commandline edit --insert $prefix
  let all_files = (^fd --type f --hidden --exclude .git --glob "*.spec.ts" | lines)
  let files = if $all {
    $all_files
  } else {
    $all_files | where {|path| $path !~ '(?i)(3d|widget)' }
  }
  let path = ($files | str join (char nl) | ^fzf --preview="" --height 40% --layout=reverse --border | str trim)
  if ($path != "") {
    commandline edit --insert $path
  }
}

# Show the available WebGIS CDN build commands.
def "webgis cdn" [] {
  help webgis cdn
}

def "webgis cdn debug" [
  --grunt-only # Reassemble existing AMD and ESM output without rebuilding prerequisites.
] {
  do --capture-errors {
    let repo_root = (^git rev-parse --show-toplevel | str trim)
    let core_root = ($repo_root | path join "packages" "core-packages" "core")
    if not ($core_root | path join "package.json" | path exists) {
      error make {msg: "Run this command from a WebGIS SDK checkout."}
    }
    cd $repo_root

    let amd_root = ($core_root | path join "output" "cdn" "amd" "esri")
    let esm_entry = ($core_root | path join "output" "cdn" "esm" "@arcgis" "core" "Map.js")
    if $grunt_only {
      let required_amd = ["Map.js" "support/arcadeUtils.js" "views/2d/layers/features/FeaturePipelineWorker.js"]
      let missing_amd = ($required_amd | where {|entry| not ($amd_root | path join $entry | path exists) })
      if not ($missing_amd | is-empty) {
        let missing = ($missing_amd | str join ", ")
        error make {msg: $"AMD build output is missing: ($missing). Run `webgis cdn debug` without --grunt-only first."}
      }
      if not ($esm_entry | path exists) {
        error make {msg: "ESM build output is missing. Run `webgis cdn debug` without --grunt-only first."}
      }
    } else {
      print "> pnpm --filter=@arcgis/core build-source"
      pnpm --filter=@arcgis/core build-source
      print "> pnpm --filter=@arcgis/core build-rollup --build cdn --module amd --no-minify"
      pnpm --filter=@arcgis/core build-rollup --build cdn --module amd --no-minify
      if not ($esm_entry | path exists) {
        print "> ESM not found. Performing one-time build."
        print "> pnpm --filter=@arcgis/core build-rollup --build cdn --module esm --no-minify"
        pnpm --filter=@arcgis/core build-rollup --build cdn --module esm --no-minify
      }
    }
    print "> pnpm --filter=@arcgis/core exec grunt --gruntfile Gruntfile.cjs distDebug"
    pnpm --filter=@arcgis/core exec grunt --gruntfile Gruntfile.cjs distDebug
  }
}

def "webgis cdn release" [] {
  do --capture-errors {
    print "> pnpm --filter=@arcgis/core build-source"
    pnpm --filter=@arcgis/core build-source
    print "> pnpm --filter=@arcgis/core build-cdn"
    pnpm --filter=@arcgis/core build-cdn
  }
}

def "webgis serve" [--port (-p): int = 3001] {
  caddy file-server --root packages/core-packages/core --domain localhost --listen :($port)
}

def "webgis check" [] {
  pnpm run core:typecheck
}

def "webgis start" [] {
  pnpm run core:start
}

def "webgis update" [url] {
  pnpm run update-test-hashes $url
}


# def get_copilot_instruction_dirs [] {
#     let default_dir = ($env.XDG_CONFIG_HOME | path join "copilot")
#     let git_common_res = (do { ^git rev-parse --path-format=absolute --git-common-dir } | complete)
#
#     if $git_common_res.exit_code != 0 or ($git_common_res.stdout | str trim | is-empty) {
#         return [$default_dir]
#     }
#
#     let repo_name = ($git_common_res.stdout | str trim | path dirname | path basename)
#     let shared_agents_dir = ($env.HOME | path join "Developer" | path join "agents")
#     let repo_agents_dir = ($shared_agents_dir | path join $repo_name)
#
#     [
#         $default_dir
#         $shared_agents_dir
#         $repo_agents_dir
#     ]
# }
#
def --wrapped co [...args] {
    # let instruction_dirs = (get_copilot_instruction_dirs)
    let allowed_tools = [
        'shell(python)'
        'shell(python:*)'
        'shell(pnpm)'
        'shell(pnpm:*)'
        'shell(git)'
        'shell(git:*)'
        'shell(nu-check)'
        'shell(nu-check:*)'
        'shell(printf)'
        'shell(printf:*)'
        'shell(echo)'
        'shell(echo:*)'
        'shell(cat)'
        'shell(cat:*)'
        'shell(ls)'
        'shell(ls:*)'
        'shell(find)'
        'shell(find:*)'
        'shell(grep)'
        'shell(grep:*)'
        'shell(rg)'
        'shell(rg:*)'
        'shell(head)'
        'shell(head:*)'
        'shell(tail)'
        'shell(tail:*)'
        'shell(sed)'
        'shell(sed:*)'
        'shell(awk)'
        'shell(awk:*)'
        'shell(sort)'
        'shell(sort:*)'
        'shell(uniq)'
        'shell(uniq:*)'
        'shell(wc)'
        'shell(wc:*)'
        'shell(jq)'
        'shell(jq:*)'
        'shell(tsgo)'
        'shell(tsgo:*)'
        'shell(cargo)'
        'shell(cargo:*)'
        'write'
        'sem'
        'chrome-devtools'
        'docs-mcp'
        'github-mcp-enterprise'
        'github-mcp-server'
        'microsoft-learn'
    ]
    let allowed_tool_args = ($allowed_tools | each {|tool| [--allow-tool $tool] } | flatten)
    let copilot_args = [
        # --sandbox
        --no-auto-update
        --add-github-mcp-toolset pull_requests
        --add-github-mcp-toolset discussions
        --add-github-mcp-toolset actions
        ...$allowed_tool_args
        # --deny-tool 'shell'
        --deny-tool 'shell(git commit)'
        --deny-tool 'shell(git commit:*)'
        # --deny-tool 'shell(gh)'
        # --deny-tool 'shell(gh:*)'
        --deny-tool 'shell(az)'
        --deny-tool 'shell(az:*)'
        --deny-tool 'shell(azcopy)'
        --deny-tool 'shell(azcopy:*)'
        # --deny-tool 'shell(python)'
        # --deny-tool 'shell(python:*)'
        # --disable-builtin-mcps
        # --allow-all-urls
        --add-dir '/Users/matt9222/Developer'
        --add-dir '/Users/matt9222/.cargo'
        --add-dir '/Users/matt9222/Developer/webgis/screenshots/'
        --add-dir '/Users/matt9222/config'
        # --add-dir '/Users/matt9222/Developer/agents'
        # --add-dir '/Users/matt9222/config/copilot/.github/instructions'
    ]
  ^copilot ...$copilot_args ...$args

    # with-env {
    #     COPILOT_CUSTOM_INSTRUCTIONS_DIRS: ($instruction_dirs | str join ",")
    # } {
    #     ^copilot ...$copilot_args ...$args
    # }
}

# $env.VSCODE_APPDATA = $"($env.XDG_CONFIG_HOME)/vscode"

def code [...args] {
    if $nu.os-info.name == "macos" {
        ^"/Applications/Visual Studio Code.app/Contents/Resources/app/bin/code" --user-data-dir $"($env.XDG_CONFIG_HOME)/vscode" ...$args
    } else {
        ^code --user-data-dir $"($env.XDG_CONFIG_HOME)/vscode" ...$args
    }
}

# Set up a bare git repo with worktree-friendly structure
def "wt init" [
    url: string              # Git URL to clone
    dir?: string             # Project dir name (auto-derived from URL if omitted)
    --branch: string         # Branch for initial worktree (default: remote's HEAD)
    --no-worktree            # Skip creating initial worktree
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

use worktree-prune.nu ["wt prune" "wt remove" "gt branch prune"]

def get_git_branch [] {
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

def create_left_prompt [] {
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

$env.PROMPT_COMMAND = {|| create_left_prompt }
$env.PROMPT_COMMAND_RIGHT = { || "" }
$env.PROMPT_INDICATOR = {|| $"(ansi white_bold) ╰─ " }
$env.PROMPT_INDICATOR_VI_INSERT = {|| $"(ansi white_bold)> " }
$env.PROMPT_INDICATOR_VI_NORMAL = {|| $"(ansi white_bold): " }

def "delete-all-history" [] {
  open $nu.history-path | query db "DELETE FROM history WHERE 1=1"
}

def "trim-all" [width: int = 20] {
  let input = $in
  if ($input | is-empty) { return $input }

  $input | each { |row|
    $row | items { |col, val|
      let str_val = ($val | into string)
      let new_val = if ($str_val | str length) > $width {
        $"($str_val | str substring 0..($width - 3))..."
      } else {
        $val
      }
      { $col: $new_val }
    } | reduce { |it, acc| $acc | merge $it }
  }
}

def --env dev [] {
  cd $env.DEV_HOME
}

def --env cfg [] {
  cd $env.XDG_CONFIG_HOME
}

def --env www [] {
  cd $env.WWW_HOME
}

def --env eng [] {
  cd D:/code/ferrous/
}

def --env sdk [] {
  cd ($env.DEV_HOME | path join maps)
}

def --env wasm [] {
  cd ($env.DEV_HOME | path join arcgis-maps-wasm)
}

def --env agents [] {
  cd ($env.DEV_HOME | path join agents)
}

def lst [len: int = 50] {
  ls | update name {|f|
    let p = ($f.name | path parse)
    let ext = if ($p.extension | is-empty) { "" } else { $".($p.extension)" }

    if ($p.stem | str length) > $len {
      ($p.stem | str substring 0..($len - 3)) + "..." + $ext
    } else {
      $f.name
    }
  }
}

def cat [file: path] {
  if (($file | path parse).extension | str lowercase) in ["toml", "json"] {
    open $file
  } else {
    bat -pP $file
  }
}

def --env jp [] {
  let path = (^fd --type d --hidden --exclude .git | ^fzf --preview="" --height 40% --layout=reverse --border)
  if ($path != "") { cd $path }
}

def o [path: path = "."] {
  if $nu.os-info.name == "windows" {
    ^explorer $path
  } else {
    # Fallback for MacOS/Linux
    ^open $path
  }
}

def "o which" [path: path = "."] {
  o (which gemini | get path.0 | path dirname)
}


# Extract content from multiple files in a directory for use with an LLM.
def extract_many [director: string, out: string = "output"] {
  if (which marker | is-empty) {
    error "marker not installed"
    return
  }

  marker $director --output_dir $out --redo_inline_math --disable_image_extraction --use_llm --gemini_api_key $env.GEMINI_API_KEY --gemini_model_name "gemini-3-pro-preview" --timeout 300 --max_retries 4
}

# Extract content from a single file for use with an LLM.
def extract [file: string, out: string = "output"] {
  if (which marker | is-empty) {
    error "marker not installed"
    return
  }

  marker_single $file --output_dir $out --redo_inline_math --disable_image_extraction --use_llm --gemini_api_key $env.GEMINI_API_KEY --gemini_model_name "gemini-3-flash-preview" --timeout 300 --max_retries 4
}

def "error" [msg: string] {
  print -e $"(ansi red_bold)Error:(ansi reset) ($msg)"
}

def "config git" [] {
  let git_config = $"($env.XDG_CONFIG_HOME? | default $"($env.HOME)/.config")/git/config"

  if ($git_config | path exists) {
    ^$env.EDITOR $git_config
  } else {
    print $"Error: Could not find git config at ($git_config)"
  }
}

def "config nvim" [] {
  let git_config = $"($env.XDG_CONFIG_HOME? | default $"($env.HOME)/.config")/nvim/init.lua"

  if ($git_config | path exists) {
    ^$env.EDITOR $git_config
  } else {
    print $"Error: Could not find git config at ($git_config)"
  }
}

def ai [prompt: string] {
  let full_prompt = $"Output as a single line. Write a nushell script that does: ($prompt)"
  let command = opencode run $full_prompt -m opencode/gemini-3-flash
  | into string
  | str trim

  $command | clip.exe

  print $command
}

def screenshot-local-path [
  screenshots_root: path
  url: string
] {
  let parsed = (
    $url
    | ansi strip
    | parse --regex '(?:^|/)\.screenshots/(?P<namespace>[^/]+)/(?P<hash>[0-9a-f]+)\.png$'
  )

  if ($parsed | is-empty) {
    null
  } else {
    $screenshots_root | path join ".screenshots" $parsed.0.namespace $"($parsed.0.hash).png"
  }
}

def screenshot-accept-local-references [
  screenshots_root: path
  log_path: path
] {
  let log = (open --raw $log_path | ansi strip)
  let failures = (
    $log
    | parse --regex 'expected:\s*(?:(?P<tag>[^\s:]+):)?(?P<expected>[0-9a-f]+)\s*\((?P<expectedUrl>[^)]*)\)\s*,\s*got:\s*(?P<actual>[0-9a-f]+)\s*\((?P<actualUrl>[^)]*)\)'
  )

  mut accepted = 0
  mut missing = 0
  mut seen = []

  for failure in $failures {
    let expected_path = (screenshot-local-path $screenshots_root $failure.expectedUrl)
    let actual_path = (screenshot-local-path $screenshots_root $failure.actualUrl)

    if ($expected_path == null) or ($actual_path == null) or ($expected_path in $seen) {
      continue
    }

    if not ($actual_path | path exists) {
      print --stderr $"Missing actual screenshot: ($actual_path)"
      $missing = ($missing + 1)
      continue
    }

    mkdir ($expected_path | path dirname)
    cp -f $actual_path $expected_path
    $seen = ($seen | append $expected_path)
    $accepted = ($accepted + 1)
  }

  {
    accepted: $accepted
    missing: $missing
    failures: ($failures | length)
  }
}

def screenshotSync [
  target?: path # Optional screenshot spec file or directory. Defaults to all screenshot tests.
] {
  if (which bash | is-empty) {
    error "screenshotSync requires bash so vitest output can stream while being logged"
    return
  }

  let repo_result = (^git rev-parse --show-toplevel | complete)

  if $repo_result.exit_code != 0 {
    error "screenshotSync must run inside a git repository"
    return
  }

  let repo_root = ($repo_result.stdout | str trim)
  let core_package_root = ($repo_root | path join "packages/core-packages/core")
  let is_core_monorepo = (($core_package_root | path join "package.json") | path exists)
  let screenshots_root = if $is_core_monorepo {
    $core_package_root
  } else {
    $repo_root
  }
  let test_targets = if $target == null {
    let tests_root = if $is_core_monorepo {
      "packages/core-packages/core/tests"
    } else {
      "tests"
    }

    [
      ($tests_root | path join "screenshotTests2d")
      ($tests_root | path join "screenshotTests3d")
    ]
  } else {
    let requested_path = ($target | path expand)

    if not ($requested_path | path exists) {
      error $"screenshotSync target not found: ($target)"
      return
    }

    let relative_target = (try { $requested_path | path relative-to $repo_root } catch { null })

    if $relative_target == null {
      error $"screenshotSync target must be inside repo: ($target)"
      return
    }

    [$relative_target]
  }

  let timestamp = (date now | format date "%Y%m%d-%H%M%S")
  let log_path = ($nu.temp-path | path join $"screenshotSync-($timestamp).log")

  print $"Running screenshot tests: ($test_targets | str join ' ')"
  print $"Log: ($log_path)"

  with-env {
    AGENT: "1"
    VITEST_HEADLESS: "true"
    VITEST_DISABLE_INLINE_REPORTS: "true"
  } {
    ^bash -c 'set -o pipefail
log_path="$1"
shift
cd "$1"
shift
test_mode="$1"
shift
if [ "$test_mode" = "core-monorepo" ]; then
  pnpm core:test "$@" 2>&1 | tee "$log_path"
else
  pnpm vitest --run --browser.headless --browser.ui=false "$@" 2>&1 | tee "$log_path"
fi
exit ${PIPESTATUS[0]}' bash $log_path $repo_root (if $is_core_monorepo { "core-monorepo" } else { "legacy" }) ...$test_targets
  }

  let test_exit_code = $env.LAST_EXIT_CODE
  let sync_result = (screenshot-accept-local-references $screenshots_root $log_path)

  print $"Accepted ($sync_result.accepted) local screenshot reference\(s\)"

  if $sync_result.missing > 0 {
    print --stderr $"Skipped ($sync_result.missing) missing actual screenshot\(s\)"
  }

  if ($test_exit_code != 0) and ($sync_result.accepted == 0) {
    error $"Screenshot tests failed and no local references were accepted. See ($log_path)"
  } else if $test_exit_code != 0 {
    print $"Initial run failed, but local references were accepted. Rerun screenshotSync to verify."
  }
}

def screenshotPull [url?: string] {
  # Default URL from clipboard (macOS: pbpaste) if not provided
  let url = if $url == null {
    (^pbpaste | str trim)
  } else {
    $url
  }

  # Find git repo root; if not in a git repo, exit with code 1
  let root = (try {
    (^git rev-parse --show-toplevel | str trim)
  } catch {
    exit 1
  })

  if ($root | str ends-with "arcgis-web-components") {
    ^pnpm --filter @arcgis/map-components test-update-hashes $url
  } else if ($root | str contains "arcgis-js-api") {
    ^pnpm updateScreenshotHashes $url
  } else {
    print --stderr $"Unsupported repo: ($root)"
    exit 1
  }
}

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

      # Hide short commands.
      # if ($env.LAST_COMMAND? != null and ($env.LAST_COMMAND | str length) < 6) {
      #   let escaped_cmd = ($env.LAST_COMMAND | str replace --all "'" "''")
      #   open $nu.history-path
      #   | query db $"DELETE FROM history WHERE command_line LIKE '($escaped_cmd)%'"
      #   hide-env LAST_COMMAND
      #   return;
      # }

      # Only keep the latest entry of a command.
      # if ($env.LAST_COMMAND? != null) {
      #   let pattern = ($env.LAST_COMMAND | str replace --all "'" "''")
      #   let history_db = $nu.history-path
      #
      #   let first_match = (
      #     open $history_db
      #     | query db $"SELECT id FROM history WHERE command_line = '($pattern)' ORDER BY id DESC LIMIT 1"
      #     | get 0?
      #   )
      #
      #   if ($first_match != null) {
      #     let id_to_delete = $first_match.id
      #
      #     open $history_db
      #     | query db $"DELETE FROM history WHERE command_line = '($pattern)' AND id > ($id_to_delete)"
      #   }
      #   hide-env LAST_COMMAND
      # }
    }
  ]
  # Avoid keeping track of invalid commands
  # command_not_found: [
  #   {
  #     original_open $nu.history-path
  #     | query db $"DELETE FROM history WHERE command_line LIKE '($env.LAST_COMMAND)%'"
  #   }
  # ]
}

# $env.config.keybindings ++= [
#   {
#     name: move_word_left
#     modifier: none
#     keycode: char_r
#     mode: [vi_insert vi_normal] # Apply to both modes
#     event: { edit: MoveWordLeft }
#   }
#   {
#     name: move_word_right
#     modifier: none
#     keycode: char_h
#     mode: [vi_insert vi_normal]
#     event: { edit: MoveWordRight }
#   }
#   {
#     name: move_left_one_char
#     modifier: none
#     keycode: char_n
#     mode: vi_normal
#     event: { edit: MoveLeft }
#   }
#   {
#     name: move_right_one_char
#     modifier: none
#     keycode: char_i
#     mode: vi_normal
#     event: { edit: MoveRight }
#   }
#   # No way to set this yet.
#   # {
#   #   name: enter_insert_mode
#   #   modifier: none
#   #   keycode: char_u
#   #   mode: vi_normal
#   #   event: { send: EnterViInsert }
#   #
#   # }
# ]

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
