export def wg [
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

export def --wrapped co [...args] {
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
        --no-auto-update
        --add-github-mcp-toolset pull_requests
        --add-github-mcp-toolset discussions
        --add-github-mcp-toolset actions
        ...$allowed_tool_args
        --deny-tool 'shell(git commit)'
        --deny-tool 'shell(git commit:*)'
        --deny-tool 'shell(az)'
        --deny-tool 'shell(az:*)'
        --deny-tool 'shell(azcopy)'
        --deny-tool 'shell(azcopy:*)'
        --add-dir '/Users/matt9222/Developer'
        --add-dir '/Users/matt9222/.cargo'
        --add-dir '/Users/matt9222/Developer/webgis/screenshots/'
        --add-dir '/Users/matt9222/config'
    ]
  ^copilot ...$copilot_args ...$args
}

export def "delete-all-history" [] {
  open $nu.history-path | query db "DELETE FROM history WHERE 1=1"
}

export def "trim-all" [width: int = 20] {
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

export def --env dev [] {
  cd $env.DEV_HOME
}

export def --env cfg [] {
  cd $env.XDG_CONFIG_HOME
}

export def --env www [] {
  cd $env.WWW_HOME
}

export def --env eng [] {
  cd D:/code/ferrous/
}

export def --env sdk [] {
  cd ($env.DEV_HOME | path join maps)
}

export def --env wasm [] {
  cd ($env.DEV_HOME | path join arcgis-maps-wasm)
}

export def --env agents [] {
  cd ($env.DEV_HOME | path join agents)
}

export def lst [len: int = 50] {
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

export def cat [file: path] {
  if (($file | path parse).extension | str lowercase) in ["toml", "json"] {
    open $file
  } else {
    bat -pP $file
  }
}

export def --env jp [] {
  let path = (^fd --type d --hidden --exclude .git | ^fzf --preview="" --height 40% --layout=reverse --border)
  if ($path != "") { cd $path }
}

export def o [path: path = "."] {
  if $nu.os-info.name == "windows" {
    ^explorer $path
  } else {
    # Fallback for MacOS/Linux
    ^open $path
  }
}

export def "o which" [path: path = "."] {
  o (which gemini | get path.0 | path dirname)
}


# Extract content from multiple files in a directory for use with an LLM.
export def extract_many [director: string, out: string = "output"] {
  if (which marker | is-empty) {
    error "marker not installed"
    return
  }

  marker $director --output_dir $out --redo_inline_math --disable_image_extraction --use_llm --gemini_api_key $env.GEMINI_API_KEY --gemini_model_name "gemini-3-pro-preview" --timeout 300 --max_retries 4
}

# Extract content from a single file for use with an LLM.
export def extract [file: string, out: string = "output"] {
  if (which marker | is-empty) {
    error "marker not installed"
    return
  }

  marker_single $file --output_dir $out --redo_inline_math --disable_image_extraction --use_llm --gemini_api_key $env.GEMINI_API_KEY --gemini_model_name "gemini-3-flash-preview" --timeout 300 --max_retries 4
}

export def "error" [msg: string] {
  print -e $"(ansi red_bold)Error:(ansi reset) ($msg)"
}

export def "config git" [] {
  edit-config git/config
}

export def "config nvim" [] {
  edit-config nvim/init.lua
}

def edit-config [relative: path] {
  let file = $env.XDG_CONFIG_HOME | path join $relative
  if not ($file | path exists) {
    print --stderr $"Could not find ($file)"
    return
  }
  ^$env.EDITOR $file
}

export def ai [prompt: string] {
  let full_prompt = $"Output as a single line. Write a nushell script that does: ($prompt)"
  let command = opencode run $full_prompt -m opencode/gemini-3-flash
  | into string
  | str trim

  $command | clip.exe

  print $command
}
