# Run standalone LuaLS with logs outside the checkout.
def main [server: string, logpath: path] {
  let workspace = pwd | path expand
  let logpath = $logpath | path expand
  let workspace_parts = $workspace | path split
  let log_parts = $logpath | path split
  if ($log_parts | take ($workspace_parts | length)) == $workspace_parts {
    error make {msg: "Use a LuaLS log directory outside the workspace"}
  }
  let standalone_names = [lua-language-server lua-language-server.exe]
  let executable = if ($server | path exists) {
    $server | path expand
  } else {
    which --all $server | get path | where {|candidate| ($candidate | path basename) in $standalone_names }
      | get 0? | default ''
  }
  if ($executable | path basename) not-in $standalone_names {
    error make {msg: "Select a standalone lua-language-server executable"}
  }
  mkdir $logpath
  let editor = (^nvim --clean --headless -i NONE
    -c 'lua io.write(vim.json.encode({api = vim.api.nvim_get_runtime_file("lua/vim/_meta/api.gen.lua", false)[1], data = vim.fn.stdpath("data")}))'
    -c qa | complete)
  if $editor.exit_code != 0 {
    error make {msg: $"Could not locate Neovim's Lua libraries: ($editor.stderr | str trim)"}
  }
  let editor_paths = $editor.stdout | from json
  if $editor_paths.api? == null {
    error make {msg: "Neovim's installed Lua API definitions are missing"}
  }
  let runtime = $editor_paths.api | path dirname --num-levels 4
  let plugins = [blink.cmp render-markdown.nvim snacks.nvim nui.nvim luvit-meta/library]
    | each {|plugin| [$editor_paths.data lazy $plugin] | path join }
    | where {|path| $path | path exists }
  let config = open ([$workspace nvim .luarc.json] | path join)
  let search_path = ($config.runtime.path? | default ['?.lua' '?/init.lua'])
    | prepend ['lua/?.lua' 'lua/?/init.lua']
    | uniq
  let libraries = ($config.workspace.library? | default [])
    | append ([$runtime ([$workspace nvim lua] | path join)] | append $plugins)
    | uniq
  let check_config = $logpath | path join 'forge.luarc.json'
  $config | upsert runtime.path $search_path | upsert workspace.library $libraries
    | to json | save --force $check_config
  ^$executable --check nvim/plugins/forge/lua/forge --configpath $check_config --logpath $logpath
}
