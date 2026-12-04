source lua-tests.nu

# Run one Lua partition without requiring a Forge event stream.
def 'main lua-partition' [partition: string, file?: string] {
  if $partition not-in [host non-host] { error make {msg: 'Expected host or non-host'} }
  cd $repository_root
  let jobs = default_jobs
  let files = if $file == null { fixture_file_list } else {
    let relative = repository_relative $file
    if not (is_fixture_path $relative) or not ($relative | path exists) {
      error make {msg: $"Not a Lua test file: ($file)"}
    }
    [$relative]
  }
  let collected = adapter_collect (partition_files $files $partition) $jobs
  let selected = partition_cases $collected $partition
  if ($selected | is-empty) { error make {msg: 'No tests in the selected Lua partition'} }
  let outcomes = run_fixture_list ($selected | get id) $jobs
  if ($outcomes | any {|outcome| $outcome.state != 'passed' }) { exit 1 }
}

# Keep the LuaLS runtime files outside the workspace without taking caller inputs.
def 'main luals' [] {
  cd $repository_root
  let scratch = mktemp -d
  let script = $repository_root | path join .forge checks lua-language-check.nu
  let code = try {
    ^$nu.current-exe --no-config-file $script lua-language-server $scratch
    0
  } catch {|failure|
    print --stderr $failure.msg
    1
  }
  rm -r $scratch
  exit $code
}
