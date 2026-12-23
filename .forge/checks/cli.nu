source lua-tests.nu

# Narrow collection by file before resolving names against mini.test's runtime cases.
def lua_files [scope: string, values: list<string>] {
  match $scope {
    all | filter => { fixture_file_list }
    file => {
      let relative = repository_relative $values.0
      let files = resolve_argument $relative
      if ($files | any {|file| not (is_fixture_path $file) }) {
        error make {msg: $"No Lua tests cover ($relative)"}
      }
      $files
    }
    package => {
      let directory = test_directory $values.0
      let roots = if $directory == null { named_area_directory_list $values.0 } else {
        mirrored_test_directory_list $directory
      }
      fixture_file_list | where {|file| $roots | any {|root| $file | str starts-with $"($root)/" } }
    }
    case => { adapter_files $values }
    _ => { error make {msg: $"Unknown Lua selection: ($scope)"} }
  }
}

# Resolve the entire request before starting any case. Overlapping filters share a run.
def lua_selection [cases: list, scope: string, values: list<string>] {
  if ($cases | is-empty) { error make {msg: 'No tests in the selected Lua partition'} }
  let ids = $cases | get id
  if $scope not-in [filter case] { return $ids }
  $values | each {|value|
    let matches = if $scope == 'case' { $ids | where {|id| $id == $value } } else {
      $ids | where {|id| $id =~ $value }
    }
    if ($matches | is-empty) { error make {msg: $"No Lua test matches ($scope): ($value)"} }
    $matches
  } | flatten | uniq | sort
}

def 'main lua-partition' [partition: string, scope: string = 'all', ...values: string] {
  if $partition not-in [host non-host] { error make {msg: 'Expected host or non-host'} }
  cd $repository_root
  let jobs = default_jobs
  let files = lua_files $scope $values
  let collected = adapter_collect (partition_files $files $partition) $jobs
  let selected = lua_selection (partition_cases $collected $partition) $scope $values
  let outcomes = run_fixture_list $selected $jobs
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
