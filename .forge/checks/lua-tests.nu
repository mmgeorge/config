# The single runner for the Neovim Lua tests. Each plugin keeps them in `nvim/plugins/<plugin>/tests/`:
# unit tests under `tests/unit/` and integration tests under `tests/integration/`, both mirroring the
# plugin's source tree, and every test file ends in `.test.lua` and returns a `MiniTest.new_set()`.
# A unit test file runs as one shard. Status shares Neovim across selected host-free cases.
# Other integration cases run separately. Shards and cases run in parallel with bounded
# concurrency. A case still running after five seconds fails as a timeout, and the runner kills the
# whole process tree of a shard that outlives its one-minute limit. Tests that launch the Forge
# host assume `rust-build` has produced a current executable. `nu .forge/checks/lua-tests.nu --help`
# prints the selection forms and options documented on `main` below.
const repository_root = path self | path dirname | path dirname | path dirname
const runner_path = path self
const per_case_timeout = 5sec
# The limit for a whole shard, whatever its case count.
const minitest_shard_timeout = 1min
const startup_argument_list = [
  "--headless" "-i" "NONE" "-u" "NONE" "--cmd" "set rtp^=./nvim" "--cmd" "lua vim.loader.enable(false)"
]
# Every test process runs its file through this bootstrap. The runner clones the pinned mini.test
# commit once into a commit-named cache directory and puts it on each process's 'runtimepath'.
const minitest_shard_path = "nvim/plugins/forge/tests/support/minitest_shard.lua"
const minitest_repository = "https://github.com/nvim-mini/mini.test"
const minitest_commit = "0d0c3257cf799a6a1869fdb4bdda8f330bb63e03"

# A fixture entry is a repository path, optionally followed by `::case` naming one top-level case.
def split_fixture_entry [entry: string] {
  let separator_index = $entry | str index-of "::"
  if $separator_index < 0 {
    {path: $entry, case: null}
  } else {
    {path: ($entry | str substring 0..<$separator_index), case: ($entry | str substring ($separator_index + 2)..)}
  }
}

def repository_relative [entry: string] {
  let parts = split_fixture_entry $entry
  let relative = $parts.path | path expand | path relative-to $repository_root | str replace --all '\' '/'
  if $parts.case == null { $relative } else { $"($relative)::($parts.case)" }
}

# Forge uses integration cases. Other plugins can also keep mirrored unit files.
# Helpers and recorded payloads stay outside both discovery trees.
def is_unit_test_path [relative: string] {
  $relative =~ '^nvim/plugins/[^/]+(?:/lua/[^/]+)?/tests/unit/.+\.test\.lua$'
}

def is_integration_fixture_path [relative: string] {
  $relative =~ '^nvim/plugins/[^/]+(?:/lua/[^/]+)?/tests/integration/.+\.test\.lua$'
}

def is_fixture_path [relative: string] {
  (is_unit_test_path $relative) or (is_integration_fixture_path $relative)
}

def is_test_tree_path [relative: string] {
  $relative =~ '^nvim/plugins/[^/]+(?:/lua/[^/]+)?/tests/'
}

def fixture_file_list [] {
  glob nvim/plugins/{*,*/lua/*}/tests/{unit,integration}/**/*.test.lua
  | each {|file| repository_relative $file } | uniq | where {|file| is_fixture_path $file }
}

# A fixture's name, as accepted on the command line: its file name without `.test.lua`.
def fixture_name [relative: string] {
  $relative | path basename | str replace --regex '\.test\.lua$' ''
}

# Main modules use plugin-level tests. Auxiliary modules keep their own tests beside the source.
def source_layout [relative: string] {
  $relative | str replace --regex '^(nvim/plugins/[^/]+)/lua/(forge|cursor_picker|keyhelp)(/|$)' '$1$3'
}

# The unit test file that covers a source file, by mirroring its path under `tests/unit/`.
def unit_test_for_source [relative: string] {
  let parts = source_layout $relative | parse --regex '^nvim/plugins/(?<plugin>[^/]+(?:/lua/(?:github|rust_sidecar))?)/(?<source>.+)\.lua$'
  if ($parts | is-empty) or ($relative | str contains "/tests/") { return null }
  $"nvim/plugins/($parts.0.plugin)/tests/unit/($parts.0.source).test.lua"
}

# The top-level cases a test file declares as `T["name"] = ...` at column zero, which `path::name`
# selects.
def case_name_list [relative: string] {
  open --raw ($repository_root | path join $relative) | lines
  | parse --regex '^T\["(?<name>[^"]+)"\] = ' | get name
}

# Keep integration cases individually selectable before grouping them for execution.
def expand_cases [relative: string] {
  let names = case_name_list $relative
  if ($names | is-empty) { error make {msg: $"Not a mini.test file, because it declares no top-level T[\"name\"] case: ($relative)"} }
  if (is_unit_test_path $relative) { [$relative] } else { $names | each {|name| $"($relative)::($name)" } }
}

# Every test entry, with integration files expanded into their cases.
def all_fixture_list [] {
  fixture_file_list | each {|file| expand_cases $file } | flatten
}

# The test directories a directory selects. A directory inside a `tests/` tree selects itself. A
# source directory selects matching integration and unit directories where present.
# A plugin root selects its whole tests directory.
def mirrored_test_directory_list [directory: string] {
  if $directory == "nvim/plugins" { return ["nvim/plugins"] }
  if (is_test_tree_path $"($directory)/") { return [$directory] }
  let parts = source_layout $directory | parse --regex '^nvim/plugins/(?<plugin>[^/]+(?:/lua/(?:github|rust_sidecar))?)(?:/(?<source>.+))?$'
  if ($parts | is-empty) { return [] }
  let plugin_tests = $"nvim/plugins/($parts.0.plugin)/tests"
  let source = $parts.0.source
  if ($source | is-empty) { [$plugin_tests] } else { [$"($plugin_tests)/unit/($source)" $"($plugin_tests)/integration/($source)"] }
}

# A `--suite` or path argument that names a directory under `nvim/plugins`, normalized to its
# repository path; null for anything else.
def test_directory [value: string] {
  let relative = repository_relative $value | str trim --right --char '/'
  if ($relative =~ '^nvim/plugins(/|$)') and ($relative | path type) == "dir" { $relative } else { null }
}

# A suite name such as `status`, `lsp`, or `client`: the source area whose mirrored integration
# directory has that name, with its unit mirror.
def named_area_directory_list [name: string] {
  if not ($name =~ '^[a-z_]+$') { return [] }
  let candidates = glob nvim/plugins/{*,*/lua/*}/tests/integration/**/ | each {|directory| repository_relative $directory | str trim --right --char '/' }
  | where {|directory| ($directory | path basename) == $name }
  if ($candidates | length) != 1 { return [] }
  let integration = $candidates | first
  [$integration ($integration | str replace '/tests/integration/' '/tests/unit/')]
}

# Every default-run entry below any of the given directories, recursively.
def directory_fixture_list [directory_list: list<string>] {
  all_fixture_list | where {|entry|
    let path = (split_fixture_entry $entry).path
    $directory_list | any {|directory| $path | str starts-with $"($directory)/" }
  }
}

def suite_fixture_list [suite: string] {
  if $suite == "all" {
    all_fixture_list
  } else if not (named_area_directory_list $suite | is-empty) {
    directory_fixture_list (named_area_directory_list $suite)
  } else if (test_directory $suite) != null {
    directory_fixture_list (mirrored_test_directory_list (test_directory $suite))
  } else {
    error make {msg: $"Unknown Lua suite: ($suite)"}
  }
}

# The integration area that covers a source file: the nearest mirrored integration directory of
# the file's own directory or an ancestor, where a top-level module's area is the directory named
# after it. Null when the plugin has no such directory.
def integration_area_for_source [relative: string] {
  let parts = source_layout $relative | parse --regex '^nvim/plugins/(?<plugin>[^/]+(?:/lua/(?:github|rust_sidecar))?)/(?<source>.+)\.lua$'
  if ($parts | is-empty) { return null }
  let integration = $"nvim/plugins/($parts.0.plugin)/tests/integration"
  let segments = $parts.0.source | split row "/"
  let candidates = (($segments | length) - 1)..0 | each {|count|
    let directory = $segments | first ([$count 1] | math max) | str join "/"
    if $count == 0 { $"($integration)/($segments | first)" } else { $"($integration)/($directory)" }
  }
  $candidates | where {|directory| ($directory | path type) == "dir" } | get 0?
}

# Resolve an optional ::case against the selected test files. For a source without
# a mirrored unit file, use its nearest integration area.
def resolve_argument [argument: string] {
  let parts = split_fixture_entry $argument
  let directory = test_directory $parts.path
  if $directory != null {
    if $parts.case != null { error make {msg: $"A directory takes no case: ($argument)"} }
    return (directory_fixture_list (mirrored_test_directory_list $directory))
  }
  let paths = if ($parts.path | path exists) {
    let relative = repository_relative $parts.path
    let unit_test = unit_test_for_source $relative
    if (is_fixture_path $relative) or $unit_test == null {
      [$relative]
    } else if ($unit_test | path exists) {
      [$unit_test]
    } else {
      let area = integration_area_for_source $relative
      if $area == null { error make {msg: $"No Lua test area covers ($relative)"} }
      fixture_file_list | where {|file| $file | str starts-with $"($area)/" }
    }
  } else {
    let candidates = fixture_file_list | where {|file| (fixture_name $file) == $parts.path }
    if ($candidates | is-empty) { error make {msg: $"No Lua test, directory, or test name matches ($parts.path)"} }
    $candidates
  }
  if $parts.case == null { return $paths }
  let matching = $paths | where {|path| $parts.case in (case_name_list $path) }
  if ($matching | is-empty) { error make {msg: $"Unknown case: ($argument)"} }
  $matching | each {|path| $"($path)::($parts.case)" }
}


# Map changed repository paths to the fixtures that cover them. A changed test file runs itself. A
# changed Lua source file runs its mirrored unit test and its integration area, or its plugin's
# whole test directory when it has no area. Any other change runs every test.
def affected_fixture_list [path_list: list<string>] {
  $path_list | each {|file|
    if (is_fixture_path $file) {
      if ($file | path exists) { expand_cases $file } else { [] }
    } else if (is_test_tree_path $file) or not ($file =~ '^nvim/plugins/[^/]+/lua/[^/]+/.+\.lua$') {
      all_fixture_list
    } else {
      let unit_test = unit_test_for_source $file
      let mirrored = if $unit_test != null and ($unit_test | path exists) { expand_cases $unit_test } else { [] }
      let area = integration_area_for_source $file
      let plugin_tests = source_layout $file | str replace --regex '^(nvim/plugins/[^/]+(?:/lua/(?:github|rust_sidecar))?)/.*$' '$1/tests'
      let covering = if $area != null { directory_fixture_list [$area] } else if ($plugin_tests | path type) == "dir" { directory_fixture_list [$plugin_tests] } else { all_fixture_list }
      $covering | append $mirrored
    }
  } | flatten
}

def validate_fixture [entry: string] {
  let entry_relative = repository_relative $entry
  let relative = (split_fixture_entry $entry_relative).path
  if (is_test_tree_path $relative) and not (is_fixture_path $relative) {
    error make {msg: $"Support files are not independent test entrypoints: ($relative)"}
  }
  if not (is_fixture_path $relative) {
    error make {msg: $"Not a repository Lua test: ($entry)"}
  }
  if ($relative | path type) != "file" { error make {msg: $"Fixture does not exist: ($relative)"} }
  let case = (split_fixture_entry $entry_relative).case
  if $case != null and $case not-in (case_name_list $relative) {
    error make {msg: $"Unknown case: ($entry_relative)"}
  }
  $entry_relative
}

# Resolve a request into the sorted fixture list it names. Explicit arguments are test files,
# source files, directories, or test names unless `affected` marks them as changed repository
# paths.
def select_fixture_list [suite: string, path_list: list<string>, affected: bool] {
  let selected = if ($path_list | is-empty) {
    suite_fixture_list $suite
  } else if $affected {
    affected_fixture_list ($path_list | each {|entry| repository_relative $entry } | uniq)
  } else {
    $path_list | each {|argument| resolve_argument $argument } | flatten
  }
  if ($selected | is-empty) { error make {msg: "No retained Lua fixtures cover this selection"} }
  $selected | each {|entry| if ($entry | str contains "::") { [$entry] } else { expand_cases $entry } } | flatten | uniq
  | each {|entry| validate_fixture $entry } | sort
}

# Narrow a selection to the cases whose `path::case` entry matches `pattern`, a regular expression.
# A unit file whose every case matches stays one shard; otherwise each matching case runs alone, so
# a filter never runs a case it does not name.
def filter_case_list [test_list: list<string>, pattern: string] {
  $test_list | each {|entry|
    if ($entry | str contains "::") {
      if ($entry =~ $pattern) { [$entry] } else { [] }
    } else {
      let case_list = case_name_list $entry | each {|name| $"($entry)::($name)" }
      let matching = $case_list | where {|candidate| $candidate =~ $pattern }
      if ($matching | length) == ($case_list | length) { [$entry] } else { $matching }
    }
  } | flatten
}

# The pinned mini.test checkout, cloned on first use. A clone goes to a private pending directory
# and is renamed into place, so concurrent runners never observe a partial checkout.
def minitest_checkout [] {
  let cache_root = $nu.cache-dir | path dirname | path join "forge-lua-tests"
  let checkout = $cache_root | path join $"mini.test-($minitest_commit)"
  if ($checkout | path join "lua/mini/test.lua" | path exists) { return $checkout }
  mkdir $cache_root
  let pending = $cache_root | path join $"pending-($nu.pid)"
  rm -rf $pending
  let clone = ^git clone --quiet --filter=blob:none $minitest_repository $pending | complete
  let checkout_result = if $clone.exit_code == 0 { ^git -C $pending checkout --quiet --detach $minitest_commit | complete } else { $clone }
  if $checkout_result.exit_code != 0 {
    rm -rf $pending
    error make {msg: $"Could not fetch mini.test ($minitest_commit): ($checkout_result.stderr | str trim)"}
  }
  try { mv $pending $checkout } catch { rm -rf $pending }
  if not ($checkout | path join "lua/mini/test.lua" | path exists) { error make {msg: $"mini.test checkout is incomplete: ($checkout)"} }
  $checkout
}

def publish_record [value: record, target_path: path] {
  let pending_path = $"($target_path).pending"
  $value | to json --raw | save --force $pending_path
  mv --force $pending_path $target_path
}

# Evaluate the shared deadline from caller-supplied time, including a stalled unit case.
def fixture_expired [started: datetime, phase_started: datetime, now: datetime] {
  $now - $phase_started >= $per_case_timeout or $now - $started >= $minitest_shard_timeout
}

# Every live process below `root_pid`, deepest first, from a single process-table snapshot.
def descendant_pid [root_pid: int] {
  let process_table = ps | select pid ppid
  mut frontier = [$root_pid]
  mut descendant_list = []
  while not ($frontier | is-empty) {
    let child_list = $process_table | where {|row| $row.ppid in $frontier and $row.pid != $root_pid and $row.pid not-in $descendant_list } | get pid
    $descendant_list = $descendant_list | append $child_list
    $frontier = $child_list
  }
  $descendant_list | reverse
}

def live_pid_list [candidate_list: list<int>] {
  let live = ps | get pid
  $candidate_list | where {|candidate| $candidate in $live }
}

# Kill one process by id. Both platforms report "no such process" with a nonzero status (taskkill
# returns 128), and a process that already exited is the outcome the kill wanted, so liveness
# after the attempt decides success rather than the status.
def kill_process [process_id: int] {
  if $nu.os-info.family == "windows" {
    ^pwsh -NoProfile -NonInteractive -File ($repository_root | path join '.forge/checks/stop-test-process.ps1') $process_id | complete | ignore
  } else {
    ^kill -KILL ($process_id | into string) | complete | ignore
  }
}

# Kill the worker and every process below it. The worker is the runner's own child, so the kill
# never reaches processes another run started. Each pass snapshots the live tree before killing
# it, because a dead parent drops its children from the parent-id chain, and repeats until the
# whole snapshot is gone.
def terminate_owned_tree [pid: int] {
  mut survivor_list = [$pid]
  mut attempt = 0
  while not ($survivor_list | is-empty) and $attempt < 5 {
    let tree = ($survivor_list | each {|root| descendant_pid $root } | flatten) | append $survivor_list | uniq
    for process_id in (live_pid_list $tree) { kill_process $process_id }
    sleep 50ms
    $survivor_list = live_pid_list $tree
    $attempt += 1
  }
  if ($survivor_list | is-empty) {
    {method: "process tree kill", exit_status: 0, stderr: ""}
  } else {
    {method: "process tree kill", exit_status: 1, stderr: $"Still running: ($survivor_list | str join ', ')"}
  }
}

# Run one fixture under the deadline. A child Nushell worker publishes its PID, runs Neovim with
# output redirected to files, and publishes the exit status, so a timeout can kill the tree and
# still report the output written so far.
#
# The outer worker watches case-start records independently of Neovim's event loop. Startup,
# each case (including teardown), and collection all receive the same five-second deadline.
def run_fixture [test: string, setup_list: list<string>, minitest_directory: string, events_path: string = "", collect_path: string = "", names: list<string> = []] {
  let scratch_directory = mktemp -d
  let spec_path = $scratch_directory | path join "spec.json"
  let result_path = $scratch_directory | path join "result.json"
  let pid_path = $scratch_directory | path join "worker.json"
  let output_path = $scratch_directory | path join "output.txt"
  let progress_path = $scratch_directory | path join "progress.json"
  let setup_argument_list = $setup_list | each {|statement| ["--cmd" $"lua ($statement)"] } | flatten
  let fixture = split_fixture_entry $test
  let case_argument_list = if $fixture.case == null { $names } else { [$fixture.case] }
  let script_argument_list = [
    "--cmd" $"set rtp^=($minitest_directory | str replace --all '\' '/')" "-l" $minitest_shard_path $fixture.path
  ]
  let command = ["nvim"] | append $startup_argument_list | append $setup_argument_list | append $script_argument_list | append $case_argument_list
  {command: $command, output_path: $output_path, events_path: $events_path, collect_path: $collect_path, progress_path: $progress_path} | to json --raw | save --force $spec_path
  let started = date now
  job spawn {
    try {
      run-external $nu.current-exe "--no-config-file" $runner_path "worker" $spec_path $result_path $pid_path | complete | ignore
    } catch { null }
  } | ignore
  mut worker_result: any = null
  mut progress: any = null
  mut phase_started = $started
  while $worker_result == null {
    let latest = try { open $progress_path } catch { null }
    if $latest != null and $latest != $progress {
      $progress = $latest
      if $fixture.case == null { $phase_started = date now }
    }
    if (fixture_expired $started $phase_started (date now)) { break }
    if ($result_path | path exists) {
      $worker_result = try { open $result_path } catch {|failure|
        {exit_code: 127, failure: $"Worker result is unreadable: ($failure.msg)"}
      }
    } else {
      sleep 20ms
    }
  }
  # The worker can publish its result between the last poll and the deadline, so read it once
  # more before declaring a timeout; a fixture that finished in time must not be killed.
  if $worker_result == null and ($result_path | path exists) {
    $worker_result = try { open $result_path } catch {|failure|
      {exit_code: 127, failure: $"Worker result is unreadable: ($failure.msg)"}
    }
  }
  let elapsed = (date now) - $started
  let outcome = if $worker_result != null {
    let fixture_output = try { open --raw $output_path | ansi strip } catch { "" }
    let fixture_error = $fixture_output =~ 'E[0-9]{3,}: (Lua chunk|Error executing lua|Vim)'
    let exit_status = if $worker_result.exit_code == 0 and $fixture_error { 1 } else { $worker_result.exit_code }
    let failure = $worker_result.failure? | default ""
    {state: (if $exit_status == 0 { "passed" } else if $exit_status == 124 { "timed_out" } else { "failed" }), exit_status: $exit_status, output: ($fixture_output + $failure)}
  } else {
    let worker_pid = try { open $pid_path | get pid | into int } catch { null }
    let termination = if $worker_pid == null {
      {method: "unavailable", exit_status: 127, stderr: "Worker PID was not published"}
    } else {
      terminate_owned_tree $worker_pid
    }
    let fixture_output = try { open --raw $output_path | ansi strip } catch { "" }
    let note = $"Timed out after ($per_case_timeout) in ($progress.case? | default $test); killed the process tree with ($termination.method), status ($termination.exit_status). ($termination.stderr)"
    {state: "timed_out", exit_status: 124, output: ($fixture_output + "\n" + $note)}
  }
  # Jobs remove themselves after the external exits. `job kill` holds Nushell's shared jobs
  # mutex while invoking the platform killer, which can freeze every other worker's deadline.
  try { rm -rf $scratch_directory } catch { null }
  $outcome | merge {test: $test, command: $command, elapsed: $elapsed}
}

def format_outcome [outcome: record] {
  let label = match $outcome.state { "passed" => "PASS   ", "failed" => "FAIL   ", _ => "TIMEOUT" }
  let seconds = $outcome.elapsed / 1sec | math round --precision 3
  let heading = $"($label) ($seconds | fill --alignment right --width 7)s  ($outcome.test)"
  if $outcome.state == "passed" { $heading } else {
    let detail = $outcome.output | str trim | lines | each {|line| $"    ($line)" } | str join "\n"
    $"($heading)\n    exit status ($outcome.exit_status): ($outcome.command | str join ' ')\n($detail)"
  }
}

def fixture_shards [entries: list<string>] {
  let file = "nvim/plugins/forge/tests/integration/views/status/status.test.lua"
  let status = $entries | where {|entry| $entry | str starts-with $"($file)::" }
  let shared = if ($status | length) > 1 {
    let host = case_requirements $file | where requires_host | get id
    $status | where {|entry| $entry not-in $host }
  } else { [] }
  let separate = $entries | where {|entry| $entry not-in $shared } | each {|entry|
    {fixture: $entry, remaining: [$entry], names: []}
  }
  if ($shared | is-empty) { return $separate }
  let names = $shared | each {|id| (split_fixture_entry $id).case }
  $separate | append {fixture: $file, remaining: $shared, names: $names}
}

def run_fixture_list [test_list: list<string>, jobs: int, setup_list: list<string> = []] {
  cd $repository_root
  # Fetch mini.test before the shards start, so parallel shards never race to clone it.
  let minitest_directory = minitest_checkout
  let outcome_list = fixture_shards $test_list | par-each --threads $jobs {|test|
    let outcome = run_fixture $test.fixture $setup_list $minitest_directory "" "" $test.names
    print (format_outcome $outcome)
    $outcome
  }
  let failed = $outcome_list | where state != "passed"
  let timed_out = $outcome_list | where state == "timed_out"
  print ""
  print "Slowest fixtures:"
  $outcome_list | sort-by elapsed --reverse | first 10 | each {|outcome|
    print $"  ($outcome.elapsed / 1sec | math round --precision 3)s  ($outcome.test)"
  } | ignore
  if not ($failed | is-empty) {
    print ""
    print "Failed fixtures:"
    $failed | sort-by test | each {|outcome| print $"  ($outcome.state)  ($outcome.test)" } | ignore
  }
  print $"Lua tests: ($outcome_list | length) run, (($outcome_list | length) - ($failed | length)) passed, ($failed | length) failed, including ($timed_out | length) timed out."
  $outcome_list
}

def default_jobs [] {
  [((sys cpu | length) / 6 | math floor) 1] | math max
}

# Run Forge Lua tests in parallel, each case under a five-second deadline.
#
# Positional arguments select tests; with none, `--suite` selects them. Each argument is one of:
#   a test file        nvim/plugins/forge/tests/integration/client/client.test.lua
#   a test name        client selects every file named client.test.lua
#   one case           client::publication_replay, or a test file path followed by ::case
#   a source file      nvim/plugins/forge/lua/forge/client.lua selects its integration area
#   a directory        nvim/plugins/forge/lua/forge/lsp selects the matching test directories
#                      or any directory under a plugin's tests/
# `--filter` then keeps only the cases whose `path::case` entry matches a regular expression, so
# `--filter rename` runs every case whose file or case name mentions renaming, and
# `client --filter queue` runs only the queue cases of the client test files. Unit files run as one shard unless the filter excludes
# some of their cases. `--list` prints the resolved selection as JSON instead of running it.
#
# Examples:
#   nu .forge/checks/lua-tests.nu                                     every test
#   nu .forge/checks/lua-tests.nu client::publication_replay             one case
#   nu .forge/checks/lua-tests.nu --suite status                      a source area's unit and integration tests
#   nu .forge/checks/lua-tests.nu --filter 'harper|wordlist'          every matching case in the repository
#   nu .forge/checks/lua-tests.nu --affected nvim/plugins/forge/lua/forge/client.lua  tests covering changed paths
#   nu .forge/checks/lua-tests.nu --lua "vim.g.forge_test_language = 'rust'" buffer  setup before each test
def main [
  ...test_path: string  # Test files, source files, directories, test names, or name::case; changed paths with --affected
  --suite: string = "all"  # all, a source area such as status, or a directory under nvim/plugins
  --affected  # Treat the paths as changed repository paths and run the tests that cover them
  --filter: string  # Regular expression a case's path::case entry must match to run
  --jobs: int  # Maximum concurrent fixtures; defaults to a sixth of the logical CPUs
  --list  # Print the selected fixtures as JSON without running them
  --lua: string  # Lua each fixture runs before loading, such as "vim.g.forge_test_language = 'rust'"
] {
  cd $repository_root
  let setup_list = if $lua == null { [] } else { [$lua] }
  let selected = select_fixture_list $suite $test_path $affected
  let test_list = if $filter == null { $selected } else { filter_case_list $selected $filter }
  if ($test_list | is-empty) { error make {msg: $"No selected case matches the filter: ($filter)"} }
  if $list {
    print ({suite: $suite, fixtures: $test_list} | to json --raw)
    return
  }
  let outcome_list = run_fixture_list $test_list ($jobs | default (default_jobs)) $setup_list
  if ($outcome_list | any {|outcome| $outcome.state != "passed" }) { exit 1 }
}

# Internal: run one fixture's Neovim process for run_fixture.
def "main worker" [spec_path: path, result_path: path, pid_path: path] {
  publish_record {pid: $nu.pid} $pid_path
  cd $repository_root
  let spec = open $spec_path
  let program = $spec.command | first
  let argument_list = $spec.command | skip 1
  let worker_result = try {
    mut variables = {}
    if ($spec.events_path? | default "") != "" { $variables = $variables | insert FORGE_TEST_EVENTS $spec.events_path }
    if ($spec.collect_path? | default "") != "" { $variables = $variables | insert FORGE_TEST_COLLECT $spec.collect_path }
    $variables = $variables | insert FORGE_TEST_PROGRESS $spec.progress_path
    with-env $variables { run-external $program ...$argument_list o+e> $spec.output_path }
    {exit_code: 0}
  } catch {|failure|
    {exit_code: ($env.LAST_EXIT_CODE? | default 127), failure: (if ($env.LAST_EXIT_CODE? | default 0) == 0 { $failure.msg } else { "" })}
  }
  publish_record $worker_result $result_path
}

# Append one flushed event through the adapter's single main-thread writer.
def adapter_emit [target: path, event: record] {
  ($event | to json --raw) + "\n" | save --append $target
}

# Case-local host markers keep static discovery and runtime selection in the same partition.
def case_requirements [file: string] {
  let rows = open --raw ($repository_root | path join $file) | lines
  $rows | enumerate | each {|row|
    let parsed = $row.item | parse --regex '^T\["(?<name>[^"]+)"\] = '
    if ($parsed | is-empty) { null } else {
      let requires_host = $row.index > 0 and ($rows | get ($row.index - 1) | str trim) == '-- requires-forge-host'
      {id: $"($file)::($parsed.0.name)", parent: $file, label: $parsed.0.name, case: true, name: $parsed.0.name, path: $file, line: ($row.index + 1), requires_host: $requires_host}
    }
  } | compact
}

# Approximate source metadata; only runtime collection establishes exact membership.
def adapter_cases [file: string] {
  case_requirements $file | reject requires_host
}

# Select disjoint case inventories without executing test bodies or hooks.
def partition_cases [cases: list, partition: string] {
  if $partition == "all" { return $cases }
  $cases | group-by path | transpose file cases | each {|group|
    let host_names = case_requirements $group.file | where requires_host | get name
    $group.cases | where {|item| ($item.name in $host_names) == ($partition == "host") }
  } | flatten
}

# Avoid collecting files whose statically declared cases all belong to the other check.
def partition_files [files: list<string>, partition: string] {
  if $partition == "all" { return $files }
  $files | where {|file|
    let requirements = case_requirements $file
    ($requirements | is-empty) or ($requirements | any {|item| $item.requires_host == ($partition == "host") })
  }
}

# Include every ancestor so opaque group IDs round-trip through Harness coverage validation.
def adapter_items [cases: list, files: list<string> = []] {
  mut items = $cases
  for file in ($cases | get path | append $files | uniq) {
    let parent = $file | path dirname | str replace --all '\' '/'
    $items = $items | append {id: $file, parent: $parent, label: ($file | path basename), case: false, path: $file}
    mut directory = $parent
    loop {
      let root = $directory =~ '^nvim/plugins/[^/]+(?:/lua/[^/]+)?/tests$'
      let next = $directory | path dirname | str replace --all '\' '/'
      let node = {id: $directory, label: ($directory | path basename), case: false}
      $items = $items | append (if $root { $node } else { $node | insert parent $next })
      if $root { break }
      $directory = $next
    }
  }
  $items | uniq-by id
}

# Adapter IDs are file/directory paths or file::entry; names are resolved by collection,
# never by the approximate source scanner used by the people-facing CLI.
def adapter_files [ids: list<string>] {
  let defaults = fixture_file_list
  if ($ids | is-empty) { return $defaults }
  $ids | each {|id|
    let file = (split_fixture_entry $id).path
    if ($file =~ '^nvim/plugins/[^/]+(?:/lua/[^/]+)?/tests/.+\.test\.lua$') and not ($file | split row '/' | any {|part| $part == '..' }) and ($file | path type) == 'file' {
      [$file]
    } else {
      $defaults | where {|candidate| $candidate | str starts-with $"($file)/" }
    }
  } | flatten | uniq | sort
}

# The same affected-file policy as the human runner, without expanding names statically.
def adapter_affected_files [paths: list<string>] {
  let defaults = fixture_file_list
  $paths | each {|file|
    if (is_fixture_path $file) {
      if ($file | path type) == 'file' { [$file] } else { [] }
    } else if (is_test_tree_path $file) or not ($file =~ '^nvim/plugins/[^/]+/lua/[^/]+/.+\.lua$') {
      $defaults
    } else {
      let unit = unit_test_for_source $file
      let units = if $unit != null and ($unit | path type) == 'file' { [$unit] } else { [] }
      let area = integration_area_for_source $file
      let directory = if $area != null { $area } else { source_layout $file | str replace --regex '^(nvim/plugins/[^/]+(?:/lua/(?:github|rust_sidecar))?)/.*$' '$1/tests' }
      $defaults | where {|candidate| $candidate | str starts-with $"($directory)/" } | append $units
    }
  } | flatten | uniq | sort
}

# Collection uses the ordinary owned/deadlined worker but exits before test execution.
def adapter_collect [files: list<string>, jobs: int] {
  if ($files | is-empty) { return [] }
  let minitest = minitest_checkout
  let scratch = mktemp -d
  let collected = try {
    $files | enumerate | par-each --threads $jobs {|entry|
      let result = $scratch | path join $"($entry.index).json"
      let outcome = run_fixture $entry.item [] $minitest "" $result
      if $outcome.state != 'passed' {
        error make {msg: $"Collection failed for ($entry.item): ($outcome.output)"}
      }
      let locations = adapter_cases $entry.item
      open $result | each {|item|
        let location = $locations | where name == $item.name
        if ($location | length) == 1 { $item | insert line $location.0.line } else { $item }
      }
    } | flatten | sort-by id
  } catch {|failure|
    rm -rf $scratch
    error make {msg: $failure.msg}
  }
  rm -rf $scratch
  $collected
}

def adapter_matches [item: record, ids: list<string>] {
  let file = $item.path? | default ''
  $ids | any {|id| $item.id == $id or $file == $id or ($file | str starts-with $"($id)/") }
}

# Forward only complete shard records; a later poll retains any partial final line.
def adapter_drain [worker: record, target: path] {
  let records = if ($worker.events | path exists) {
    let content = open --raw $worker.events
    let rows = $content | split row "\n"
    if ($content | str ends-with "\n") { $rows | where {|line| $line != "" } } else { $rows | drop 1 }
  } else { [] }
  mut updated = $worker
  for line in ($records | skip $worker.seen) {
    let event = $line | from json
    adapter_emit $target $event
    if $event.event == "finished" { $updated.remaining = $updated.remaining | where {|id| $id != $event.id } }
  }
  $updated.seen = $records | length
  $updated
}

# A worker may exit before the reporter starts every selected case.
def adapter_finish [worker: record, outcome: record, target: path] {
  let message = if $outcome.state == "passed" {
    "Test process exited successfully without reporting a terminal result"
  } else {
    $"Test process ($outcome.state), exit ($outcome.exit_status)"
  }
  for id in $worker.remaining {
    adapter_emit $target {event: "finished", id: $id,
      status: (if $outcome.state == "timed_out" { "timed_out" } else { "failed" }),
      failures: [{message: $message}]}
  }
}

# Run ordinary shard workers while the main thread alone publishes adapter events.
def adapter_run [request: record, jobs: int, partition: string = "all"] {
  let ids = $request.select.ids? | default []
  let affected = $request.select.affected? | default []
  let all = ($ids | is-empty) and ($affected | is-empty)
  let changed = adapter_affected_files $affected
  let files = if $all { fixture_file_list } else {
    let explicit = if ($ids | is-empty) { [] } else { adapter_files $ids }
    $explicit | append $changed | uniq | sort
  }
  let collected = try { adapter_collect (partition_files $files $partition) $jobs } catch {|failure|
    adapter_emit $request.events {event: "error", message: $failure.msg}
    return 1
  }
  let selected = $collected | where {|item| $all or $item.path in $changed or (adapter_matches $item $ids) }
  let cases = partition_cases $selected $partition
  let fixtures = $cases | group-by path | transpose file cases | each {|group|
    let whole_file = ($group.cases | length) == ($collected | where path == $group.file | length)
    if (is_unit_test_path $group.file) and $whole_file {
      [{fixture: $group.file, remaining: ($group.cases | get id), names: []}]
    } else {
      fixture_shards ($group.cases | get id)
    }
  } | flatten | sort-by fixture
  let widened = $affected | where {|file| (is_test_tree_path $file) and not (is_fixture_path $file) or not ($file =~ '^nvim/plugins/[^/]+/lua/[^/]+/.+\.lua$') }
  mut plan = {event: "plan", cases: ($cases | get id), items: (adapter_items $cases)}
  if not ($widened | is-empty) { $plan = $plan | insert widened $"Shared test infrastructure changed: ($widened | str join ', ')" }
  adapter_emit $request.events $plan
  if ($fixtures | is-empty) {
    adapter_emit $request.events {event: "complete"}
    return 0
  }
  let minitest = minitest_checkout
  let scratch = mktemp -d
  mut pending = $fixtures
  mut workers = []
  mut failed = false
  mut ordinal = 0
  while not ($pending | is-empty) or not ($workers | is-empty) {
    while ($workers | length) < $jobs and not ($pending | is-empty) {
      let selected = $pending | first
      let fixture = $selected.fixture
      $pending = $pending | skip 1
      let events = $scratch | path join $"($ordinal).events"
      let result = $scratch | path join $"($ordinal).json"
      $ordinal += 1
      job spawn {
        let outcome = run_fixture $fixture [] $minitest $events "" $selected.names
        publish_record $outcome $result
      } | ignore
      $workers = $workers | append {fixture: $fixture, events: $events, result: $result, seen: 0, remaining: $selected.remaining}
    }
    mut active = []
    for worker in $workers {
      mut current = adapter_drain $worker $request.events
      if ($current.result | path exists) {
        let outcome = open $current.result
        $current = adapter_drain $current $request.events
        if $outcome.output != "" { adapter_emit $request.events {event: "output", text: $outcome.output} }
        if $outcome.state != "passed" or not ($current.remaining | is-empty) {
          $failed = true
          adapter_finish $current $outcome $request.events
          let reason = if $outcome.state == "passed" {
            "exited without terminal case results"
          } else {
            $"($outcome.state), exit ($outcome.exit_status)"
          }
          adapter_emit $request.events {event: "error", message: $"($current.fixture): ($reason)"}
        }
      } else { $active = $active | append $current }
    }
    $workers = $active
    if not ($workers | is-empty) { sleep 20ms }
  }
  adapter_emit $request.events {event: "complete"}
  rm -rf $scratch
  if $failed { 1 } else { 0 }
}

# Protocol mode requires `nu --stdin` so $in contains the request until EOF.
def "main adapter" [--jobs: int, --partition: string = "all"] {
  let request = $in | from json
  if $request.version != 1 { error make {msg: "Unsupported check adapter protocol version"} }
  if $partition not-in ["all" "host" "non-host"] { error make {msg: $"Unknown Lua test partition: ($partition)"} }
  let concurrency = $jobs | default (default_jobs)
  if $concurrency < 1 { error make {msg: "Adapter jobs must be positive"} }
  cd $repository_root
  match $request.op {
    "discover" => {
      let within = $request.within? | default []
      let paths = $request.files? | default []
      let candidates = if ($within | is-empty) {
        fixture_file_list | append (if ($paths | is-empty) { [] } else { adapter_files $paths }) | uniq
      } else { adapter_files $within }
      let mode = $request.mode? | default 'static'
      # Resolve item identity before intersecting source files. Otherwise a known
      # group with no matching files is indistinguishable from an unknown ID.
      let inventory = if $mode == 'exact' { adapter_collect $candidates $concurrency } else if $mode == 'static' {
        $candidates | each {|file| adapter_cases $file } | flatten
      } else { error make {msg: $"Unknown discovery mode: ($mode)"} }
      let cases = partition_cases $inventory $partition
      let items = adapter_items $cases (partition_files $candidates $partition)
      for id in $within {
        if not ($id in ($items | get id)) { error make {msg: $"Unknown discovery item: ($id)"} }
      }
      let selected = $items | where {|item|
        (($within | is-empty) or (adapter_matches $item $within)) and (($paths | is-empty) or ($item.path? in $paths))
      }
      # Retain requested anchors for Harness to validate even when the intersection
      # is empty; its final scope pass removes these nonmatching metadata nodes.
      mut pending = $selected | get id | append $within | uniq
      mut included = []
      while not ($pending | is-empty) {
        let id = $pending | first
        $pending = $pending | skip 1
        if $id in $included { continue }
        $included = $included | append $id
        let item = $items | where id == $id | first
        if $item.parent? != null { $pending = $pending | append $item.parent }
      }
      {items: ($items | where {|item| $item.id in $included }), mode: $mode} | to json --raw | save --force $request.result
    }
    "run" => {
      let code = adapter_run $request $concurrency $partition
      if $code != 0 { exit $code }
    }
    _ => { adapter_emit $request.events {event: "unsupported"} }
  }
}
