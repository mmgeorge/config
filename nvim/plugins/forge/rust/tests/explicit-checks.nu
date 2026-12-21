# Exercise explicit checks against a disposable workspace and the built host.
use std/assert
use ../../../../.forge/checks/adapter-integration.nu [host_start host_initialize host_request host_tool host_stopped tool_snapshot check_start]
const repo = path self | path dirname | path dirname | path dirname | path dirname | path dirname

def --env invoke [name: string, arguments: record] {
  tool_snapshot (host_tool $name $arguments)
}

def --env invoke_ok [name: string, arguments: record] {
  let response = invoke $name $arguments
  assert equal $response.outcome.kind 'succeeded' $response.output
  $response.output | from json
}

def --env run_check [name: string, operation: string, select: record] {
  let started = invoke_ok check_run {check: $name, operation: $operation, select: $select}
  host_request session.active.check.status {run_id: $started.run_id, wait_for_completion: true}
}

def main [] {
  let scratch = mktemp -d | path expand
  let workspace = $scratch | path join workspace
  mkdir $workspace
  let legacy = $workspace | path join '.forge.json'
  {checks: {}, other: 'keep'} | to json | save $legacy
  let executable = $repo | path join nvim rust forge target debug (if $nu.os-info.name == windows { 'forge.exe' } else { 'forge' })
  host_start $executable $scratch
  try {
    host_initialize
    let session = host_request session.initialize {workspace: $workspace, data_root: ($scratch | path join data), client_id: 'explicit-checks', provider: {kind: 'mock', command: ['mock']}}
    $env.FORGE_ADAPTER_HOST.session = $session.session.id
    let old_text = open --raw $legacy
    for request in [
      [tool, arguments];
      [check_definition_list {}]
      [check_definition_details {check: missing}]
      [check_run {check: missing, operation: run, select: {type: all}}]
      [check_status {run_id: missing}]
      [check_detail {run_id: missing}]
      [check_cancel {run_id: missing}]
    ] {
      let old = invoke $request.tool $request.arguments
      assert ($old.output | str contains 'checks_format_outdated') $old.output
    }
    assert equal (open --raw $legacy) $old_text

    let definitions = open ($repo | path join '.forge' 'checks.toml') | get checks
    mkdir ($workspace | path join '.forge')
    let config = $workspace | path join '.forge' 'checks.toml'
    # The repository's file selector uses nightly rustfmt flags.
    let crate = $workspace | path join nvim rust forge
    mkdir $crate
    cp ($repo | path join nvim rust forge rust-toolchain.toml) $crate
    {checks: $definitions} | to toml | save $config
    let listed = invoke_ok check_definition_list {}
    assert equal ($listed.definitions | get name) ($definitions | get name)
    let formatter = invoke_ok check_definition_details {check: 'rust-format'}
    assert ('file' in $formatter.operations.fix.type)
    let unsupported = invoke check_run {check: 'rust-build', operation: run, select: {type: file, path: 'a.rs'}}
    assert ($unsupported.output | str contains 'does not support') $unsupported.output

    let source = "fn  main( ) { }\n"
    $source | save ($workspace | path join 'a b.rs')
    $source | save ($workspace | path join 'untouched.rs')
    let file = {type: file, path: 'a b.rs'}
    let before = run_check rust-format check $file
    assert equal $before.state failed
    let applied = run_check rust-format fix $file
    assert equal $applied.state passed ($applied | to json --raw)
    assert equal (open --raw ($workspace | path join 'untouched.rs')) $source
    assert ((open --raw ($workspace | path join 'a b.rs')) != $source)
    let verified = run_check rust-format check $file
    assert equal $verified.state passed ($verified | to json --raw)
    let detail = invoke_ok check_detail {run_id: $verified.id}
    assert equal $detail.command.select $file
    assert equal $detail.command.operation check
    assert equal $detail.command.exit_code 0
    assert equal $detail.command.outcome {type: exited, code: 0}
    mkdir ($crate | path join src)
    mkdir ($crate | path join tests) ($crate | path join sibling src)
    {
      package: {name: fixture, version: '0.1.0', edition: '2024'}
      workspace: {members: [sibling], metadata: {forge: {package-scoped-nextest: true}}}
    } | to toml | save ($crate | path join Cargo.toml)
    {package: {name: sibling, version: '0.1.0', edition: '2024'}} | to toml | save ($crate | path join sibling Cargo.toml)
    # A library selection must skip both the integration target and the other package.
    let integration = $crate | path join tests behavior.rs
    let sibling = $crate | path join sibling src lib.rs
    'compile_error!("unexpected integration build");' | save $integration
    'compile_error!("unexpected sibling build");' | save $sibling
    '#[test] fn exact() {} #[test] fn exact_two() {} #[test] fn neighbor() { panic!("should only run when selected"); }' | save ($crate | path join src lib.rs)
    let lock = do { cd $crate; ^cargo generate-lockfile --offline } | complete
    assert equal $lock.exit_code 0 $lock.stderr
    let passed = run_check rust-test run {type: case, ids: ['fixture exact', 'fixture exact_two']}
    assert equal $passed.state passed ($passed | to json --raw)
    let selected = $passed.commands | where selected == true | first
    assert equal ($selected.result.cases | get id | sort) ['fixture exact', 'fixture exact_two']
    '#[test] fn integration_exact() {}' | save --force $integration
    '#[test] fn sibling_exact() {}' | save --force $sibling
    let filtered = run_check rust-test run {type: filter, filter: exact}
    assert equal $filtered.state passed ($filtered | to json --raw)
    assert equal (($filtered.commands | where selected == true | first).result.cases | get id | sort) [
      'fixture exact' 'fixture exact_two' 'fixture::behavior integration_exact' 'sibling sibling_exact'
    ]
    let absent = run_check rust-test run {type: filter, filter: not_found}
    assert ($absent.state != 'passed')
    let partial = run_check rust-test run {type: case, ids: ['fixture exact', 'fixture missing']}
    assert ($partial.state != 'passed')
    let failed = run_check rust-test run {type: case, ids: ['fixture neighbor']}
    assert equal $failed.state failed
    let failure = $failed.commands | where selected == true | first
    assert equal ($failure.result.cases | get id) ['fixture neighbor']
    assert equal $failure.result.cases.0.status failed
    let wait = {name: wait, command: {type: custom, run: {select: [
      {type: all, argv: [$nu.current-exe '--no-config-file' '-c' "print 'started'\ntouch fixture-ready\njob recv"]}
    ]}}}
    let missing = {name: unavailable, command: {type: custom, run: {select: [
      {type: all, argv: ['forge-explicit-fixture-missing-executable']}
    ]}}}
    {checks: ($definitions | append $wait | append $missing)} | to json | save --force $config
    let unavailable = run_check unavailable run {type: all}
    let missing_detail = invoke_ok check_detail {run_id: $unavailable.id}
    assert equal $missing_detail.command.outcome.type launch_failed
    let run_id = check_start {check: wait, operation: run, select: {type: all}}
    let ready_by = (date now) + 10sec
    while not ($workspace | path join fixture-ready | path exists) {
      if (date now) >= $ready_by { error make {msg: 'Command did not publish its readiness line'} }
      sleep 20ms
    }
    invoke_ok check_cancel {run_id: $run_id} | ignore
    host_request session.active.check.status {run_id: $run_id, wait_for_completion: true} | ignore
    let cancelled = invoke_ok check_detail {run_id: $run_id}
    assert equal $cancelled.command.outcome.type cancelled
    assert ($cancelled.text | str contains started)
    host_request session.active.configure {tool_timeout: {amount: 3, unit: s}} | ignore
    let expired = run_check wait run {type: all}
    let timed_out = invoke_ok check_detail {run_id: $expired.id}
    assert equal $timed_out.command.outcome.type timed_out
    assert ($timed_out.text | str contains started)
    assert equal (open --raw $legacy) $old_text
    host_request host.shutdown | ignore
    touch ($env.FORGE_ADAPTER_HOST.input | path join eof)
    host_stopped
  } catch {|failure|
    touch ($env.FORGE_ADAPTER_HOST.input | path join eof)
    try { host_stopped } catch { null }
    error make {msg: $"($failure.msg) — evidence: ($scratch)"}
  }
  rm -r $scratch
  print 'Explicit check admission, recovery, scoped formatting, and result inspection passed.'
}
