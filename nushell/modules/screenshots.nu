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

export def screenshotSync [
  target?: path # Optional screenshot spec file or directory. Defaults to all screenshot tests.
] {
  let repo_result = (^git rev-parse --show-toplevel | complete)

  if $repo_result.exit_code != 0 {
    print --stderr "screenshotSync must run inside a git repository"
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
      print --stderr $"screenshotSync target not found: ($target)"
      return
    }

    let relative_target = (try { $requested_path | path relative-to $repo_root } catch { null })

    if $relative_target == null {
      print --stderr $"screenshotSync target must be inside repo: ($target)"
      return
    }

    [$relative_target]
  }

  let timestamp = (date now | format date "%Y%m%d-%H%M%S")
  let log_path = ($nu.temp-path | path join $"screenshotSync-($timestamp).log")

  print $"Running screenshot tests: ($test_targets | str join ' ')"
  print $"Log: ($log_path)"

  let test_exit_code = with-env {
    AGENT: "1"
    VITEST_HEADLESS: "true"
    VITEST_DISABLE_INLINE_REPORTS: "true"
  } {
    cd $repo_root
    let arguments = if $is_core_monorepo {
      ['core:test']
    } else {
      ['vitest' '--run' '--browser.headless' '--browser.ui=false']
    }
    ^pnpm ...$arguments ...$test_targets out+err>| tee { save --raw --force $log_path } | print -n
    $env.LAST_EXIT_CODE
  }
  let sync_result = (screenshot-accept-local-references $screenshots_root $log_path)

  print $"Accepted ($sync_result.accepted) local screenshot reference\(s\)"

  if $sync_result.missing > 0 {
    print --stderr $"Skipped ($sync_result.missing) missing actual screenshot\(s\)"
  }

  if ($test_exit_code != 0) and ($sync_result.accepted == 0) {
    print --stderr $"Screenshot tests failed and no local references were accepted. See ($log_path)"
  } else if $test_exit_code != 0 {
    print $"Initial run failed, but local references were accepted. Rerun screenshotSync to verify."
  }
}

export def screenshotPull [url?: string] {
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
