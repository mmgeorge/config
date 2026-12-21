use native.nu windows-info
use ../dependencies.nu install-winget

const snapshot = path self ../../backups/powertoys/backup
const excluded_files = [
  'updatestate.json' 'last_version_run.json' 'settings-telemetry.json' 'log_settings.json'
  'oobe_settings.json' 'app-zone-history.json' 'editor-parameters.json'
  'power-rename-last-run-data.json' 'queryhistory.json' 'userselectedrecord.json'
  'imagecache.json' 'pinyin.json'
]
const excluded_directories = [logs runnerlogs etw updates cache backup backups ebwebview webview2]

# Capture validated settings in a new directory, preserving their original bytes.
export def 'powertoys backup' [
  --destination: path = $snapshot
  --source: path
  --palette: path
] {
  let locations = settings-locations
  let root = $source | default $locations.PowerToys | path expand --strict
  let output = $destination | path expand
  if ($output | path exists) { error make {msg: 'Backup destination already exists. Choose a new directory.'} }
  let prefix = ($root | str lowercase) + (char path_sep)
  if ($output | str lowercase | str starts-with $prefix) {
    error make {msg: 'Backup destination must be outside the PowerToys source directory.'}
  }
  let files = settings-files $root | sort
  if ($files | is-empty) { error make {msg: 'No PowerToys settings found.'} }
  let palette_file = $palette | default $locations.CommandPalette | path join settings.json
  let copies = $files | each {|file|
    {source: $file, file: (['PowerToys' ($file | path relative-to $root)] | path join)}
  } | append {source: $palette_file, file: ('CommandPalette' | path join settings.json)}
  let entries = $copies | each {|copy|
    let bytes = read-settings $copy.source
    {file: $copy.file, bytes: $bytes, sha256: ($bytes | hash sha256)}
  }
  for entry in $entries {
    let target = $output | path join $entry.file
    mkdir ($target | path dirname)
    $entry.bytes | save --raw $target
    verify-file $target $entry.sha256
  }
  {created: (date now | format date '%+'), files: ($entries | reject bytes)}
    | to json | save --raw ($output | path join manifest.json)
  {backup: $output, verified_files: ($entries | length)}
}

# Replace differing settings after saving the previous files.
export def 'powertoys restore' [--backup: path = $snapshot, --preview] {
  setup-powertoys --backup $backup --apply-config --preview=$preview
}

# Machine setup preserves an existing configuration unless explicitly asked to replace it.
export def setup-powertoys [--backup: path = $snapshot, --preview, --apply-config] {
  let locations = settings-locations
  let plan = restore-plan $backup $locations
  let configured = ([$locations.PowerToys $locations.CommandPalette] | any {|root|
    $root | path join settings.json | path exists
  }) or ($plan | any {|entry| $entry.exists })
  let installed = install-winget [{name: PowerToys, winget: Microsoft.PowerToys}] --scope user --preview=$preview
  let changes = $plan | where {|entry| not $entry.matches }
  let count = $changes | length
  if $count == 0 {
    print 'PowerToys settings: configured (skip)'
    return
  }
  if $configured and not $apply_config {
    print $"PowerToys settings: ($count) files differ (preserve)"
    return
  }
  print $"PowerToys settings: ($count) files (restore)"
  if $preview {
    if (running-tools | is-not-empty) { print 'Exit PowerToys and Command Palette before restoring.' }
    return
  }
  stop-tools ($apply_config or ('Microsoft.PowerToys' in $installed))
  restore-files $changes $locations.backups
}

def settings-locations [] {
  let data = (windows-info).local_data
  {
    PowerToys: ($data | path join Microsoft PowerToys)
    CommandPalette: ($data | path join Packages Microsoft.CommandPalette_8wekyb3d8bbwe LocalState)
    backups: ($data | path join Microsoft PowerToys-SetupBackups)
  }
}

def settings-files [root: path] {
  ls $root | each {|entry|
    let name = $entry.name | path basename | str lowercase
    if $entry.type == 'dir' and $name not-in $excluded_directories {
      settings-files $entry.name
    } else if $entry.type == 'file' and ($name | str ends-with '.json') and $name not-in $excluded_files {
      [$entry.name]
    }
  } | flatten
}

def read-settings [file: path] {
  let bytes = open --raw $file | into binary
  $bytes | decode utf-8 | str replace --regex '^\x{FEFF}' '' | from json | ignore
  $bytes
}

def restore-plan [backup: path, locations: record] {
  let files = (open ($backup | path join manifest.json)).files
  if ($files | is-empty) { error make {msg: 'PowerToys backup manifest contains no files.'} }
  $files | each {|entry|
    let parts = $entry.file | str replace --all '\' '/' | split row '/'
    if ($parts | length) < 2 or $parts.0 not-in ['PowerToys' 'CommandPalette'] or ($parts | any {|part|
      $part in ['' '.' '..'] or ($part | str contains ':')
    }) {
      error make {msg: $"Invalid backup path: ($entry.file)"}
    }
    let relative = $parts | path join
    let source = $backup | path join $relative
    let checksum = $entry.sha256 | str lowercase
    if (read-settings $source | hash sha256) != $checksum {
      error make {msg: $"Backup checksum mismatch: ($relative)"}
    }
    let target = $locations | get $parts.0 | path join ($parts | skip 1 | path join)
    let exists = $target | path exists
    let matches = $exists and (open --raw $target | hash sha256) == $checksum
    {source: $source, target: $target, relative: $relative, exists: $exists, matches: $matches, checksum: $checksum}
  }
}

def running-tools [] {
  ps | where name =~ '(?i)^(PowerToys|Microsoft\.CmdPal|Microsoft\.CommandPalette)'
}

def stop-tools [allowed: bool] {
  let running = running-tools
  if ($running | is-empty) { return }
  if not $allowed { error make {msg: 'Exit PowerToys and Command Palette before restoring settings.'} }
  # Stop the runner first so it cannot restart the utilities.
  for runner in ($running | where name =~ '(?i)^PowerToys(\.exe)?$') {
    kill --force $runner.pid
  }
  let deadline = (date now) + 15sec
  loop {
    let processes = running-tools
    if ($processes | is-empty) { return }
    if (date now) >= $deadline { error make {msg: 'PowerToys processes are still running. Exit them and retry.'} }
    for process in $processes {
      try { kill --force $process.pid } catch {|failure|
        if $process.pid in (running-tools | get pid) { error make {msg: $failure.msg} }
      }
    }
    sleep 250ms
  }
}

def restore-files [changes: list<record>, backups: path] {
  let rollback = $backups | path join (date now | format date '%Y%m%d-%H%M%S-%3f')
  # Save all previous files before overwriting any settings.
  for entry in $changes {
    if ($entry.target | path exists) {
      let saved = $rollback | path join $entry.relative
      mkdir ($saved | path dirname)
      open --raw $entry.target | save --raw $saved
    }
  }
  if ($rollback | path exists) { print $"Previous settings backed up to ($rollback)" }
  for entry in $changes {
    mkdir ($entry.target | path dirname)
    open --raw $entry.source | save --force --raw $entry.target
    verify-file $entry.target $entry.checksum
  }
  print $"Restored and verified ($changes | length) settings files. Start PowerToys to load them."
}

def verify-file [file: path, checksum: string] {
  if (open --raw $file | hash sha256) != $checksum {
    error make {msg: $"Settings verification failed: ($file)"}
  }
}
