const adapter = path self native/fonts.ps1
const archive_url = 'https://github.com/microsoft/cascadia-code/releases/download/v2407.24/CascadiaCode-2407.24.zip'
const checksum = 'e67a68ee3386db63f48b9054bd196ea752bc6a4ebb4df35adce6733da50c8474'

export def install-fonts [--dry-run] {
  let status = ^pwsh -NoProfile -NonInteractive -File $adapter | complete
  if $status.exit_code != 0 { error make {msg: $status.stderr} }
  if ($status.stdout | str trim) == 'installed' {
    print 'Cascadia Code NF: installed (skip)'
    return
  }
  print 'Cascadia Code NF: missing (install for current user)'
  if $dry_run { return }

  let archive = $nu.temp-path | path join $"(random uuid).zip"
  try {
    http get --raw $archive_url | save --raw $archive
    if (open --raw $archive | hash sha256) != $checksum {
      error make {msg: 'Cascadia Code download checksum mismatch.'}
    }
    ^pwsh -NoProfile -NonInteractive -File $adapter -Archive $archive
    if $env.LAST_EXIT_CODE != 0 { error make {msg: 'Cascadia Code font registration failed.'} }
  } catch {|failure|
    rm --force $archive
    error make {msg: $failure.msg}
  }
  rm $archive
  print 'Cascadia Code NF: installed. Restart WezTerm to load the font.'
}
