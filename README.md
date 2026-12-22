# Machine setup

Install Nushell first. Run the dry run from the repository root on Windows
or macOS, then run the second command to apply the changes.

```nu
nu --no-config-file setup.nu --dry-run
nu --no-config-file setup.nu
```

Both platforms install missing CLI tools and Cargo applications, including
`cargo-nextest`.

- **Windows** requires PowerShell 7 and WinGet. Setup also configures Rust,
  user paths, fonts, PowerToys and Kanata. It turns off Smart App Control,
  detaches antivirus filters from Dev Drives, and enables Developer Mode and sudo.
  It reuses an existing GitHub login.
  For first-time sign-in, run `nu --no-config-file setup.nu github`. See the
  [Windows guide](setup/windows/README.md) for `--desktop` and `--apply-powertoys-config`.
- **macOS** requires Homebrew and a working Rust toolchain. Setup adds Microsoft's
  Homebrew tap when `tui-test` is missing. See [Kanata setup](kanata/README.md)
  for keyboard configuration.

## Where things live

[`backups/`](backups/) holds the [Karabiner project](backups/karabiner/),
[Obsidian Vim settings](backups/obsidian/.obsidian.vimrc),
the [PowerToys snapshot](backups/powertoys/backup/), and an empty
[Surfingkeys file](backups/surfingkeys/.surfingkeys.js).

`setup.nu` runs the machine setup in `setup/`. Use `nu --no-config-file setup.nu kanata --check`
to validate the keyboard layout separately. The layout files live in `kanata/`.

Interactive shell commands live in `nushell/modules/`. The shell also imports
`install-tools`, `update dev` and the Windows PowerToys commands from the same
modules that machine setup uses. Run `install-tools --dry-run` to see which
CLI tools, standalone tools and Cargo tools are missing. Run `install-tools`
to install them without changing desktop apps or machine settings.

