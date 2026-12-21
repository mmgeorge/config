# Machine setup

Install Nushell first. Run the preview from the repository root on Windows
or macOS, then run the second command to apply the changes.

```nu
nu --no-config-file setup.nu --preview
nu --no-config-file setup.nu
```

Both platforms install missing CLI tools and Cargo applications, including
`cargo-nextest`.

- **Windows** requires PowerShell 7 and WinGet. Setup also configures Rust,
  user paths, fonts, PowerToys and Kanata. It reuses an existing GitHub login.
  For first-time sign-in, run `nu --no-config-file setup.nu github`. See the
  [Windows guide](setup/windows/README.md) for `--desktop` and `--apply-powertoys-config`.
- **macOS** requires Homebrew and a working Rust toolchain. Setup adds Microsoft's
  Homebrew tap when `tui-test` is missing. The [Karabiner configuration](os/macos/karabiner-config)
  and [Kanata setup](kanata/README.md) remain separate.

## Where things live

`setup.nu` runs the machine setup in `setup/`. Use `nu --no-config-file setup.nu kanata --check`
to validate the keyboard layout separately. The layout files live in `kanata/`.

Interactive shell commands live in `nushell/modules/`. The shell also imports
`install-rust`, `install-required`, `update dev` and the Windows PowerToys
commands from the same modules that machine setup uses.

