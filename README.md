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
  GitHub, user paths, fonts, PowerToys and Kanata. See the
  [Windows guide](os/windows/README.md) for `--desktop` and `--apply-powertoys-config`.
- **macOS** requires Homebrew and a working Rust toolchain. Setup adds Microsoft's
  Homebrew tap when `tui-test` is missing. The [Karabiner configuration](os/macos/karabiner-config)
  and [Kanata setup](kanata/README.md) remain separate.

