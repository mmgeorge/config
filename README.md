
Configuration and setup files!

## Windows setup

```powershell
./windows/setup.ps1 -DryRun
```

Apply the setup after reviewing the preview:

```powershell
./windows/setup.ps1
```

## macOS CLI setup

With Homebrew, Nushell and a working Rust toolchain installed, run the preview
from the repository root. Setup uses Homebrew for CLI packages and adds
Microsoft's tap when `tui-test` is missing. It runs `install-rust` to install
missing Cargo tools, including `cargo-nextest`.

```nu
nu --no-config-file nushell/install-dependencies.nu --preview
nu --no-config-file nushell/install-dependencies.nu
```

