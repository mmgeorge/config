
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

From the repository root, preview missing CLI tools, then install them with
Homebrew. Setup adds Microsoft's Homebrew tap when `tui-test` is missing.

```nu
nu --no-config-file nushell/install-dependencies.nu --preview
nu --no-config-file nushell/install-dependencies.nu
```

