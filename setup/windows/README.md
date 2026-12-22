# Windows machine setup

`setup.nu` installs missing applications, points Nushell at this repository's
configuration, and calls the Kanata installer to configure launch at login.
Install Nushell, PowerShell 7 (`pwsh`) and WinGet from Microsoft App Installer first.
Keep this repository at its intended permanent location
because Nushell and the Kanata sign-in task reference it.

From Nushell or PowerShell in `D:/config` (the repository root), check installed applications and current
configuration without installing applications or writing configuration:

```nu
nu --no-config-file setup.nu --dry-run
```

A dry run uses setup's detection checks and prints one status per item, such as
`Rust: installed (skip)` or `Zotero: missing (install)`. It compares PowerToys
settings against the snapshot and checks the Kanata task, Start menu shortcut, and old Startup shortcut. Checks
that require a missing Kanata installation are reported as unchecked.
Detection errors stop the dry run instead of being reported as missing packages.

Install and configure what is missing after reviewing the dry run:

```nu
nu --no-config-file setup.nu
```

Use `--desktop` to skip Kanata installation,
profile validation, and startup configuration. Existing Kanata installations
and startup settings are left as they are. These commands show and apply desktop setup.

```nu
nu --no-config-file setup.nu --desktop --dry-run
nu --no-config-file setup.nu --desktop
```

Setup shows three phases and elapsed time.

1. Check package registrations in parallel, install machine prerequisites, then install user packages.
2. Prepare the current user's Rust toolchain before building Cargo tools.
3. Run Cargo tools, fonts, user paths, `tui-test`, GitHub and Windows utilities in parallel.
   PowerToys and Kanata run in sequence to avoid overlapping WinGet installs.

Each parallel step reports when it starts and finishes. If a step fails, the
others finish before setup lists the failures and exits with an error.
Setup installs missing `tui-test` with the upstream PowerShell installer.
Start setup in a regular terminal. Setup lists the administrator tasks and
requests administrator approval once for missing machine packages, MSVC, the
Windows SDK and the machine settings below.
The elevated process reports elapsed time every 15 seconds. Cancelling the prompt
stops setup before installation. Dry runs, runs with no administrator tasks
and already elevated terminals skip the prompt. Setup runs the remaining steps
in the original terminal so they use the original account.

Setup applies four machine settings for development. `setup/windows/machine_settings.nu`
checks each without elevation and skips the ones already applied. The first two
lower Windows protections that slow local builds.

- **Smart App Control:** setup turns it off from evaluation or enforcement mode.
  Smart App Control hashes every new unsigned executable and queries its cloud
  reputation before the first launch, which delays each freshly built binary by
  seconds. Windows documents no exemption for local builds. Setup writes
  `VerifiedAndReputablePolicyState = 0` under
  `HKLM\SYSTEM\CurrentControlSet\Control\CI\Policy` and runs `CiTool --refresh`.
  Some Windows builds cannot turn it back on without a reset.
- **Dev Drive antivirus:** setup runs `fsutil devdrv enable /disallowAv`, which
  stops antivirus filters, including Microsoft Defender, from attaching to any
  Dev Drive. The policy applies when each volume next mounts, so restart Windows
  afterward. Restore the default with `fsutil devdrv enable /allowAv`.
- **Developer Mode:** setup writes `AllowDevelopmentWithoutDevLicense = 1` under
  `HKLM\SOFTWARE\Microsoft\Windows\CurrentVersion\AppModelUnlock`. This lets
  the current user create symbolic links without elevation. It does not install
  the optional Developer Mode package for Device Portal or SSH.
- **Sudo:** setup runs `sudo config --enable forceNewWindow` when sudo is
  disabled, so `sudo` opens each elevated command in a new window. An existing
  sudo mode is kept. Sudo requires Windows 11 version 24H2 or later.

WinGet requests silent installation and accepts package agreements. Setup does not request an
automatic reboot. Unless `--desktop` is specified, Kanata setup runs on every setup invocation and preserves an
already matching sign-in task.

Application IDs live in `setup/windows/packages.json`. Shared CLI dependencies live in
`setup/dependencies.nu`, which both `env.nu` and setup use. Setup checks for
`pwsh` before installing any packages and does not install PowerShell itself.
Node.js uses the `OpenJS.NodeJS.LTS` package. Setup does not install fnm.
The main setup also calls `setup/windows/rust.nu` to ensure MSVC C++ tools and a Windows
SDK exist, installing missing prerequisites through WinGet's
`Microsoft.VisualStudio.2022.BuildTools` package. Existing Visual Studio C++
installations can satisfy this check. A partial installation may be updated to
add the missing components.

Rust uses `Rustlang.Rustup`. Setup selects stable MSVC on a new installation,
preserves an existing default toolchain, and checks `rustc` and Cargo. It then
runs the shared Nushell command `install-rust` to install missing Cargo tools,
including `cargo-nextest`. Setup skips `rustup update` and reports an existing
Rust installation without rustup for manual reconciliation.

Reruns skip available CLI commands and applications registered with WinGet.
Detection failures stop setup instead of being treated as missing applications.
An existing working Node.js LTS installation is retained. A detected non-LTS or
broken Node installation stops setup before package installation so it can be
resolved explicitly.

Setup saves the repository root as the current user's `XDG_CONFIG_HOME`,
replacing any previous value. Nushell then reads `nushell/config.nu` and
`nushell/env.nu` from this repository. Other XDG-aware applications also use
this directory. Existing AppData configuration files and junctions are left
in place. No `HOME` override is needed. Sign out and back in so applications
inherit the variable. The script does not change the default terminal.

Setup also saves `DEV_HOME` for the current user and creates its directory if
missing. It preserves an existing value; otherwise it uses a `code` directory
beside this repository (`D:\code` for `D:\config`). Nushell's development
directory shortcuts use this variable. `--dry-run` shows these changes.

Setup saves the repository's `wezterm/wezterm.lua` path in the current user's
`WEZTERM_CONFIG_FILE` environment variable, replacing any previous value.
Sign out and back in so newly launched applications inherit it.
It also installs Cascadia Code NF regular and italic for the current user,
using Microsoft's pinned Cascadia Code 2407.24 release and verifying the ZIP's
SHA256 checksum. WinGet does not currently list this font, so `setup/windows/fonts.nu`
downloads it directly from GitHub. Existing registered font files are skipped;
`--dry-run` shows both steps without downloading or changing anything.
Restart WezTerm after font installation.

Setup leaves Git's SSH client selection and global configuration unchanged.
Including the repository's shared `git/config` is optional and is not required
for setup.

Setup reuses an authenticated `gh` login for `github.com` and saves
`GITHUB_PERSONAL_ACCESS_TOKEN` if missing. Without an active login, setup
reports sign-in as pending and finishes without prompting. Run this command
separately for interactive sign-in and optional enterprise configuration.

```nu
nu --no-config-file setup.nu github
```

[Kanata setup](../../kanata/README.md#windows) registers a per-user Task Scheduler
task that launches when Explorer reports the tray ready at sign-in. Setup removes
the old Startup shortcut after verification and adds **Kanata** to Start.
Validate the selected keyboard profile separately without changing startup:

```nu
nu --no-config-file setup.nu kanata --check
```

If an installation fails, resolve the reported package error and rerun setup.
Already installed packages are skipped. If a newly installed command is not
available after PATH refresh, open a new terminal and rerun setup.

## PowerToys

The main setup script calls `setup/windows/powertoys.nu`, which installs PowerToys only
when missing. Its default snapshot is `backups/powertoys/backup`.
It validates the snapshot's JSON and checksums before installing or restoring.
Matching settings are skipped. Existing differing settings are preserved by
default, while an unconfigured installation receives the saved settings.

From the repository root, inspect a standalone restore without changing settings.

```nu
use setup/windows/powertoys.nu *
powertoys restore --dry-run
```

To replace existing settings during machine setup, run the following command. It stops PowerToys and Command Palette.

```nu
nu --no-config-file setup.nu --apply-powertoys-config
```

In a configured Nushell session, `powertoys restore` applies just the PowerToys
snapshot. Setup backs up changed files beneath the current user’s LocalAppData
`Microsoft\PowerToys-SetupBackups`
directory before replacement. If an installer starts PowerToys automatically,
setup stops it before restoring an unconfigured installation. Start PowerToys
after restoration to load the settings. To capture a new snapshot, run
`powertoys backup --destination <new-directory>`. Restore a different snapshot
with `powertoys restore --backup <directory>`. The backup command refuses to
overwrite an existing destination.
