#Requires -Version 7.0
[CmdletBinding()]
param([switch] $DryRun)

$ErrorActionPreference = 'Stop'
$RepositoryPath = Split-Path -Parent (Split-Path -Parent $PSScriptRoot)

if ([Environment]::GetEnvironmentVariable('XDG_CONFIG_HOME', 'User') -eq $RepositoryPath) {
    Write-Output 'Nushell config: XDG_CONFIG_HOME configured (skip)'
} else {
    Write-Output "Nushell config: XDG_CONFIG_HOME=$RepositoryPath (configure)"
    if (-not $DryRun) {
        [Environment]::SetEnvironmentVariable('XDG_CONFIG_HOME', $RepositoryPath, 'User')
    }
}

$DevHome = [Environment]::GetEnvironmentVariable('DEV_HOME', 'User')
if ([string]::IsNullOrWhiteSpace($DevHome)) {
    $DevHome = $env:DEV_HOME
    if ([string]::IsNullOrWhiteSpace($DevHome)) {
        $DevHome = Join-Path (Split-Path -Parent $RepositoryPath) 'code'
    }
    Write-Output "DEV_HOME: $DevHome (configure)"
    if (-not $DryRun) {
        [Environment]::SetEnvironmentVariable('DEV_HOME', $DevHome, 'User')
    }
} else {
    Write-Output "DEV_HOME: $DevHome (preserve)"
}
if (-not (Test-Path -LiteralPath $DevHome -PathType Container)) {
    Write-Output "Development directory: $DevHome (create)"
    if (-not $DryRun) { New-Item -ItemType Directory -Path $DevHome -Force | Out-Null }
}

$WezTermConfig = Join-Path $RepositoryPath 'wezterm/wezterm.lua'
if ([Environment]::GetEnvironmentVariable('WEZTERM_CONFIG_FILE', 'User') -eq $WezTermConfig) {
    Write-Output 'WezTerm config: configured (skip)'
} else {
    Write-Output "WezTerm config: $WezTermConfig (configure)"
    if (-not $DryRun) {
        [Environment]::SetEnvironmentVariable('WEZTERM_CONFIG_FILE', $WezTermConfig, 'User')
    }
}
