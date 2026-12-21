param(
    [ValidateSet('XDG_CONFIG_HOME', 'DEV_HOME', 'WEZTERM_CONFIG_FILE')]
    [string] $Name,
    [string] $Value
)

$ErrorActionPreference = 'Stop'
if ($Name) {
    if (-not $Value) { throw "Missing value for $Name." }
    [Environment]::SetEnvironmentVariable($Name, $Value, 'User')
    return
}
@{
    architecture = [Runtime.InteropServices.RuntimeInformation]::OSArchitecture.ToString()
    program_files = [Environment]::GetFolderPath('ProgramFilesX86')
    local_data = [Environment]::GetFolderPath('LocalApplicationData')
    paths = @(
        [Environment]::GetEnvironmentVariable('Path', 'Machine')
        [Environment]::GetEnvironmentVariable('Path', 'User')
    )
    XDG_CONFIG_HOME = [Environment]::GetEnvironmentVariable('XDG_CONFIG_HOME', 'User')
    DEV_HOME = [Environment]::GetEnvironmentVariable('DEV_HOME', 'User')
    WEZTERM_CONFIG_FILE = [Environment]::GetEnvironmentVariable('WEZTERM_CONFIG_FILE', 'User')
} | ConvertTo-Json -Compress
