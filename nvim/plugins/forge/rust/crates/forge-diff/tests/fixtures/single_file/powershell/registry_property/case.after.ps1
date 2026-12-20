function Get-ThemeInfo {
    param([string]$Path)
    $version = Get-ItemPropertyValue -Path $Path -Name Version
    $accent = Get-ItemPropertyValue -Path $Path -Name Accent -ErrorAction SilentlyContinue
    [pscustomobject]@{ Version = $version; Accent = $accent }
}
