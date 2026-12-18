function Get-ThemeInfo {
    param([string]$Path)
    $version = Get-ItemPropertyValue -Path $Path -Name Version
    $accent = Get-ItemPropertyValue -Path $Path -Name Accent
    [pscustomobject]@{ Version = $version; Accent = $accent }
}
