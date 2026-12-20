function Get-StartupEvents {
    $channels = @(
        'System'
        'Application'
    )
    Get-WinEvent -FilterHashtable @{ LogName = $channels; Level = 2 }
}
