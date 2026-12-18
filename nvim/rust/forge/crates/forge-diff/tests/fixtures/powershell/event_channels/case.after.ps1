function Get-StartupEvents {
    $channels = @(
        'System'
        'Microsoft-Windows-Diagnostics-Performance/Operational'
        'Application'
    )
    Get-WinEvent -FilterHashtable @{ LogName = $channels; Level = 2 }
}
