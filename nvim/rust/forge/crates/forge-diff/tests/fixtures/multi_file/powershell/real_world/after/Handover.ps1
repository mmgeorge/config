#requires -Version 7.2
using module ./Network.psm1
using module ./Quality.psm1

[CmdletBinding()]
param(
    [ValidatePattern('^[A-Z][A-Z0-9]+$')]
    [string[]] $Code,

    [ValidateSet('Table', 'Json', 'Maintenance')]
    [string] $Format = 'Table',

    [ValidateRange(0, 100)]
    [double] $Target = 98,

    [switch] $OnlyIssues,
    [switch] $IncludeEstimates
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

if ($Format -eq 'Maintenance') {
    $paused = Get-Gauge -IncludePaused | Where-Object {
        -not $_.Enabled -and (-not $Code -or $_.Code -in $Code)
    }
    foreach ($station in $paused) {
        @"
$($station.Code) · $($station.Name)
  Planned work ⚙  $($station.Maintenance)
  Usual cadence  $($station.Interval.TotalMinutes) minutes
"@
    }
    return
}

$selection = if ($Code) { @{ Code = $Code } } else { @{} }
$stations = @(Get-Gauge @selection | Where-Object Enabled)
if (-not $stations.Count) { throw 'No enabled gauges selected' }

$audits = $stations |
    Import-Observation |
    Measure-GaugeQuality -IncludeEstimates:$IncludeEstimates

if ($OnlyIssues) {
    $audits = $audits | Select-FieldIssue -Target $Target
}

$sort = @(
    @{ Expression = { $_.CoveragePercent() }; Ascending = $true }
    @{ Expression = { $_.Station.Code }; Ascending = $true }
)
$rows = @(
    $audits |
        Where-Object { $null -ne $_ } |
        Sort-Object -Property $sort |
        ConvertTo-DeskRow
)
if ($Format -eq 'Json') {
    ConvertTo-Json -InputObject $rows -EnumsAsStrings
}
else {
    $rows | Format-Table -AutoSize -Wrap
}
