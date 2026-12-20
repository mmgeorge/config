function Get-Preview { return 0 }
function Test-Score {
    param([int]$Hits, [int]$Total)
    if (!$Total) { return $false }
    $ratio = $Hits / $Total
    $percent = [math]::Round(100 * $ratio)
    return $percent -ge 75
}
