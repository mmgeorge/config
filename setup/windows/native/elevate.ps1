param(
    [string] $Nu,
    [string] $Worker,
    [Parameter(ValueFromRemainingArguments)]
    [string[]] $Tasks
)

$ErrorActionPreference = 'Stop'
$start = [System.Diagnostics.ProcessStartInfo]::new($Nu)
$start.UseShellExecute = $true
$start.Verb = 'runas'
$start.WindowStyle = 'Hidden'
foreach ($argument in @('--no-config-file', $Worker) + $Tasks) {
    $start.ArgumentList.Add($argument)
}
try {
    $process = [System.Diagnostics.Process]::Start($start)
} catch [System.ComponentModel.Win32Exception] {
    if ($_.Exception.NativeErrorCode -eq 1223) { exit 1223 }
    throw
}
$elapsed = [System.Diagnostics.Stopwatch]::StartNew()
while (-not $process.WaitForExit(15000)) {
    Write-Host "  Installing machine prerequisites · $([int]$elapsed.Elapsed.TotalSeconds)s elapsed"
}
exit $process.ExitCode
