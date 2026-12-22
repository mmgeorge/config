param(
    [Parameter(Mandatory, Position = 0)]
    [ValidateSet('locations', 'create', 'dry-run')]
    [string] $Action,
    [Parameter(Position = 1)]
    [ValidateSet('Task', 'StartMenu', 'Desktop')]
    [string] $Target,
    [Parameter(Position = 2)]
    [string] $ExecutablePath,
    [Parameter(Position = 3, ValueFromRemainingArguments)]
    [string[]] $ConfigPath
)

$ErrorActionPreference = 'Stop'
$Identity = [Security.Principal.WindowsIdentity]::GetCurrent()
$TaskName = "Kanata-$($Identity.User.Value)"

if ($Action -eq 'locations') {
    @{
        local_app_data = [Environment]::GetFolderPath('LocalApplicationData')
        task = $TaskName
    } | ConvertTo-Json -Compress
    exit 0
}

if (-not $Target -or -not $ExecutablePath -or -not $ConfigPath) {
    throw 'Expected create <Task|StartMenu|Desktop> <executable> <config>...'
}
if (-not (Test-Path -LiteralPath $ExecutablePath -PathType Leaf)) {
    throw 'Kanata executable is missing'
}
$ExecutablePath = (Resolve-Path -LiteralPath $ExecutablePath).Path
$ConfigPath = @($ConfigPath | ForEach-Object {
    if (-not (Test-Path -LiteralPath $_ -PathType Leaf)) {
        throw "Kanata configuration is missing: $_"
    }
    (Resolve-Path -LiteralPath $_).Path
})
$ConfigArgument = ($ConfigPath | ForEach-Object { '--cfg "' + $_ + '"' }) -join ' '
$WorkingDirectory = Split-Path -LiteralPath $ConfigPath[0]
$Shell = New-Object -ComObject WScript.Shell
$channel = 'Microsoft-Windows-Shell-Core/Operational'
$TraySubscription = "<QueryList><Query Id='0' Path='$channel'><Select Path='$channel'>" +
    "*[System[EventID=62171 and Security[@UserID='$($Identity.User.Value)']] and " +
    "EventData[Data[@Name='TaskName']='NotifyTrayStartIsReady']]</Select></Query></QueryList>"

function Set-KanataTask {
    $legacyPath = Join-Path ([Environment]::GetFolderPath('Startup')) 'Kanata.lnk'
    $hasShortcut = Test-Path -LiteralPath $legacyPath -PathType Leaf
    if ($hasShortcut) {
        $legacy = $Shell.CreateShortcut($legacyPath)
        if ($legacy.TargetPath -ine $ExecutablePath -and $legacy.Description -ne 'Run Kanata with custom and vanilla keyboard profiles') {
            throw "Unexpected shortcut at $legacyPath. Check its target before migrating Kanata."
        }
    }
    $task = Get-ScheduledTask -TaskPath '\' | Where-Object TaskName -eq $TaskName
    if (Test-KanataTask $task) {
        Write-Output 'Kanata sign-in task: configured (skip)'
    } elseif ($Action -eq 'dry-run') {
        $status = if ($task) { 'different (update)' } else { 'missing (create)' }
        Write-Output "Kanata sign-in task: $status"
    } else {
        Register-KanataTask
    }
    if (-not $hasShortcut) { return }
    if ($Action -eq 'dry-run') {
        Write-Output "Kanata Startup shortcut: remove after task verification ($legacyPath)"
        return
    }
    Remove-Item -LiteralPath $legacyPath
    Write-Output "Removed Startup shortcut: $legacyPath"
}

function Register-KanataTask {
    $launch = New-ScheduledTaskAction -Execute $ExecutablePath -Argument $ConfigArgument -WorkingDirectory $WorkingDirectory
    $class = Get-CimClass -Namespace Root/Microsoft/Windows/TaskScheduler -ClassName MSFT_TaskEventTrigger
    $trigger = New-CimInstance -CimClass $class -ClientOnly -Property @{
        Enabled = $true
        Subscription = $TraySubscription
    }
    $principal = New-ScheduledTaskPrincipal -UserId $Identity.User.Value -LogonType Interactive -RunLevel Limited
    $settings = New-ScheduledTaskSettingsSet -AllowStartIfOnBatteries -DontStopIfGoingOnBatteries `
        -ExecutionTimeLimit ([TimeSpan]::Zero) -MultipleInstances IgnoreNew -Priority 4
    Register-ScheduledTask -TaskName $TaskName -Action $launch -Trigger $trigger -Principal $principal `
        -Settings $settings -Force | Out-Null
    $saved = Get-ScheduledTask -TaskPath '\' -TaskName $TaskName
    if (-not (Test-KanataTask $saved)) { throw "Task verification failed: $TaskName" }
    Write-Output "Registered and verified: $TaskName"
}

function Test-KanataTask($Task) {
    if (-not $Task -or $Task.Actions.Count -ne 1 -or $Task.Triggers.Count -ne 1) { return $false }
    $launch = $Task.Actions[0]
    $trigger = $Task.Triggers[0]
    $settings = $Task.Settings
    # Get-ScheduledTask can shorten the account name. Compare the stored SID instead.
    $definition = [xml](Export-ScheduledTask -TaskName $TaskName -TaskPath '\')
    return $launch.Execute -ieq $ExecutablePath -and $launch.Arguments -ceq $ConfigArgument -and
        $launch.WorkingDirectory -ieq $WorkingDirectory -and
        $trigger.CimClass.CimClassName -eq 'MSFT_TaskEventTrigger' -and $trigger.Enabled -and
        $trigger.Subscription -ceq $TraySubscription -and -not $trigger.Delay -and
        $definition.Task.Principals.Principal.UserId -eq $Identity.User.Value -and
        $Task.Principal.LogonType -eq 'Interactive' -and $Task.Principal.RunLevel -eq 'Limited' -and
        $settings.Enabled -and -not $settings.DisallowStartIfOnBatteries -and -not $settings.StopIfGoingOnBatteries -and
        -not $settings.RunOnlyIfIdle -and -not $settings.RunOnlyIfNetworkAvailable -and
        $settings.ExecutionTimeLimit -eq 'PT0S' -and $settings.MultipleInstances -eq 'IgnoreNew' -and $settings.Priority -eq 4
}

if ($Target -eq 'Task') {
    Set-KanataTask
    exit 0
}

$folder = if ($Target -eq 'StartMenu') { 'Programs' } else { 'Desktop' }
$ShortcutPath = Join-Path ([Environment]::GetFolderPath($folder)) 'Kanata.lnk'
$Shortcut = $Shell.CreateShortcut($ShortcutPath)
if ((Test-Path -LiteralPath $ShortcutPath) -and
    $Shortcut.TargetPath -ieq $ExecutablePath -and
    $Shortcut.Arguments -ceq $ConfigArgument -and
    $Shortcut.IconLocation -ieq "$ExecutablePath,0" -and
    $Shortcut.WorkingDirectory -ieq $WorkingDirectory) {
    Write-Output "Kanata ${Target}: configured (skip)"
} elseif ($Action -eq 'dry-run') {
    $Status = if (Test-Path -LiteralPath $ShortcutPath) { 'different (update)' } else { 'missing (create)' }
    Write-Output "Kanata ${Target}: $Status"
} else {
    $Shortcut.TargetPath = $ExecutablePath
    $Shortcut.Arguments = $ConfigArgument
    $Shortcut.WorkingDirectory = $WorkingDirectory
    $Shortcut.IconLocation = "$ExecutablePath,0"
    $Shortcut.Description = 'Run Kanata with the selected keyboard profiles'
    $Shortcut.Save()
    $SavedShortcut = $Shell.CreateShortcut($ShortcutPath)
    if ($SavedShortcut.TargetPath -ine $ExecutablePath -or $SavedShortcut.Arguments -cne $ConfigArgument) {
        throw "$Target shortcut verification failed"
    }
    Write-Output "Created and verified: $ShortcutPath"
}
