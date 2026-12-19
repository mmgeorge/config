$script:Attempts = 0

function Register-Retry {
    param([int]$Attempts)
    $Attempts += 1
    Write-Verbose "Retries in batch: $Attempts"
}
