function Find-Worker {
    param([string]$Name)
    Get-Service | Where-Object {
        $_.DisplayName -eq $Name -and
        $_.Status -eq 'Running'
    }
}
