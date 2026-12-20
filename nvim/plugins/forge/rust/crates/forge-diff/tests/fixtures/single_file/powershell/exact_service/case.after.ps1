function Find-Worker {
    param([string]$Name)
    Get-Service | Where-Object {
        $_.DisplayName -ceq $Name -and
        $_.Status -eq 'Running'
    }
}
