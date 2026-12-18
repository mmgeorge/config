function New-DiskRecord {
    param([string]$Drive, [long]$FreeBytes)
    [pscustomobject]@{
        Drive = $Drive.ToUpperInvariant()
        FreeGiB = [math]::Round($FreeBytes / 1GB, 2)
    }
}
