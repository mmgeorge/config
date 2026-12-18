function New-DiskRecord {
    param([string]$Letter, [long]$FreeBytes)
    [pscustomobject]@{
        Drive = $Letter.ToUpperInvariant()
        FreeGiB = [math]::Round($FreeBytes / 1GB, 2)
    }
}
