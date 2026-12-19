function Get-Frame {
    param(
        [int]$Width = 80,
        [int]$Height = 24
    )
    [pscustomobject]@{ Width = $Width; Height = $Height }
}

Get-Frame -Width 100
