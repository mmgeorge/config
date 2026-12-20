function Get-Frame {
    param(
        [Alias('Width')]
        [int]$Columns = 80,
        [int]$Height = 24
    )
    [pscustomobject]@{ Width = $Columns; Height = $Height }
}

Get-Frame -Width 100
