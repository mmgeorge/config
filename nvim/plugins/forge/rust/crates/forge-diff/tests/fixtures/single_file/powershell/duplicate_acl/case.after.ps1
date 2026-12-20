function Get-DefaultShares {
    $access = @(
        'Ops:Change'
        'Readers:Read'
        'Owners:Full'
    )
    $access | Sort-Object
}
