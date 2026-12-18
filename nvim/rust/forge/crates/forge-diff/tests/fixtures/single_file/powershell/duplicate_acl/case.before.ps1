function Get-DefaultShares {
    $access = @(
        'Ops:Change'
        'Readers:Read'
        'Readers:Read'
        'Owners:Full'
    )
    $access | Sort-Object
}
