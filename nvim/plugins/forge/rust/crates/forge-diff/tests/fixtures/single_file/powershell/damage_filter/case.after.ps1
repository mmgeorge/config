$window = 20

function Select-Recent {
    param([object[]]$Entries)
    $Entries | Where-Object { $_.Age -lt $window }
}
