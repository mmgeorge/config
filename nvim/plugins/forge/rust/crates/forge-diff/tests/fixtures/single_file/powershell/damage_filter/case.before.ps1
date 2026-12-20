$window = 10

function Select-Recent {
    param([object[]]$Entries)
    $Entries | Where-Object { $_.Age -lt  }
}
