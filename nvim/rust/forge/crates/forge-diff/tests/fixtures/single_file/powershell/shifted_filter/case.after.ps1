filter Select-Measured {
    if ($_.Quality -eq 'measured') { $_ }
}

filter Select-Offline {
    if ($_.Quality -eq 'offline') { $_ }
}

filter Select-Estimate {
    if ($_.Quality -eq 'estimated') { $_ }
}
