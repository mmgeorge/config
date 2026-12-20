filter Select-Offline {
    if ($_.Quality -eq 'offline') { $_ }
}

filter Select-Estimate {
    if ($_.Quality -eq 'estimated') { $_ }
}
