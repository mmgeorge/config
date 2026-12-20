function Get-LargestReports {
    param([string]$Folder)
    Get-ChildItem -LiteralPath $Folder -File -Filter '*.csv' |
        Sort-Object -Property Length -Descending |
        Select-Object -First 10 |
        Select-Object Name, Length
}
