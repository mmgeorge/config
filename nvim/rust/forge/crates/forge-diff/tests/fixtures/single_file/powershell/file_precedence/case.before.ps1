function Get-LargestReports {
    param([string]$Folder)
    Get-ChildItem -LiteralPath $Folder -File -Filter '*.csv' |
        Select-Object -First 10 |
        Sort-Object -Property Length -Descending |
        Select-Object Name, Length
}
