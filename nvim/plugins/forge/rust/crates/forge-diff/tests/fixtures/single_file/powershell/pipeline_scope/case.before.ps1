function Show-Summaries {
    param([object[]]$Groups)
    $Groups | ForEach-Object {
        $group = $_
        $group.Files | ForEach-Object {
            Write-Output $_.Name
            Write-Output $_.Name
        }
    }
}
