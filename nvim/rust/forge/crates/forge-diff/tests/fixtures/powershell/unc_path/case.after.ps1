function Resolve-ArchiveFolder {
    param([System.IO.FileInfo]$Report)
    $root = '\\files\reports\daily'
    Join-Path -Path $root -ChildPath $Report.BaseName
}
