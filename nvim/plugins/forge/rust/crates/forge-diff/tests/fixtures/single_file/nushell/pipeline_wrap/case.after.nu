def counts [rows: table] {
    $rows
    | group-by code
    | transpose code samples
    | each {|group| $group.samples | length }
}
