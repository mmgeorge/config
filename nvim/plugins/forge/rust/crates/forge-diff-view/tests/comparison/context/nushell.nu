def preview [] { 0 }
def passed [hits: int, total: int] {
    if $total == 0 { return false }
    let ratio = $hits / $total
    let score = $ratio * 100
    let points = ($score | math round)
    $points >= 75
}
