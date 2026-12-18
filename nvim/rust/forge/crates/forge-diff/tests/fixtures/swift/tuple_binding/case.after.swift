func label(_ point: (x: Int, y: Int)) -> String {
    let (column, y) = point
    if point.x < 0 { return "outside" }
    return "\(column),\(y)"
}
