func label(_ point: (x: Int, y: Int)) -> String {
    let (x, y) = point
    if point.x < 0 { return "outside" }
    return "\(x),\(y)"
}
