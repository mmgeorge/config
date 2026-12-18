func ticketPrice(_ euros: Double) -> Int {
    let cents = euros * 100
    return Int(cents.rounded(.toNearestOrEven))
}
