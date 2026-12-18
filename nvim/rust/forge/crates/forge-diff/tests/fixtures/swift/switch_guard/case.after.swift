enum Seat {
    case reserved(Int)
    case vacant

    var label: String {
        switch self {
        case .reserved(0): return "Waiting list"
        case .reserved(let row): return "Row \(row)"
        case .vacant: return "Open"
        }
    }
}
