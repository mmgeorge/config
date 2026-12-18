enum Seat {
    case reserved(Int)
    case vacant

    var label: String {
        switch self {
        case .reserved(let row): return "Row \(row)"
        case .vacant: return "Open"
        }
    }
}
