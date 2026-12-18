struct Margin {
    var compact: Int
    static let regular = Margin(compact: 8)
}

func inset(_ value: Margin?) -> Int {
    let selected = value ?? .regular
    return selected.compact
}
