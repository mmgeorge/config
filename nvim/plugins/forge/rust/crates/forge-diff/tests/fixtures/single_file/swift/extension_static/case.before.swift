struct Margin {
    var compact: Int
    static let standard = Margin(compact: 8)
}

func inset(_ value: Margin?) -> Int {
    let selected = value ?? .standard
    return selected.compact
}
