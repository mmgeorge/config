struct Entry {
    let title: String
    let note: String?

    var summary: String {
        let prefix = title + ": "
        return prefix + (note ?? "—")
    }
}
