func heading(title: String?, subtitle: String?) -> String {
    if let title {
        return title.uppercased()
    }
    return subtitle ?? "(untitled)"
}
