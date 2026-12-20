func heading(title: String?, subtitle: String?) -> String {
    if let title = subtitle {
        return title.uppercased()
    }
    return subtitle ?? "(untitled)"
}
