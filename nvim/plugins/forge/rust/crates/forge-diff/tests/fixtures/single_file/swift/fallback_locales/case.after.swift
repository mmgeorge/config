func preferredLanguages(_ locale: String) -> [String] {
    var languages = [locale]
    languages.append("fr")
    languages.append("en")
    return languages
}
