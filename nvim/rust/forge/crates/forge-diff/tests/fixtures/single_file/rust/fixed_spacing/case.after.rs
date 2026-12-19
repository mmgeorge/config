fn levels(stereo: bool) -> &'static str {
    if stereo {
        "L R"
    } else {
        "M  M"
    }
}
