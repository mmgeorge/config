fn levels(stereo: bool) -> &'static str {
    if stereo {
        "LR"
    } else {
        "M  M"
    }
}
