struct Stereo {
    left: i16,
    right: i16,
}

impl Stereo {
    fn new(left: i16, right: i16) -> Self {
        Self { left, right }
    }
}

fn monitor(dry: i16, wet: i16) -> Stereo {
    Stereo { left: dry, right: wet }
}
