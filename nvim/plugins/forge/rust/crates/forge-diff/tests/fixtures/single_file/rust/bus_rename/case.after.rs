mod mixer {
    pub fn left(stereo: [i16; 2]) -> i16 {
        stereo[0]
    }

    pub fn right(stereo: [i16; 2]) -> i16 {
        stereo[1]
    }
}

fn decode(stereo: [i16; 2]) -> i16 {
    mixer::left(stereo) / 2 + mixer::right(stereo) / 2
}
