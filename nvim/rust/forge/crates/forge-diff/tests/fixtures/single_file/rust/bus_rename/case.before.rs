mod bus {
    pub fn left(stereo: [i16; 2]) -> i16 {
        stereo[0]
    }

    pub fn right(stereo: [i16; 2]) -> i16 {
        stereo[1]
    }
}

fn decode(stereo: [i16; 2]) -> i16 {
    bus::left(stereo) / 2 + bus::right(stereo) / 2
}
