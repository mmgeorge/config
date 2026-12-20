struct Dial;

trait Meter {
    fn peak(&self) -> u8;
}

impl Meter for Dial {
    fn peak(&self) -> u8 { 12 }
}

impl Dial {
    fn level(&self) -> u8 { 3 }
}

fn pair(dial: &Dial) -> (u8, u8) {
    (Meter::peak(dial), dial.level())
}
