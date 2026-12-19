struct Dial;

trait Meter {
    fn level(&self) -> u8;
}

impl Meter for Dial {
    fn level(&self) -> u8 { 12 }
}

impl Dial {
    fn level(&self) -> u8 { 3 }
}

fn pair(dial: &Dial) -> (u8, u8) {
    (Meter::level(dial), dial.level())
}
