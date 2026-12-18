trait Ticket {
    fn base(&self) -> u32;
    fn fare(&self, stops: u32) -> u32;
}

struct Single;
struct DayPass;

impl Ticket for Single {
    fn base(&self) -> u32 {
        120
    }

    fn fare(&self, stops: u32) -> u32 {
        self.base() + stops * 15
    }
}

impl Ticket for DayPass {
    fn base(&self) -> u32 {
        600
    }

    fn fare(&self, _stops: u32) -> u32 {
        self.base()
    }
}
