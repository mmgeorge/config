macro_rules! gates {
    ($($name:ident => $code:literal),+ $(,)?) => {
        $(const $name: u8 = $code;)+
    };
}

gates!(NORTH => 4, SOUTH => 7);

fn entrance(accessible: bool) -> u8 {
    if accessible { SOUTH } else { NORTH }
}
