struct Input;
struct Output;

impl Input {
    fn live(&self) -> bool { true }
}
impl Output {
    fn channels(&self) -> usize { 2 }
    fn muted(&self) -> bool { false }
}
