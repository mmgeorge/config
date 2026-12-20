struct Input;
struct Output;

impl Input {
    fn live(&self) -> bool { true }
    /// Number of hardware channels.
    #[inline]
    fn channels(&self) -> usize { 2 }
}
impl Output {
    fn muted(&self) -> bool { false }
}
