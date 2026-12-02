//! Declares an item.
pub struct Public<T> {
    pub value: T,
    hidden: u32,
}

pub enum Variant { Named { field: bool }, Pair(u32), Empty }

pub trait Visitor {
    type Item;
    fn visit(&self);
}

impl<T> Visitor for Public<T> {
    type Item = T;
    fn visit(&self) {}
}

impl<T> Public<T> {
    pub(crate) fn make() {}
}

pub(self) const VALUE: usize = 1;
static CACHE: usize = 2;
mod internal {
    pub type Count = u32;
}
macro_rules! repeated { () => {} }
fn main() {}
#[cfg(test)]
mod tests {
    fn hidden() {}
}
