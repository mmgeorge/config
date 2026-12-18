use crate::batch::*;

pub fn submit(samples: &mut Vec<i32>) {
    samples.sort_unstable();
    samples.dedup();
    publish(samples);
}
