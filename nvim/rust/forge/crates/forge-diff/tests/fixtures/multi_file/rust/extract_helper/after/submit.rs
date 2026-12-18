use crate::batch::*;

pub fn submit(samples: &mut Vec<i32>) {
    normalize(samples);
    publish(samples);
}
