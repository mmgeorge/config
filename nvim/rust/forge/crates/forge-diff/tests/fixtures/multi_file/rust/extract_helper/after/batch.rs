pub fn publish(samples: &[i32]) {
    println!("{samples:?}");
}

pub fn normalize(samples: &mut Vec<i32>) {
    samples.sort_unstable();
    samples.dedup();
}
