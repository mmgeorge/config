fn snapshot<T: AsRef<[u8]>>(track: T, limit: usize) -> Vec<u8> {
    track.as_ref().iter().copied().take(limit).collect()
}

fn count<T: AsRef<[u8]>>(track: T) -> usize {
    track.as_ref().len()
}
