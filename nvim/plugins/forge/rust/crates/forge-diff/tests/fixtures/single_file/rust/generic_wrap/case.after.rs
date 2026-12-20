fn snapshot<T>(
    track: T,
    limit: usize,
) -> Vec<u8>
where
    T: AsRef<[u8]> + Send,
{
    track.as_ref().iter().copied().take(limit).collect()
}

fn count<T: AsRef<[u8]>>(track: T) -> usize {
    track.as_ref().len()
}
