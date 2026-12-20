fn permitted(queued: usize, limit: usize) -> bool {
    queued <= limit
}

fn room(queued: usize, limit: usize) -> usize {
    limit.saturating_sub(queued)
}
