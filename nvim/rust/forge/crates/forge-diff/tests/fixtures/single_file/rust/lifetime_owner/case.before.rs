fn select<'a, 'b>(samples: &'a [i16], marks: &'b [usize]) -> &'a [i16] {
    samples.get(..marks.len()).unwrap_or(samples)
}

fn last<'a>(samples: &'a [i16]) -> Option<&'a i16> {
    samples.last()
}
