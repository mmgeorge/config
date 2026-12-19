fn select<'clip, 'b>(samples: &'clip [i16], marks: &'b [usize]) -> &'clip [i16] {
    samples.get(..marks.len()).unwrap_or(samples)
}

fn last<'a>(samples: &'a [i16]) -> Option<&'a i16> {
    samples.last()
}
