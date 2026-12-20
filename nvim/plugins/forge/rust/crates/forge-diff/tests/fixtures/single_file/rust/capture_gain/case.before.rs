fn apply(gain: i32, tracks: &[i32]) -> Vec<i32> {
    let amplify = |sample: i32| sample * gain;
    {
        let gain = gain.min(8);
        tracks.iter().map(|&sample| amplify(sample).min(gain)).collect()
    }
}
