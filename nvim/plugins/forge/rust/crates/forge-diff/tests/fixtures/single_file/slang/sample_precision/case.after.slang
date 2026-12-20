struct SamplePair {
    half first;
    half second;
};

float mean(SamplePair samples) {
    float sum = samples.first;
    sum += samples.second;
    return sum * 0.5;
}
