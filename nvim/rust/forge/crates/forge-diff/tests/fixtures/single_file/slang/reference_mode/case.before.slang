struct Bucket {
    float sum;
    uint count;
};

void accumulate(out Bucket state, float sampleValue) {
    state.sum = 0.0;
    state.count = 0;
    state.sum += sampleValue;
    state.count++;
}
