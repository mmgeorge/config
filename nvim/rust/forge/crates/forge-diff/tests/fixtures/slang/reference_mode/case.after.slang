struct Bucket {
    float sum;
    uint count;
};

void accumulate(inout Bucket state, float sampleValue) {
    state.sum += sampleValue;
    state.count++;
}
