#include <vector>

int count_spikes(const std::vector<int>& samples, int baseline, int cutoff) {
    auto exceeds = [baseline, &cutoff](int sample) {
        return sample - baseline > cutoff;
    };
    int count = 0;
    for (int sample : samples) {
        if (exceeds(sample)) {
            ++count;
            ++cutoff;
        }
    }
    return count;
}
