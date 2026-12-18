#include <span>

struct Meter {
    int total = 0;

    void add(int sample) { total += sample; }

    void ingest(std::span<const int> samples) {
        for (int sample : samples) add(sample);
    }
};

void collect(Meter& meter, std::span<const int> batch) {
    meter.add(5);
    meter.ingest(batch);
}
