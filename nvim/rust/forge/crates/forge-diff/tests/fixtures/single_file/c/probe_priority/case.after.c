typedef struct {
    void (*zero)(void);
    void (*sample)(void);
} Probe;

void calibrate(Probe left, Probe right) {
    left.zero();
    right.zero();
    right.sample();
    left.sample();
}
