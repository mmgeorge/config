struct preset {
    int exposure;
    int noise;
    int gain;
};

const struct preset indoor = {
    .exposure = 25,
    .gain = 3,
};

const struct preset outdoor = {
    .exposure = 25,
    .noise = 2,
    .gain = 1,
};
