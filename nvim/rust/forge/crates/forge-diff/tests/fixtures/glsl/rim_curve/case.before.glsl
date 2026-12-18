#version 450
float rim(float facing) {
    return pow(1.0 - abs(facing), 2.0);
}

float reflection(float facing) {
    return pow(1.0 - abs(facing), 2.0);
}
