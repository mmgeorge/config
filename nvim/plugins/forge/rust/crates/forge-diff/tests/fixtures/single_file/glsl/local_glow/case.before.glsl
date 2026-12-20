#version 330 core
float bloom(float value) {
    return max(value - 1.0, 0.0);
}

vec3 bloom(vec3 value) {
    return vec3(bloom(value.r), bloom(value.g), bloom(value.b));
}
