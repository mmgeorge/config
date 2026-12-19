#version 450
const int bands = 20;

vec3 fogColor(vec3 sky, float height) {
    float blend = floor(height * bands) / bands;
    return mix(sky, vec3(0.7), blend);
}
