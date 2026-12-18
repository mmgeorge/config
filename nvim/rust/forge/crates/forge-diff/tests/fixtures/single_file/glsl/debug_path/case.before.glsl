#version 430
in vec3 eyeSpace;
out vec4 fog;
uniform float extinction;
void main() {
    float distanceToEye = length(eyeSpace);
#ifdef SHOW_DISTANCE
    fog = vec4(vec3(distanceToEye), 1.0);
    return;
#endif
    float transmittance = exp(-extinction * distanceToEye);
    fog = vec4(vec3(0.6), 1.0 - transmittance);
}
