#version 450
uniform float exposure;
vec3 film(vec3 rgb) {
    rgb *= exposure;
    rgb = rgb / (1.0 + rgb);
    return clamp(rgb, 0.0, 1.0);
}
