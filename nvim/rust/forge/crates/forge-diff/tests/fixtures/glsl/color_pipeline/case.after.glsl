#version 450
uniform float exposure;
vec3 film(vec3 rgb) {
    rgb = rgb / (1.0 + rgb);
    rgb *= exposure;
    return clamp(rgb, 0.0, 1.0);
}
