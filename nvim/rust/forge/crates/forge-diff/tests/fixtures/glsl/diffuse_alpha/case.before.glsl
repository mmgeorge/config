#version 450
vec4 compose(vec3 diffuse, vec3 highlight, float opacity) {
    vec3 radiance = diffuse * opacity + highlight;
    return vec4(radiance, opacity);
}
