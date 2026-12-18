#version 450
mat3 basis(vec3 normal, vec3 tangent) {
    vec3 n = normalize(normal);
    vec3 t = normalize(tangent);
    vec3 b = normalize(cross(n, t));
    return mat3(t, b, n);
}
