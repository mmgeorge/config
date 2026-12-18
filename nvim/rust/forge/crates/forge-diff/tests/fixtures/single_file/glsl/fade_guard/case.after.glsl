#version 330 core
in vec4 tint;
out vec4 result;
void main() {
    if (tint.a <= 0.0) discard;
    result = vec4(tint.rgb * tint.a, tint.a);
}
