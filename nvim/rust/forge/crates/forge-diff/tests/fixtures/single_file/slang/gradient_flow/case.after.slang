[Differentiable]
float illuminate(float signal, no_diff float exposure)
{
    return signal * exposure;
}

[Differentiable]
float attenuate(float signal, float exposure)
{
    return signal / exposure;
}
