[Differentiable]
float illuminate(float signal, float exposure)
{
    return signal * exposure;
}

[Differentiable]
float attenuate(float signal, float exposure)
{
    return signal / exposure;
}
