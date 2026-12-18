interface IScale
{
    associatedtype Output;
    Output apply(float raw);
}

struct Gain : IScale
{
    typealias Output = float;
    float apply(float raw) { return raw * 2.0; }
}

T.Output readScale<T : IScale>(T scale, float raw)
{
    return scale.apply(raw);
}
