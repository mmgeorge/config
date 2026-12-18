interface IScale
{
    associatedtype Result;
    Result apply(float raw);
}

struct Gain : IScale
{
    typealias Result = float;
    float apply(float raw) { return raw * 2.0; }
}

T.Result readScale<T : IScale>(T scale, float raw)
{
    return scale.apply(raw);
}
