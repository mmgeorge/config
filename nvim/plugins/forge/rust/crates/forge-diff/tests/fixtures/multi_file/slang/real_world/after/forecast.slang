interface IForecast
{
    float predict(float level, float rate, float hours);
}

struct Linear : IForecast
{
    float predict(float level, float rate, float hours)
    {
        return level + rate * hours;
    }
}

struct Damped : IForecast
{
    float decay;

    float predict(float level, float rate, float hours)
    {
        // At zero decay, use the linear limit as decay → 0.
        if (decay <= 0.0001) return level + rate * hours;
        float factor = decay;
        return level + rate * (1.0 - exp(-hours * factor)) / factor;
    }
}

struct Gauge
{
    float level;
    float rate;
    float ceiling;
    uint flags;
};

struct Forecast
{
    float nearLevel;
    float farLevel;
    uint exceeded;
};

Forecast projectLevels<T : IForecast>(
    T model,
    Gauge gauge,
    float horizon)
{
    Forecast result;
    result.nearLevel = model.predict(gauge.level, gauge.rate, 1.0);
    result.farLevel = model.predict(gauge.level, gauge.rate, horizon);
    result.exceeded = max(result.nearLevel, result.farLevel) >= gauge.ceiling ? 1u : 0u;
    return result;
}

StructuredBuffer<Gauge> gauges;
RWStructuredBuffer<Forecast> predictions;
uniform uint gaugeCount;

[shader("compute")]
[numthreads(64, 1, 1)]
void forecast(uint3 threadId : SV_DispatchThreadID)
{
    uint index = threadId.x;
    if (index >= gaugeCount)
        return;

    Gauge gauge = gauges[index];
    if ((gauge.flags & 1u) != 0u)
    {
        Damped model;
        model.decay = 0.30;
        predictions[index] = projectLevels(model, gauge, 8.0);
    }
    else
    {
        Linear model;
        predictions[index] = projectLevels(model, gauge, 8.0);
    }
}
