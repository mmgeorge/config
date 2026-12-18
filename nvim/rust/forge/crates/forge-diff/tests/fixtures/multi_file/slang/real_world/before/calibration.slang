import observation;

struct Calibration
{
    float slope;
    float intercept;
};

[Differentiable]
float correct(float raw, float slope, float intercept)
{
    return raw * slope + intercept;
}

[Differentiable]
float loss(float raw, float target, float slope, float intercept)
{
    float residual = correct(raw, slope, intercept) - target;
    return residual * residual;
}

struct Settings
{
    uint stationCount;
    float learningRate;
};

ConstantBuffer<Settings> settings;
StructuredBuffer<Observation> readings;
StructuredBuffer<float> references;
RWStructuredBuffer<Calibration> parameters;

[shader("compute")]
[numthreads(32, 1, 1)]
void adjust(uint3 thread : SV_DispatchThreadID)
{
    uint index = thread.x;
    if (index >= settings.stationCount) return;

    Observation reading = readings[index];
    if (reading.samples == 0) return;

    Calibration fit = parameters[index];
    DifferentialPair<float> raw = diffPair(reading.height, 0.0);
    DifferentialPair<float> target = diffPair(references[index], 0.0);
    DifferentialPair<float> slope = diffPair(fit.slope, 0.0);
    DifferentialPair<float> intercept = diffPair(fit.intercept, 0.0);
    bwd_diff(loss)(raw, target, slope, intercept, 1.0);

    fit.slope -= settings.learningRate * slope.d;
    fit.intercept -= settings.learningRate * intercept.d;
    parameters[index] = fit;
}
