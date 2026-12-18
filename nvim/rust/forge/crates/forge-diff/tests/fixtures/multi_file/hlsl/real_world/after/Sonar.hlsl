// A downward ray per chart cell measures distance to the surveyed bed.
RaytracingAccelerationStructure seabed : register(t0);
RWTexture2D<float2> returns : register(u0);

cbuffer Survey : register(b0)
{
    float3 origin;
    float maximumDepth;
    float2 cellSize;
    uint ignoredInstance;
};

struct Echo
{
    float distance;
    float confidence;
};

[shader("raygeneration")]
void sound()
{
    uint2 cell = DispatchRaysIndex().xy;
    RayDesc ray;
    ray.Origin = origin + float3((cell + 0.5) * cellSize, 0.0);
    ray.Direction = float3(0, 0, -1);
    ray.TMin = 0.01;
    ray.TMax = maximumDepth;

    Echo echo = (Echo)0;
    TraceRay(
        seabed, RAY_FLAG_FORCE_NON_OPAQUE,
        0xff, 0, 1, 0,
        ray, echo
    );
    returns[cell] = float2(echo.distance, echo.confidence);
}

[shader("anyhit")]
void excludeVessel(inout Echo echo, BuiltInTriangleIntersectionAttributes hit)
{
    if (InstanceID() == ignoredInstance)
        IgnoreHit();
}

[shader("closesthit")]
void recordBed(inout Echo echo, BuiltInTriangleIntersectionAttributes hit)
{
    float2 uv = hit.barycentrics;
    float margin = min(1.0 - uv.x - uv.y, min(uv.x, uv.y));
    echo.distance = RayTCurrent();
    echo.confidence = saturate(0.5 + 3.0 * margin);
}

[shader("miss")]
void noReturn(inout Echo echo)
{
    echo.distance = maximumDepth;
    echo.confidence = 0.0;
}
