cbuffer Camera : register(b0)
{
    column_major float4x4 view;
    row_major float4x4 projection;
};

float4 project(float4 point) {
    return mul(projection, mul(view, point));
}
