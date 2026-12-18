Texture2D<float> depth : register(t3, space1);

float readDepth(uint2 cell)
{
    return depth.Load(int3(cell, 0));
}
