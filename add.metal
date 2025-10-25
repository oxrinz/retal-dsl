kernel void add(device float* a [[buffer(0)]],
device float* b [[buffer(1)]],
device float* out [[buffer(2)]],
uint n [[buffer(3)]],
uint i [[thread_position_in_grid]])
{
    out[i] = (a[i] + (b[i] * b[i]));
    a = i;
}
