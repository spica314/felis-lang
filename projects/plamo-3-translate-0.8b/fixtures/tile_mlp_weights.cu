extern "C" __global__ void tile_pairs(const unsigned *source, unsigned *dest, int k, int words) {
    int i=blockIdx.x*blockDim.x+threadIdx.x;
    if(i>=words) return;
    int tile=i/64, within=i%64, k_tiles=k/16;
    int row=(tile/k_tiles)*8+(within%32)/4;
    int column=(tile%k_tiles)*8+(within/32)*4+within%4;
    dest[i]=source[row*(k/2)+column];
}
