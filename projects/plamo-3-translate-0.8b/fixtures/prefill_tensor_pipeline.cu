// Branches differ only in how the warp-shared tiles reach shared memory.
#include <cstdint>
#include <cuda_bf16.h>
#include <cuda_runtime.h>
#include <mma.h>

namespace {
using BF16 = __nv_bfloat16;
namespace wmma = nvcuda::wmma;
constexpr int tile_n = 64;
constexpr int tile_k = 32;
constexpr int stride = tile_k + 8;
constexpr int block_threads = 128;

template <bool Async> __device__ void copy16(BF16 *destination, const BF16 *source) {
    if constexpr (Async) {
        const unsigned shared = static_cast<unsigned>(__cvta_generic_to_shared(destination));
        asm volatile("cp.async.cg.shared.global [%0], [%1], 16;" ::"r"(shared), "l"(source) : "memory");
    } else {
        *reinterpret_cast<uint4 *>(destination) = *reinterpret_cast<const uint4 *>(source);
    }
}

template <int TileM, bool Async>
__device__ void load_tiles(BF16 *x_tile, BF16 *w_tile, const BF16 *x, const BF16 *w, int k,
                           int position) {
    constexpr int x_vectors = TileM * tile_k / 8;
    constexpr int all_vectors = (TileM + tile_n) * tile_k / 8;
    for (int i = threadIdx.x; i < all_vectors; i += block_threads) {
        const bool activation = i < x_vectors;
        const int vector = activation ? i : i - x_vectors;
        const int row = vector / (tile_k / 8);
        const int col = (vector % (tile_k / 8)) * 8;
        if (activation)
            copy16<Async>(x_tile + row * stride + col,
                          x + (blockIdx.y * TileM + row) * k + position + col);
        else
            copy16<Async>(w_tile + row * stride + col,
                          w + (blockIdx.x * tile_n + row) * k + position + col);
    }
    if constexpr (Async)
        asm volatile("cp.async.commit_group;" ::: "memory");
}

template <bool Async> __device__ void wait_tile() {
    if constexpr (Async)
        asm volatile("cp.async.wait_group 0;" ::: "memory");
    __syncthreads();
}

template <int TileM, bool Async>
__global__ void project(const BF16 *activation, const BF16 *weight, float *output, int n, int k,
                        bool add) {
    constexpr int stages = Async ? 2 : 1;
    constexpr int row_tiles = TileM / 32;
    __shared__ __align__(32) BF16 a[stages][TileM * stride];
    __shared__ __align__(32) BF16 b[stages][tile_n * stride];
    const int warp = threadIdx.x / 32;
    const int first_row = (warp / 2) * 16;
    const int first_col = (warp % 2) * 32;
    wmma::fragment<wmma::accumulator, 16, 16, 16, float> sum[row_tiles][2];
#pragma unroll
    for (int r = 0; r < row_tiles; ++r) {
#pragma unroll
        for (int c = 0; c < 2; ++c) {
            auto *dst = output + (blockIdx.y * TileM + first_row + 32 * r) * n + blockIdx.x * tile_n +
                        first_col + 16 * c;
            if (add)
                wmma::load_matrix_sync(sum[r][c], dst, n, wmma::mem_row_major);
            else
                wmma::fill_fragment(sum[r][c], 0.0f);
        }
    }

    if constexpr (Async) {
        load_tiles<TileM, true>(a[0], b[0], activation, weight, k, 0);
        wait_tile<true>();
    }
    int buffer = 0;
    for (int offset = 0; offset < k; offset += tile_k) {
        bool next = offset + tile_k < k;
        if constexpr (Async) {
            if (next)
                load_tiles<TileM, true>(a[1 - buffer], b[1 - buffer], activation, weight, k,
                                        offset + tile_k);
        } else {
            load_tiles<TileM, false>(a[0], b[0], activation, weight, k, offset);
            wait_tile<false>();
        }
#pragma unroll
        for (int sub = 0; sub < tile_k; sub += 16) {
            wmma::fragment<wmma::matrix_b, 16, 16, 16, BF16, wmma::col_major> rhs[2];
#pragma unroll
            for (int c = 0; c < 2; ++c)
                wmma::load_matrix_sync(rhs[c], b[buffer] + (first_col + 16 * c) * stride + sub, stride);
#pragma unroll
            for (int r = 0; r < row_tiles; ++r) {
                wmma::fragment<wmma::matrix_a, 16, 16, 16, BF16, wmma::row_major> lhs;
                wmma::load_matrix_sync(lhs, a[buffer] + (first_row + 32 * r) * stride + sub, stride);
#pragma unroll
                for (int c = 0; c < 2; ++c)
                    wmma::mma_sync(sum[r][c], lhs, rhs[c], sum[r][c]);
            }
        }
        if constexpr (Async) {
            if (next)
                wait_tile<true>();
            buffer = 1 - buffer;
        } else
            wait_tile<false>();
    }
#pragma unroll
    for (int r = 0; r < row_tiles; ++r) {
#pragma unroll
        for (int c = 0; c < 2; ++c) {
            auto *dst = output + (blockIdx.y * TileM + first_row + 32 * r) * n + blockIdx.x * tile_n +
                        first_col + 16 * c;
            wmma::store_matrix_sync(dst, sum[r][c], n, wmma::mem_row_major);
        }
    }
}

template <int M>
void run(bool async, const BF16 *x, const BF16 *w, float *y, int rows, int n, int k, bool add,
         cudaStream_t stream) {
    const dim3 blocks(n / tile_n, rows / M);
    if (async)
        project<M, true><<<blocks, block_threads, 0, stream>>>(x, w, y, n, k, add);
    else
        project<M, false><<<blocks, block_threads, 0, stream>>>(x, w, y, n, k, add);
}
} // namespace

extern "C" int plamo_wmma_run(const BF16 *x, const BF16 *w, float *y, int m, int n, int k, int h,
                              int async, int add, cudaStream_t stream) {
    if ((h != 32 && h != 64) || m < 1 || n < 1 || k < 1 || m % h || n % tile_n || k % tile_k)
        return int(cudaErrorInvalidValue);
    if (h == 64)
        run<64>(async, x, w, y, m, n, k, add, stream);
    else
        run<32>(async, x, w, y, m, n, k, add, stream);
    return int(cudaGetLastError());
}
