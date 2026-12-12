// Single-context phase-probe fixture. The ordinary CLI owns the model and stream.
#include <cuda.h>
#include <cuda_bf16.h>
#include <cuda_runtime.h>
#include <dlfcn.h>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <vector>
#include <string>

extern "C" void *plamo_lt_create(int, int, int, size_t);
extern "C" void plamo_lt_run(void *, const void *, const void *, void *, float, void *, size_t, cudaStream_t);
extern "C" void plamo_lt_destroy(void *);

namespace {
constexpr int rows = 256;
constexpr int hidden = 1536;
constexpr int joined = 12288;
constexpr int elements = rows * hidden;
constexpr int vocab = 107520;
constexpr size_t workspace_size = 16 * 1024 * 1024;

CUfunction wide_mma, round_input, select_head, finish_residual, swiglu;
CUfunction probe_pack, probe_single, probe_dual, probe_fused;
CUmodule modules[4];
CUdeviceptr deferred_scratch, deferred_weight;
struct Timing {
    cudaEvent_t begin, gate_end, activation_end, mlp_end;
};
std::vector<Timing> intervals;
const auto *timing_path = std::getenv("FELIS_WIDE_GATE_TIMES");
const float *source;
void *plan;
CUdeviceptr workspace;
bool captured;

template <typename Function> Function next(const char *name) {
    auto fn = reinterpret_cast<Function>(dlsym(RTLD_NEXT, name));
    if (!fn) {
        std::fprintf(stderr, "wide gate: missing %s\n", name);
        std::abort();
    }
    return fn;
}

void require(int status, const char *call) {
    if (status) {
        std::fprintf(stderr, "wide gate: %s returned %d\n", call, status);
        std::abort();
    }
}

template <typename Value> Value arg(void **params, int index) {
    return *static_cast<Value *>(params[index]);
}

__global__ void pack(const float *x, __nv_bfloat16 *out) {
    int i = blockIdx.x * blockDim.x + threadIdx.x;
    auto hi = __float2bfloat16_rn(x[i]);
    out[i] = hi;
    out[i + elements] = __float2bfloat16_rn(x[i] - __bfloat162float(hi));
}

__global__ void project_logits(const float *x, const __nv_bfloat16 *weight, float *out) {
    int lane = threadIdx.x % 32;
    int row = blockIdx.x * 4 + threadIdx.x / 32;
    float sum = 0;
    for (int i = lane; i < hidden; i += 32)
        sum = fmaf(x[i], __bfloat162float(weight[row * hidden + i]), sum);
    for (int offset = 16; offset > 0; offset /= 2)
        sum += __shfl_down_sync(0xffffffff, sum, offset);
    if (lane == 0)
        out[row] = sum;
}

void capture(const char *path, void **params, cudaStream_t stream) {
    auto allocate = next<decltype(&cuMemAlloc)>("cuMemAlloc_v2");
    auto release = next<decltype(&cuMemFree)>("cuMemFree_v2");
    auto copy = next<decltype(&cuMemcpyDtoH)>("cuMemcpyDtoH_v2");
    auto sync = next<decltype(&cuStreamSynchronize)>("cuStreamSynchronize");
    CUdeviceptr device;
    require(allocate(&device, vocab * sizeof(float)), "logits allocation");
    project_logits<<<vocab / 4, 128, 0, stream>>>(arg<const float *>(params, 0),
                                                   arg<const __nv_bfloat16 *>(params, 1),
                                                   reinterpret_cast<float *>(device));
    require(cudaGetLastError(), "logits launch");
    require(sync(stream), "logits sync");
    std::vector<float> logits(vocab);
    require(copy(logits.data(), device, vocab * sizeof(float)), "logits download");
    require(release(device), "logits release");
    auto *out = std::fopen(path, "wbx");
    if (!out || std::fwrite(logits.data(), sizeof(float), vocab, out) != vocab || std::fclose(out)) {
        std::perror("wide gate logits");
        std::abort();
    }
    captured = true;
}

void begin_interval(CUstream stream) {
    if (!timing_path)
        return;
    Timing interval{};
    require(cudaEventCreate(&interval.begin), "begin event allocation");
    require(cudaEventCreate(&interval.gate_end), "gate event allocation");
    require(cudaEventCreate(&interval.activation_end), "activation event allocation");
    require(cudaEventCreate(&interval.mlp_end), "MLP event allocation");
    require(cudaEventRecord(interval.begin, stream), "begin event");
    intervals.push_back(interval);
}

void report_timings() {
    if (!timing_path)
        return;
    FILE *file = std::fopen(timing_path, "wx");
    if (!file) {
        std::perror("wide gate timings");
        std::abort();
    }
    std::fputs("[", file);
    const char *separator = "";
    for (auto &interval : intervals) {
        float gate_ms, activation_ms, mlp_ms;
        require(cudaEventSynchronize(interval.mlp_end), "wait timing");
        require(cudaEventElapsedTime(&gate_ms, interval.begin, interval.gate_end), "gate elapsed");
        require(cudaEventElapsedTime(&activation_ms, interval.begin, interval.activation_end), "activation elapsed");
        require(cudaEventElapsedTime(&mlp_ms, interval.begin, interval.mlp_end), "MLP elapsed");
        std::fprintf(file, "%s{\"gate_ms\":%.6f,\"activation_ms\":%.6f,\"mlp_ms\":%.6f}", separator, gate_ms, activation_ms, mlp_ms);
        separator = ",\n";
        require(cudaEventDestroy(interval.begin), "release begin event");
        require(cudaEventDestroy(interval.gate_end), "release gate event");
        require(cudaEventDestroy(interval.activation_end), "release activation event");
        require(cudaEventDestroy(interval.mlp_end), "release MLP event");
    }
    std::fputs("]\n", file);
    require(std::fclose(file), "close timings");
}

CUfunction load_probe(const char *directory, const char *name, CUmodule *module) {
    auto load = next<decltype(&cuModuleLoad)>("cuModuleLoad");
    auto lookup = next<decltype(&cuModuleGetFunction)>("cuModuleGetFunction");
    std::string path = std::string(directory) + "/" + name + ".ptx";
    require(load(module, path.c_str()), name);
    CUfunction kernel;
    require(lookup(&kernel, *module, name), name);
    return kernel;
}

void launch_native(void **params, CUstream stream, const char *directory, bool single) {
    static auto launch = next<decltype(&cuLaunchKernel)>("cuLaunchKernel");
    if (!source)
        std::abort();
    if (!probe_pack) {
        probe_pack = load_probe(directory, "prefill_gate_two_planes", &modules[0]);
        if (single)
            probe_single = load_probe(directory, "prefill_gate_single", &modules[1]);
        else
            probe_dual = load_probe(directory, "prefill_gate_dual", &modules[2]);
    }
    void *pack_args[] = {&source, params[0]};
    require(launch(probe_pack, elements / 2 / 128, 1, 1, 128, 1, 1, 0, stream, pack_args, nullptr), "Felis pack");
    constexpr unsigned tiles = rows / 32 * (joined / 8);
    int term = 0;
    void *args[] = {params[0], params[1], params[2], &term};
    if (single) {
        require(launch(probe_single, tiles, 1, 1, 32, 1, 1, 0, stream, args, nullptr), "Felis high plane");
        term = 1;
        require(launch(probe_single, tiles, 1, 1, 32, 1, 1, 0, stream, args, nullptr), "Felis residual plane");
    } else {
        require(launch(probe_dual, tiles, 1, 1, 32, 1, 1, 0, stream, args, nullptr), "Felis two-plane gate");
    }
    source = nullptr;
}

void launch_fused(void **params, CUstream stream, const char *directory) {
    static auto launch = next<decltype(&cuLaunchKernel)>("cuLaunchKernel");
    if (!source || !deferred_scratch || !deferred_weight)
        std::abort();
    if (!probe_pack)
        probe_pack = load_probe(directory, "prefill_gate_two_planes", &modules[0]);
    if (!probe_fused)
        probe_fused = load_probe(directory, "prefill_gate_swiglu", &modules[3]);

    void *pack_args[] = {&source, &deferred_scratch};
    require(launch(probe_pack, elements / 2 / 128, 1, 1, 128, 1, 1, 0, stream, pack_args, nullptr), "Felis pack");
    void *args[] = {&deferred_scratch, &deferred_weight, params[1]};
    constexpr unsigned tiles = rows / 32 * (joined / 16);
    require(launch(probe_fused, tiles, 1, 1, 32, 1, 1, 0, stream, args, nullptr), "Felis gate plus SwiGLU");
    source = nullptr;
    deferred_scratch = deferred_weight = 0;
}

void prepare_lt() {
    if (!plan) {
        auto allocate = next<decltype(&cuMemAlloc)>("cuMemAlloc_v2");
        require(allocate(&workspace, workspace_size), "cuBLASLt workspace allocation");
        plan = plamo_lt_create(rows, joined, hidden, workspace_size);
    }
}

void launch_lt(void **params, cudaStream_t stream) {
    if (!source) {
        std::fprintf(stderr, "wide gate: missing activation conversion\n");
        std::abort();
    }
    prepare_lt();
    auto *planes = arg<__nv_bfloat16 *>(params, 0);
    auto *weight = arg<const void *>(params, 1);
    auto *out = arg<void *>(params, 2);
    pack<<<elements / 128, 128, 0, stream>>>(source, planes);
    require(cudaGetLastError(), "pack launch");
    plamo_lt_run(plan, planes, weight, out, 0.0f, reinterpret_cast<void *>(workspace), workspace_size, stream);
    plamo_lt_run(plan, planes + elements, weight, out, 1.0f, reinterpret_cast<void *>(workspace), workspace_size, stream);
    source = nullptr;
}
}

extern "C" CUresult cuModuleGetFunction(CUfunction *out, CUmodule module, const char *name) {
    static auto lookup = next<decltype(&cuModuleGetFunction)>("cuModuleGetFunction");
    CUresult status = lookup(out, module, name);
    if (status == CUDA_SUCCESS) {
        if (!std::strcmp(name, "bf16_mma_wide"))
            wide_mma = *out;
        else if (!std::strcmp(name, "round_input"))
            round_input = *out;
        else if (!std::strcmp(name, "finish_residual"))
            finish_residual = *out;
        else if (!std::strcmp(name, "plamo_kernel_swiglu"))
            swiglu = *out;
        else if (!std::strcmp(name, "select_head")) {
            select_head = *out;
            if (std::getenv("FELIS_WIDE_GATE_EAGER") && std::getenv("FELIS_WIDE_GATE_LT"))
                prepare_lt();
        }
    }
    return status;
}

extern "C" CUresult cuLaunchKernel(CUfunction kernel, unsigned gx, unsigned gy, unsigned gz,
                                    unsigned bx, unsigned by, unsigned bz, unsigned shared,
                                    CUstream stream, void **params, void **extra) {
    static auto launch = next<decltype(&cuLaunchKernel)>("cuLaunchKernel");
    static bool use_lt = std::getenv("FELIS_WIDE_GATE_LT") != nullptr;
    static bool fused = std::getenv("FELIS_WIDE_GATE_FUSED") != nullptr;
    static bool single = std::getenv("FELIS_WIDE_GATE_SINGLE") != nullptr;
    static const auto *directory = std::getenv("FELIS_WIDE_GATE_PTX");
    static const auto *logits = std::getenv("FELIS_WIDE_GATE_LOGITS");
    if (kernel == round_input && arg<int>(params, 2) == elements) {
        begin_interval(stream);
        if (use_lt || directory) {
            source = arg<const float *>(params, 0);
            return CUDA_SUCCESS;
        }
    }
    if (kernel == wide_mma && arg<int>(params, 3) == joined && arg<int>(params, 4) == hidden) {
        if (fused && directory && !use_lt) {
            deferred_scratch = arg<CUdeviceptr>(params, 0);
            deferred_weight = arg<CUdeviceptr>(params, 1);
            return CUDA_SUCCESS;
        }
        if (use_lt)
            launch_lt(params, stream);
        else if (directory)
            launch_native(params, stream, directory, single);
        else {
            auto status = launch(kernel, gx, gy, gz, bx, by, bz, shared, stream, params, extra);
            if (status)
                return status;
        }
        if (timing_path)
            require(cudaEventRecord(intervals.back().gate_end, stream), "gate event");
        return CUDA_SUCCESS;
    }
    if (kernel == swiglu && arg<int>(params, 2) == rows) {
        if (fused && directory && !use_lt) {
            launch_fused(params, stream, directory);
            if (timing_path)
                require(cudaEventRecord(intervals.back().gate_end, stream), "fused gate event");
        } else {
            auto status = launch(kernel, gx, gy, gz, bx, by, bz, shared, stream, params, extra);
            if (status)
                return status;
        }
        if (timing_path)
            require(cudaEventRecord(intervals.back().activation_end, stream), "activation event");
        return CUDA_SUCCESS;
    }
    if (logits && !captured && kernel == select_head)
        capture(logits, params, stream);
    auto status = launch(kernel, gx, gy, gz, bx, by, bz, shared, stream, params, extra);
    if (!status && timing_path && kernel == finish_residual && gx == rows)
        require(cudaEventRecord(intervals.back().mlp_end, stream), "MLP event");
    return status;
}

extern "C" CUresult cuCtxDestroy_v2(CUcontext context) {
    static auto destroy = next<decltype(&cuCtxDestroy_v2)>("cuCtxDestroy_v2");
    report_timings();
    auto unload = next<decltype(&cuModuleUnload)>("cuModuleUnload");
    for (auto module : modules) {
        if (module)
            require(unload(module), "Felis gate module release");
    }
    if (plan) {
        plamo_lt_destroy(plan);
        auto release = next<decltype(&cuMemFree)>("cuMemFree_v2");
        require(release(workspace), "cuBLASLt workspace release");
        plan = nullptr;
    }
    return destroy(context);
}
