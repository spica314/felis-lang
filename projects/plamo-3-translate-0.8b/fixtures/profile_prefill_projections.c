// CUDA Driver observer for a single PLaMo CLI prefill. Each output row contains
// a projection's shape, CUDA event duration, and optional output bytes digest.
// FP16 gate/up is fused with SwiGLU, so its digest covers the packed activations.
#define _GNU_SOURCE
#include <cuda.h>
#include <dlfcn.h>
#include <openssl/sha.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

struct Projection {
    int rows, width, inner;
    CUevent start, stop;
    unsigned char digest[SHA256_DIGEST_LENGTH];
};

static CUfunction projection_entry, gate_entry, down_entry, fp16_gate_entry, fp16_down_entry;
static struct Projection records[64];
static size_t used;
static const char *report_path;
static int capture_bits;

static void require(CUresult status, const char *operation) {
    if (status != CUDA_SUCCESS) {
        fprintf(stderr, "prefill projection observer: %s failed (%d)\n", operation, status);
        exit(1);
    }
}

static void *driver(const char *name) {
    void *symbol = dlsym(RTLD_NEXT, name);
    if (!symbol) {
        fprintf(stderr, "prefill projection observer: missing %s\n", name);
        exit(1);
    }
    return symbol;
}

CUresult CUDAAPI cuModuleGetFunction(CUfunction *function, CUmodule module, const char *name) {
    static __typeof__(&cuModuleGetFunction) real;
    if (!real) real = driver("cuModuleGetFunction");
    CUresult status = real(function, module, name);
    if (status == CUDA_SUCCESS) {
        if (!strcmp(name, "bf16_mma_prefill")) projection_entry = *function;
        if (!strcmp(name, "bf16_mma_prefill_gate")) gate_entry = *function;
        if (!strcmp(name, "bf16_mma_prefill_down")) down_entry = *function;
        if (!strcmp(name, "fp16_mma_prefill_gate")) fp16_gate_entry = *function;
        if (!strcmp(name, "fp16_mma_prefill_down")) fp16_down_entry = *function;
    }
    return status;
}

CUresult CUDAAPI cuLaunchKernel(CUfunction function, unsigned gx, unsigned gy, unsigned gz,
                               unsigned bx, unsigned by, unsigned bz, unsigned shared,
                               CUstream stream, void **params, void **extra) {
    static __typeof__(&cuLaunchKernel) real;
    if (!real) {
        real = driver("cuLaunchKernel");
        report_path = getenv("PLAMO_PREFILL_PROJECTION_REPORT");
        capture_bits = getenv("PLAMO_PREFILL_CAPTURE_BITS") != NULL;
    }
    int gate = function == gate_entry || function == fp16_gate_entry;
    int down = function == down_entry || function == fp16_down_entry;
    if (!report_path || (function != projection_entry && !gate && !down))
        return real(function, gx, gy, gz, bx, by, bz, shared, stream, params, extra);

    if (used == sizeof records / sizeof *records || !params || extra) {
        fprintf(stderr, "prefill projection observer: unexpected launch\n");
        exit(1);
    }
    struct Projection *entry = &records[used++];
    if (gate || down) {
        entry->rows = *(int *)params[3];
        entry->width = gate ? 12288 : 1536;
        entry->inner = gate ? 1536 : 6144;
    } else {
        entry->width = *(int *)params[3];
        entry->inner = *(int *)params[4];
        entry->rows = *(int *)params[5];
    }
    require(cuEventCreate(&entry->start, CU_EVENT_DEFAULT), "create start");
    require(cuEventCreate(&entry->stop, CU_EVENT_DEFAULT), "create stop");
    require(cuEventRecord(entry->start, stream), "record start");
    require(real(function, gx, gy, gz, bx, by, bz, shared, stream, params, extra), "launch");
    require(cuEventRecord(entry->stop, stream), "record stop");
    if (capture_bits) {
        size_t bytes = (size_t)entry->rows * entry->width * sizeof(float);
        CUdeviceptr source = *(CUdeviceptr *)params[2];
        if (function == fp16_gate_entry) {
            source = *(CUdeviceptr *)params[0] + (size_t)entry->rows * 1536 * sizeof(unsigned int);
            bytes = (size_t)entry->rows * 6144 * sizeof(unsigned short);
        }
        void *output = malloc(bytes);
        if (!output) exit(1);
        require(cuEventSynchronize(entry->stop), "wait for output");
        require(cuMemcpyDtoH(output, source, bytes), "copy output");
        if (!SHA256(output, bytes, entry->digest)) exit(1);
        free(output);
    }
    return CUDA_SUCCESS;
}

CUresult CUDAAPI cuCtxDestroy(CUcontext context) {
    __typeof__(&cuCtxDestroy) real = driver("cuCtxDestroy_v2");
    if (report_path) {
        FILE *report = fopen(report_path, "wx");
        if (!report) {
            perror(report_path);
            exit(1);
        }
        for (size_t i = 0; i < used; ++i) {
            struct Projection *entry = &records[i];
            float ms = 0.0f;
            require(cuEventSynchronize(entry->stop), "wait for timing");
            require(cuEventElapsedTime(&ms, entry->start, entry->stop), "read timing");
            require(cuEventDestroy(entry->start), "destroy start");
            require(cuEventDestroy(entry->stop), "destroy stop");
            fprintf(report, "%d,%d,%d,%.6f", entry->rows, entry->width, entry->inner, ms);
            if (capture_bits) {
                fputc(',', report);
                for (size_t j = 0; j < sizeof entry->digest; ++j)
                    fprintf(report, "%02x", entry->digest[j]);
            }
            fputc('\n', report);
        }
        if (fclose(report)) exit(1);
    }
    return real(context);
}
