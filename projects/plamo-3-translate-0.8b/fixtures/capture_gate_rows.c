#define _GNU_SOURCE
#include <cuda.h>
#include <dlfcn.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static CUfunction gate;
static FILE *report;
static unsigned visits;
static CUresult (*copy_to_host)(void *, CUdeviceptr, size_t);
static void check(CUresult status) { if (status != CUDA_SUCCESS) _Exit(122); }

CUresult cuModuleGetFunction(CUfunction *out, CUmodule module, const char *name) {
    static CUresult (*real)(CUfunction *, CUmodule, const char *);
    if (!real) real = dlsym(RTLD_NEXT, "cuModuleGetFunction");
    CUresult status = real(out, module, name);
    if (!status && !strcmp(name, "joined_gate")) gate = *out;
    return status;
}

CUresult cuLaunchKernel(CUfunction fn, unsigned gx, unsigned gy, unsigned gz,
                       unsigned bx, unsigned by, unsigned bz, unsigned shared,
                       CUstream stream, void **params, void **extra) {
    static CUresult (*real)(CUfunction, unsigned, unsigned, unsigned, unsigned,
                           unsigned, unsigned, unsigned, CUstream, void **, void **);
    if (!real) real = dlsym(RTLD_NEXT, "cuLaunchKernel");
    CUresult status = real(fn, gx, gy, gz, bx, by, bz, shared, stream, params, extra);
    if (status || fn != gate || visits >= 16 * 16) return status;
    unsigned layer = visits++ % 16;
    if (layer != 0 && layer != 7) return status;
    const char *path = getenv("FELIS_GATE_CAPTURE");
    if (!path) return status;
    if (!report) report = fopen(path, "wbx");
    if (!report) _Exit(123);
    if (!copy_to_host) copy_to_host = dlsym(RTLD_NEXT, "cuMemcpyDtoH_v2");
    float input[1536], output[12288];
    check(copy_to_host(input, *(CUdeviceptr *)params[27], sizeof input));
    check(copy_to_host(output, *(CUdeviceptr *)params[29], sizeof output));
    if (fwrite(&layer, sizeof layer, 1, report) != 1 ||
        fwrite(input, sizeof input, 1, report) != 1 ||
        fwrite(output, sizeof output, 1, report) != 1) _Exit(124);
    return status;
}

__attribute__((destructor)) static void close_capture(void) {
    if (getenv("FELIS_GATE_CAPTURE") && (!report || visits != 16 * 16 || fclose(report))) _Exit(125);
}
