#define _GNU_SOURCE
#include <cuda.h>
#include <dlfcn.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static CUfunction merge;
static CUdeviceptr layer_gates[16];
static int layer_count, saved;
static FILE *report;
static CUresult (*copy_to_host)(void *, CUdeviceptr, size_t);

CUresult cuModuleGetFunction(CUfunction *out, CUmodule module, const char *name) {
    static CUresult (*real)(CUfunction *, CUmodule, const char *);
    if (!real) real = dlsym(RTLD_NEXT, "cuModuleGetFunction");
    CUresult status = real(out, module, name);
    if (!status && !strcmp(name, "joined_softmax_context_merge")) merge = *out;
    return status;
}

static void save(void *parameter, size_t count) {
    float *data = malloc(count * sizeof *data);
    if (!data || copy_to_host(data, *(CUdeviceptr *)parameter, count * sizeof *data) ||
        fwrite(data, sizeof *data, count, report) != count) _Exit(124);
    free(data);
}

CUresult cuLaunchKernel(CUfunction fn, unsigned gx, unsigned gy, unsigned gz,
                       unsigned bx, unsigned by, unsigned bz, unsigned shared,
                       CUstream stream, void **params, void **extra) {
    static CUresult (*real)(CUfunction, unsigned, unsigned, unsigned, unsigned,
                           unsigned, unsigned, unsigned, CUstream, void **, void **);
    if (!real) real = dlsym(RTLD_NEXT, "cuLaunchKernel");
    CUresult status = real(fn, gx, gy, gz, bx, by, bz, shared, stream, params, extra);
    const char *capture = getenv("FELIS_ATTN_CAPTURE");
    if (status || fn != merge || !capture) return status;
    const char *requested = getenv("FELIS_ATTN_LENGTH");
    if (!requested) _Exit(121);
    // The same resident gate owner identifies a layer in both token-major
    // and chunked schedules. First visits still follow model layer order.
    CUdeviceptr gate = *(CUdeviceptr *)params[28];
    int layer = 0;
    while (layer < layer_count && layer_gates[layer] != gate) ++layer;
    if (layer == layer_count) {
        if (layer_count == 16) _Exit(122);
        layer_gates[layer_count++] = gate;
    }
    int length = atoi(requested);
    if (length != 512 && length != 1024) _Exit(121);
    int count = *(int *)params[38] + 1;
    if (layer != 0 && layer != 7) return status;
    if (count < length - 15 || count > length) return status;
    int heads = *(int *)params[36], window = *(int *)params[39];
    if (heads != 16 || count > window) _Exit(122);
    if (!report) report = fopen(capture, "wbx");
    if (!report) _Exit(123);
    if (!copy_to_host) copy_to_host = dlsym(RTLD_NEXT, "cuMemcpyDtoH_v2");
    int header[] = {layer, count, window};
    if (fwrite(header, sizeof header, 1, report) != 1) _Exit(125);
    save(params[15], 16 * 128);
    save(params[19], 16 * 128);
    if (count == length) {
        save(params[16], count * 128);
        save(params[13], count * 128);
    }
    ++saved;
    return status;
}

__attribute__((destructor)) static void close_capture(void) {
    if (getenv("FELIS_ATTN_CAPTURE") && (!report || saved != 32 || fclose(report))) _Exit(126);
}
