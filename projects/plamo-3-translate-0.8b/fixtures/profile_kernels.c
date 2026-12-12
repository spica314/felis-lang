// Explicit, single-host-thread diagnostic for native PLaMo fixtures.
// Driver API intervals include observer overhead when chaining other observers.
#include <dlfcn.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

struct function {
    void *handle;
    char name[128];
    struct function *next;
};

struct module {
    void *handle;
    void *context;
    unsigned long lifetime;
    struct function *functions;
    struct module *next;
};

static struct module *modules;
static unsigned long next_lifetime;
static FILE *trace;
static int trace_mode;
static int synchronize_launches = 1;

static void fail(const char *operation, int status) {
    fprintf(stderr, "PLaMo kernel profile: %s (status %d)\n", operation, status);
    exit(EXIT_FAILURE);
}

static void *next(const char *name) {
    void *fn = dlsym(RTLD_NEXT, name);
    if (!fn) fail(name, -1);
    return fn;
}

__attribute__((constructor)) static void open_trace(void) {
    const char *path = getenv("PLAMO_DRIVER_TRACE");
    if (!path) return;
    const char *mode = getenv("PLAMO_DRIVER_PROFILE_MODE");
    if (!mode || (strcmp(mode, "api") && strcmp(mode, "sync")))
        fail("PLAMO_DRIVER_PROFILE_MODE must be api or sync", -1);
    trace = fopen(path, "wx");
    if (!trace) fail("create driver trace", -1);
    trace_mode = 1;
    synchronize_launches = !strcmp(mode, "sync");
}

__attribute__((destructor)) static void close_trace(void) {
    if (trace && fclose(trace)) fail("close driver trace", -1);
}

static long long now_ns(void) {
    struct timespec time;
    if (clock_gettime(CLOCK_MONOTONIC, &time)) fail("read monotonic clock", -1);
    return (long long)time.tv_sec * 1000000000 + time.tv_nsec;
}

static long long trace_now(void) {
    return trace_mode ? now_ns() : 0;
}

static void trace_call(const char *op, unsigned long lifetime,
                       long long start, long long end, int status, size_t bytes) {
    if (trace && fprintf(trace, "{\"operation\":\"%s\",\"module_lifetime\":%lu,"
                                "\"start_ns\":%lld,\"end_ns\":%lld,\"status\":%d,"
                                "\"bytes\":%zu}\n",
                         op, lifetime, start, end, status, bytes) < 0)
        fail("write driver trace", -1);
}

static void remove_module(struct module **link) {
    struct module *module = *link;
    while (module->functions) {
        struct function *fn = module->functions;
        module->functions = fn->next;
        free(fn);
    }
    *link = module->next;
    free(module);
}

int cuModuleLoadData(void **out, const void *image) {
    int (*call)(void **, const void *) = next("cuModuleLoadData");
    long long start = trace_now();
    int status = call(out, image);
    long long end = trace_now();
    trace_call("module_load", status ? 0 : next_lifetime + 1, start, end, status, 0);
    if (status) return status;

    int (*get_current)(void **) = next("cuCtxGetCurrent");
    void *context = NULL;
    status = get_current(&context);
    if (status || !context) fail("get module context", status);

    struct module *module = malloc(sizeof *module);
    if (!module) fail("allocate module lifetime", -1);
    *module = (struct module){
        .handle = *out, .context = context, .lifetime = ++next_lifetime, .next = modules,
    };
    modules = module;
    return 0;
}

int cuModuleGetFunction(void **out, void *handle, const char *name) {
    int (*call)(void **, void *, const char *) = next("cuModuleGetFunction");
    long long start = trace_now();
    int status = call(out, handle, name);
    long long end = trace_now();

    struct module *module = modules;
    while (module && module->handle != handle) module = module->next;
    trace_call("function_lookup", module ? module->lifetime : 0, start, end, status, 0);
    if (status) return status;
    if (!module) fail("function lookup outside a recorded module lifetime", -1);
    for (struct function *fn = module->functions; fn; fn = fn->next) {
        if (fn->handle == *out && !strcmp(fn->name, name)) return 0;
    }
    struct function *fn = malloc(sizeof *fn);
    if (!fn || strlen(name) >= sizeof fn->name ||
        (trace_mode && name[strspn(name, "abcdefghijklmnopqrstuvwxyz"
                                        "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_.$")]))
        fail("record function name", -1);
    fn->handle = *out;
    strcpy(fn->name, name);
    fn->next = module->functions;
    module->functions = fn;
    return 0;
}

int cuModuleUnload(void *handle) {
    int (*call)(void *) = next("cuModuleUnload");
    long long start = trace_now();
    int status = call(handle);
    long long end = trace_now();

    struct module **link = &modules;
    while (*link && (*link)->handle != handle) link = &(*link)->next;
    trace_call("module_unload", *link ? (*link)->lifetime : 0, start, end, status, 0);
    if (status) return status;
    if (!*link) fail("unload outside a recorded module lifetime", -1);
    remove_module(link);
    return 0;
}

int cuCtxDestroy_v2(void *context) {
    int (*call)(void *) = next("cuCtxDestroy_v2");
    long long start = trace_now();
    int status = call(context);
    long long end = trace_now();
    trace_call("context_destroy", 0, start, end, status, 0);
    if (status) return status;

    struct module **link = &modules;
    while (*link) {
        if ((*link)->context == context) {
            trace_call("module_context_release", (*link)->lifetime, end, end, 0, 0);
            remove_module(link);
        }
        else link = &(*link)->next;
    }
    return 0;
}

int cuCtxSynchronize(void) {
    int (*call)(void) = next("cuCtxSynchronize");
    long long start = trace_now();
    int status = call();
    trace_call("runtime_sync", 0, start, trace_now(), status, 0);
    return status;
}

int cuMemAlloc_v2(uint64_t *out, size_t bytes) {
    int (*call)(uint64_t *, size_t) = next("cuMemAlloc_v2");
    long long start = trace_now();
    int status = call(out, bytes);
    trace_call("allocate", 0, start, trace_now(), status, bytes);
    return status;
}

int cuMemFree_v2(uint64_t device) {
    int (*call)(uint64_t) = next("cuMemFree_v2");
    long long start = trace_now();
    int status = call(device);
    trace_call("free", 0, start, trace_now(), status, 0);
    return status;
}

int cuMemcpyHtoD_v2(uint64_t device, const void *host, size_t bytes) {
    int (*call)(uint64_t, const void *, size_t) = next("cuMemcpyHtoD_v2");
    long long start = trace_now();
    int status = call(device, host, bytes);
    trace_call("upload", 0, start, trace_now(), status, bytes);
    return status;
}

int cuMemcpyDtoH_v2(void *host, uint64_t device, size_t bytes) {
    int (*call)(void *, uint64_t, size_t) = next("cuMemcpyDtoH_v2");
    long long start = trace_now();
    int status = call(host, device, bytes);
    trace_call("download", 0, start, trace_now(), status, bytes);
    return status;
}

int cuLaunchKernel(void *handle, unsigned gx, unsigned gy, unsigned gz,
                   unsigned bx, unsigned by, unsigned bz, unsigned shared,
                   void *stream, void **params, void **extra) {
    int (*call)(void *, unsigned, unsigned, unsigned, unsigned, unsigned, unsigned,
                unsigned, void *, void **, void **) = next("cuLaunchKernel");
    const struct module *module = modules;
    const struct function *fn = NULL;
    for (; module; module = module->next) {
        for (fn = module->functions; fn && fn->handle != handle; fn = fn->next) {}
        if (fn) break;
    }
    if (!fn) fail("launch outside a recorded function lifetime", -1);

    int (*sync)(void) = synchronize_launches ? next("cuCtxSynchronize") : NULL;
    long long before_sync = sync ? now_ns() : 0;
    if (sync) {
        int status = sync();
        if (status) fail("synchronize before launch", status);
    }
    long long start = now_ns();
    int status = call(handle, gx, gy, gz, bx, by, bz, shared, stream, params, extra);
    long long launch_end = trace_mode ? now_ns() : 0;
    if (sync && status) fail("launch", status);
    long long end = launch_end;
    if (sync) {
        int sync_status = sync();
        if (sync_status) fail("synchronize after launch", sync_status);
        end = now_ns();
    }

    int input = 0, output = 0;
    if (!strcmp(fn->name, "project")) {
        input = *(int *)params[4];
        output = *(int *)params[5];
    } else if (!strcmp(fn->name, "bf16_mma_tiled_row") ||
               !strcmp(fn->name, "bf16_mma_split_k_tiled_row")) {
        input = *(int *)params[4];
        output = *(int *)params[3];
    } else if (!strcmp(fn->name, "round_input")) {
        input = *(int *)params[2];
    }

    if (trace_mode) {
        if (sync)
            trace_call("observer_sync_before", module->lifetime, before_sync, start, 0, 0);
        if (fprintf(trace, "{\"operation\":\"launch\",\"kernel\":\"%s\",\"module_lifetime\":%lu,"
                           "\"input\":%d,\"output\":%d,\"grid\":[%u,%u,%u],\"block\":[%u,%u,%u],"
                           "\"start_ns\":%lld,\"end_ns\":%lld,\"status\":%d}\n",
                    fn->name, module->lifetime, input, output, gx, gy, gz, bx, by, bz,
                    start, launch_end, status) < 0)
            fail("write trace launch", -1);
        if (sync)
            trace_call("observer_sync_after", module->lifetime, launch_end, end, 0, 0);
        return status;
    }
    const char *path = getenv("PLAMO_KERNEL_TIMES");
    if (!path) fail("PLAMO_KERNEL_TIMES is required", -1);
    FILE *file = fopen(path, "a");
    if (!file) fail("open profile", -1);
    double seconds = (end - start) * 1e-9;
    if (fprintf(file, "{\"kernel\":\"%s\",\"module_lifetime\":%lu,"
                      "\"input\":%d,\"output\":%d,\"grid\":[%u,%u,%u],"
                      "\"block\":[%u,%u,%u],\"start_ns\":%lld,\"seconds\":%.9f}\n",
                fn->name, module->lifetime, input, output, gx, gy, gz, bx, by, bz, start, seconds) < 0)
        fail("write profile", -1);
    if (fclose(file)) fail("close profile", -1);
    return 0;
}
