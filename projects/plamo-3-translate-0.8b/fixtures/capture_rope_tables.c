// Test-only exact download capture, retaining the independent allocation observer.
#define cuMemcpyDtoH_v2 allocation_cuMemcpyDtoH_v2
#include "trace_cuda_allocations.c"
#undef cuMemcpyDtoH_v2
static FILE *capture;
int cuMemcpyDtoH_v2(void *dst, Device src, size_t bytes) {
    int status=allocation_cuMemcpyDtoH_v2(dst,src,bytes);
    if(status) return status;
    const char *path=getenv("PLAMO_ROPE_CAPTURE");
    if(!path) abort();
    if(!capture) { capture=fopen(path,"wx"); if(!capture) abort(); }
    if(fwrite(dst,1,bytes,capture)!=bytes || fflush(capture)) abort();
    return status;
}
__attribute__((destructor)) static void close_capture(void) {
    if(capture && fclose(capture)) abort();
}
