/* Test-only Driver: make context lifetime, pointer identity and device release
 * observable without an installed CUDA driver. Never linked into Felis output. */
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
static int context_live, device_live;
static uint64_t device;
static const void *host;
static void require(int ok) { if (!ok) _exit(93); }
int cuInit(unsigned flags) { require(!flags); return 0; }
int cuDeviceGet(int *out, int ordinal) { require(!ordinal); *out=0; return 0; }
int cuCtxCreate_v2(void **out, unsigned flags, int dev) {
    require(!context_live && !flags && !dev); context_live=1;
    *out=(void*)0x1234; write(1,"C",1); return 0;
}
int cuMemAlloc_v2(uint64_t *out, size_t size) {
    require(context_live && !device_live && size==8);
    if (getenv("FELIS_GRAPH_ALLOC_FAIL")) { *out=0xdead; return 2; }
    device=(uint64_t)malloc(size); require(device!=0);
    *out=device; device_live=1; write(1,"A",1); return 0;
}
int cuMemcpyHtoD_v2(uint64_t dst, const void *src, size_t n) {
    require(context_live && device_live && dst==device && n==8);
    host=src; if(getenv("FELIS_GRAPH_TRANSFER_FAIL")) return 9;
    memcpy((void*)dst,src,n); return 0;
}
int cuMemcpyDtoH_v2(void *dst, uint64_t src, size_t n) {
    require(context_live && device_live && src==device && dst==host && n==8);
    if(getenv("FELIS_GRAPH_TRANSFER_FAIL")) return 9;
    memcpy(dst,(void*)src,n); return 0;
}
int cuCtxSynchronize(void) { require(context_live); return 0; }
int cuMemFree_v2(uint64_t ptr) {
    require(context_live && device_live && ptr==device);
    free((void*)ptr); device_live=0; write(1,"F",1); return 0;
}
int cuCtxDestroy_v2(void *ctx) {
    require(context_live && !device_live && ctx==(void*)0x1234);
    context_live=0; write(1,"X",1); return 0;
}
