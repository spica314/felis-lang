// Test-only LD_PRELOAD observer. No CUDA headers or runtime changes required.
// Run real driver operations through RTLD_NEXT; record retained bytes/counts.
#include <dlfcn.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef unsigned long long Device;
static struct { Device ptr; size_t bytes; } owners[4096];
static size_t live, peak, allocations, frees, launches, uploads, downloads;
static void *driver(const char *name) {
    void *p = dlsym(RTLD_NEXT, name);
    if (!p) { fprintf(stderr, "trace missing CUDA symbol %s\n", name); abort(); }
    return p;
}
// Optional ordered events expose allocation/transfer and scalar launch boundaries.
static void event(const char *kind, size_t bytes) {
    const char *path=getenv("GPT2_CUDA_EVENTS"); if(!path) return;
    FILE *f=fopen(path,"a"); if(!f) abort();
    fprintf(f,"{\"event\":\"%s\",\"bytes\":%zu}\n",kind,bytes);
    if(fclose(f)) abort();
}
static struct { void *fn; char name[128]; } functions[4096];
int cuModuleGetFunction(void **fn, void *module, const char *name) {
    int (*call)(void **,void *,const char *)=driver("cuModuleGetFunction");
    int status=call(fn,module,name);
    if(status==0) {
        size_t i; for(i=0;i<4096 && functions[i].fn && functions[i].fn!=*fn;++i) {}
        if(i==4096 || strlen(name)>=sizeof functions[i].name) abort();
        functions[i].fn=*fn; strcpy(functions[i].name,name);
    }
    return status;
}
static void launch_event(void *fn, void **params) {
    const char *path=getenv("GPT2_CUDA_EVENTS"); if(!path) return;
    size_t i; for(i=0;i<4096 && functions[i].fn!=fn;++i) {}
    if(i==4096) abort();
    const char *name=functions[i].name;
    int first=0,last=0;
    if(!strcmp(name,"block_kernel_matmul_bias")) { first=4;last=7; }
    else if(!strcmp(name,"block_kernel_layer_norm")) { first=4;last=6; }
    else if(!strcmp(name,"block_kernel_cache_store")) { first=3;last=7; }
    else if(!strcmp(name,"block_kernel_cached_scores") || !strcmp(name,"block_kernel_cached_context")) { first=3;last=7; }
    else if(!strcmp(name,"block_kernel_cached_softmax")) { first=2;last=4; }
    else if(!strcmp(name,"cached_cache_store")) { first=2;last=6; }
    else if(!strcmp(name,"cached_gqa_scores") || !strcmp(name,"cached_gqa_context")) { first=3;last=9; }
    else if(!strcmp(name,"cached_causal_softmax")) { first=2;last=7; }
    else if(!strcmp(name,"kernel_matmul")) { first=3;last=6; }
    else if(!strcmp(name,"kernel_rms_norm")) { first=3;last=5; }
    else if(!strcmp(name,"kernel_swiglu")) { first=3;last=4; }
    FILE *f=fopen(path,"a"); if(!f) abort();
    fprintf(f,"{\"event\":\"launch\",\"name\":\"%s\",\"scalars\":[",name);
    for(int j=first;j<last;++j) fprintf(f,"%s%d",j==first?"":",",*(int32_t *)params[j]);
    fprintf(f,"]}\n"); if(fclose(f)) abort();
}
int cuMemAlloc_v2(Device *ptr, size_t bytes) {
    int (*call)(Device *, size_t) = driver("cuMemAlloc_v2");
    int status = call(ptr, bytes);
    if (status == 0) {
        size_t i;
        for (i=0; i<4096 && owners[i].bytes; ++i) {}
        if (i==4096) abort();
        owners[i].ptr=*ptr; owners[i].bytes=bytes;
        event("alloc",bytes);
        live+=bytes; if(live>peak) peak=live; ++allocations;
    }
    return status;
}
int cuMemFree_v2(Device ptr) {
    int (*call)(Device) = driver("cuMemFree_v2");
    int status = call(ptr);
    if(status==0) {
        size_t i;
        for(i=0; i<4096 && (!owners[i].bytes || owners[i].ptr!=ptr); ++i) {}
        if(i==4096) abort();
        event("free",owners[i].bytes);
        live-=owners[i].bytes; owners[i].bytes=0; ++frees;
    }
    return status;
}
int cuMemcpyHtoD_v2(Device dst, const void *src, size_t bytes) {
    int (*call)(Device,const void *,size_t)=driver("cuMemcpyHtoD_v2");
    event("upload",bytes); ++uploads; return call(dst,src,bytes);
}
int cuMemcpyDtoH_v2(void *dst, Device src, size_t bytes) {
    int (*call)(void *,Device,size_t)=driver("cuMemcpyDtoH_v2");
    event("download",bytes); ++downloads; return call(dst,src,bytes);
}
int cuLaunchKernel(void *fn, unsigned gx,unsigned gy,unsigned gz,unsigned bx,unsigned by,unsigned bz,unsigned shared,void *stream,void **params,void **extra) {
    int (*call)(void *,unsigned,unsigned,unsigned,unsigned,unsigned,unsigned,unsigned,void *,void **,void **)=driver("cuLaunchKernel");
    launch_event(fn,params); ++launches; return call(fn,gx,gy,gz,bx,by,bz,shared,stream,params,extra);
}
__attribute__((destructor)) static void report(void) {
    const char *path=getenv("GPT2_CUDA_TRACE"); if(!path) return;
    FILE *f=fopen(path,"w"); if(!f) abort();
    fprintf(f,"{\"allocations\":%zu,\"frees\":%zu,\"live_bytes\":%zu,\"peak_bytes\":%zu,\"launches\":%zu,\"uploads\":%zu,\"downloads\":%zu}\n",allocations,frees,live,peak,launches,uploads,downloads);
    if(fclose(f)) abort();
}
