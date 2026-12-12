// Experimental CUDA Driver observer for the fixed single-request packed PLaMo CLI.
#define _GNU_SOURCE
#include <cuda.h>
#include <dlfcn.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <stdio.h>

typedef CUresult (*launch_fn)(CUfunction,unsigned,unsigned,unsigned,unsigned,unsigned,unsigned,unsigned,CUstream,void **,void **);
typedef CUresult (*lookup_fn)(CUfunction *,CUmodule,const char *);
struct weight { CUdeviceptr original, tiled; };
static struct weight layouts[32];
static unsigned count, conversions;
static size_t bytes;
static CUfunction original, tiled, transform, pack_weights;
static CUmodule mma_module, copy_module;
static int finished;

static void check(CUresult result) { if (result != CUDA_SUCCESS) _Exit(101); }
CUresult cuModuleGetFunction(CUfunction *out, CUmodule m, const char *name) {
    lookup_fn lookup=dlsym(RTLD_NEXT, "cuModuleGetFunction");
    CUresult s=lookup(out,m,name);
    if (!s && !strcmp(name,"bf16_mma_aligned16")) original=*out;
    if (!s && !strcmp(name,"pack_head_words")) pack_weights=*out;
    return s;
}

static void load(void) {
    CUresult (*load_module)(CUmodule *,const char *)=dlsym(RTLD_NEXT,"cuModuleLoad");
    lookup_fn lookup=dlsym(RTLD_NEXT,"cuModuleGetFunction");
    const char *mma=getenv("FELIS_TILE_MMA");
    const char *copy=getenv("FELIS_TILE_COPY");
    if(!mma || !copy) _Exit(102);
    check(load_module(&mma_module,mma));
    check(load_module(&copy_module,copy));
    check(lookup(&tiled,mma_module,"bf16_mma_aligned16"));
    check(lookup(&transform,copy_module,"tile_pairs"));
}
static CUdeviceptr get_tiled(CUdeviceptr src,int n,int k,CUstream stream,launch_fn launch) {
    for(unsigned i=0;i<count;++i) if(layouts[i].original==src) return layouts[i].tiled;
    if(count==32) _Exit(103);
    CUresult (*allocate)(CUdeviceptr *,size_t)=dlsym(RTLD_NEXT,"cuMemAlloc_v2");
    int words=n*k/2;
    size_t needed=sizeof(uint32_t)*words;
    CUdeviceptr dst;
    check(allocate(&dst,needed));
    void *args[]={&src,&dst,&k,&words};
    check(launch(transform,(words+255)/256,1,1,256,1,1,0,stream,args,NULL));
    layouts[count++]=(struct weight){src,dst};
    bytes+=needed;
    ++conversions;
    return dst;
}
static void capture(CUdeviceptr address, int n) {
    static unsigned count;
    const char *name=getenv("FELIS_TILE_OUTPUT");
    if(!name || count==2) return;
    FILE *f=fopen(name,count?"ab":"wbx");
    if(!f) _Exit(107);
    size_t elements=(size_t)n*16;
    float *data=malloc(elements*sizeof(float));
    CUresult (*copy)(void *,CUdeviceptr,size_t)=dlsym(RTLD_NEXT,"cuMemcpyDtoH_v2");
    if(!data) _Exit(108);
    check(copy(data,address,elements*sizeof(float)));
    if(fwrite(data,sizeof(float),elements,f)!=elements || fclose(f)) _Exit(109);
    free(data);
    ++count;
}

CUresult cuLaunchKernel(CUfunction f,unsigned gx,unsigned gy,unsigned gz,unsigned bx,unsigned by,unsigned bz,
                       unsigned shared,CUstream stream,void **params,void **extra) {
    static launch_fn launch;
    if (!launch) launch=dlsym(RTLD_NEXT,"cuLaunchKernel");
    // The loader uses these fixed grids for gate/up and down pair packing.
    // The resident variant performs the tiling before the initialization marker.
    int resident = getenv("FELIS_TILE_AT_LOAD") != NULL;
    if(resident && f==pack_weights && (gx==73728 || gx==36864)) {
        CUresult status=launch(f,gx,gy,gz,bx,by,bz,shared,stream,params,extra);
        if(status) return status;
        const char *mode=getenv("FELIS_TILE_MODE");
        if(mode && (!strcmp(mode,"base") || (!strcmp(mode,"gate") && gx==36864))) return status;
        int n=gx==73728?12288:1536;
        int k=gx==73728?1536:6144;
        if(!tiled) load();
        (void)get_tiled(*(CUdeviceptr *)params[1],n,k,stream,launch);
        return status;
    }
    if(f!=original || finished) return launch(f,gx,gy,gz,bx,by,bz,shared,stream,params,extra);
    int n=*(int *)params[3],k=*(int *)params[4];
    int is_gate=n==12288 && k==1536, is_down=n==1536 && k==6144;
    if(!is_gate && !is_down) _Exit(104);
    const char *mode=getenv("FELIS_TILE_MODE");
    if (mode && !strcmp(mode,"base")) {
        CUresult status=launch(f,gx,gy,gz,bx,by,bz,shared,stream,params,extra);
        if(!status) capture(*(CUdeviceptr *)params[2],n);
        return status;
    }
    if (mode && !strcmp(mode,"gate") && is_down) return launch(f,gx,gy,gz,bx,by,bz,shared,stream,params,extra);
    if(!tiled) load();
    CUdeviceptr w=get_tiled(*(CUdeviceptr *)params[1],n,k,stream,launch);
    void *args[]={params[0],&w,params[2],params[3],params[4]};
    CUresult status=launch(tiled,gx,gy,gz,bx,by,bz,shared,stream,args,extra);
    if(!status) capture(*(CUdeviceptr *)params[2],n);
    return status;
}
static void release(void) {
    CUresult (*free_device)(CUdeviceptr)=dlsym(RTLD_NEXT,"cuMemFree_v2");
    CUresult (*unload)(CUmodule)=dlsym(RTLD_NEXT,"cuModuleUnload");
    for(unsigned i=0;i<count;++i) check(free_device(layouts[i].tiled));
    check(unload(copy_module));
    check(unload(mma_module));
    const char *file=getenv("FELIS_TILE_LEDGER");
    if(file) {
        FILE *out=fopen(file,"wx");
        if(!out) _Exit(105);
        fprintf(out,"{\"conversions\":%u,\"peak_tiled_bytes\":%zu,\"frees\":%u}\n",conversions,bytes,count);
        if(fclose(out)) _Exit(106);
    }
    count=0;
    finished=1;
}
CUresult cuMemcpyDtoH_v2(void *host,CUdeviceptr device,size_t size) {
    static CUresult (*copy)(void *,CUdeviceptr,size_t);
    if(!copy) copy=dlsym(RTLD_NEXT,"cuMemcpyDtoH_v2");
    CUresult s=copy(host,device,size);
    if(!s && count && size==4 && !getenv("FELIS_TILE_AT_LOAD")) release();
    return s;
}
CUresult cuCtxDestroy_v2(CUcontext context) {
    CUresult (*destroy)(CUcontext)=dlsym(RTLD_NEXT,"cuCtxDestroy_v2");
    if(count) release();
    return destroy(context);
}
