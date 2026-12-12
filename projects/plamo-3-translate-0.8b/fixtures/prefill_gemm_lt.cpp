// Explicit BF16 input, FP32 accumulator/output. PyTorch owns all device buffers.
#include <cublasLt.h>
#include <cuda_runtime.h>
#include <cstdio>
#include <cstdlib>
#include <new>

namespace {
void checked(cublasStatus_t status, const char *operation) {
    if (status != CUBLAS_STATUS_SUCCESS) {
        std::fprintf(stderr, "%s: cuBLAS status %d\n", operation, int(status));
        std::abort();
    }
}
struct Plan {
    cublasLtHandle_t handle;
    cublasLtMatmulDesc_t multiply;
    cublasLtMatrixLayout_t a,b,c;
    cublasLtMatmulAlgo_t algorithm;
};
void layout(cublasLtMatrixLayout_t *out,cudaDataType_t kind,int rows,int cols) {
    checked(cublasLtMatrixLayoutCreate(out,kind,rows,cols,cols),"matrix layout");
    cublasLtOrder_t order=CUBLASLT_ORDER_ROW;
    checked(cublasLtMatrixLayoutSetAttribute(*out,CUBLASLT_MATRIX_LAYOUT_ORDER,&order,sizeof order),"row order");
}
}
extern "C" void *plamo_lt_create(int rows,int output,int input,size_t workspace_bytes) {
    auto *p = new Plan;
    checked(cublasLtCreate(&p->handle),"create");
    checked(cublasLtMatmulDescCreate(&p->multiply,CUBLAS_COMPUTE_32F,CUDA_R_32F),"matmul descriptor");
    cublasOperation_t trans=CUBLAS_OP_T;
    checked(cublasLtMatmulDescSetAttribute(p->multiply,CUBLASLT_MATMUL_DESC_TRANSB,&trans,sizeof trans),"transpose weight");
    layout(&p->a,CUDA_R_16BF,rows,input);
    layout(&p->b,CUDA_R_16BF,output,input);
    layout(&p->c,CUDA_R_32F,rows,output);
    cublasLtMatmulPreference_t preference;
    checked(cublasLtMatmulPreferenceCreate(&preference),"create preference");
    checked(cublasLtMatmulPreferenceSetAttribute(preference,CUBLASLT_MATMUL_PREF_MAX_WORKSPACE_BYTES,
                                                &workspace_bytes,sizeof workspace_bytes),"workspace limit");
    cublasLtMatmulHeuristicResult_t candidate{};
    int count=0;
    auto status=cublasLtMatmulAlgoGetHeuristic(p->handle,p->multiply,p->a,p->b,p->c,p->c,
                                               preference,1,&candidate,&count);
    checked(cublasLtMatmulPreferenceDestroy(preference),"destroy preference");
    checked(status,"heuristic");
    if (count != 1) std::abort();
    p->algorithm=candidate.algo;
    return p;
}
extern "C" void plamo_lt_run(void *plan,const void *a,const void *b,void *out,float beta,
                            void *workspace,size_t workspace_bytes,cudaStream_t stream) {
    constexpr float alpha=1.0f;
    const auto *p=static_cast<const Plan*>(plan);
    checked(cublasLtMatmul(p->handle,p->multiply,&alpha,a,p->a,b,p->b,&beta,out,p->c,out,p->c,
                           &p->algorithm,workspace,workspace_bytes,stream),"multiply");
}
extern "C" void plamo_lt_destroy(void *plan) {
    auto *p=static_cast<Plan*>(plan);
    checked(cublasLtMatrixLayoutDestroy(p->a),"destroy A");
    checked(cublasLtMatrixLayoutDestroy(p->b),"destroy B");
    checked(cublasLtMatrixLayoutDestroy(p->c),"destroy C");
    checked(cublasLtMatmulDescDestroy(p->multiply),"destroy multiply");
    checked(cublasLtDestroy(p->handle),"destroy handle");
    delete p;
}
