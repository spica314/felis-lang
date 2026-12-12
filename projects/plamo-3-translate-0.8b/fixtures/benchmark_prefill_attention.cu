// Isolate K/V reuse with the same causal/local masking and tile math.
#include <cuda_runtime.h>
#include <algorithm>
#include <array>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <iostream>
#include <vector>

namespace {
constexpr int rows = 16;
constexpr int heads = 16;
constexpr int dim = 128;
constexpr int width = 64;
constexpr unsigned full = 0xffffffffu;
struct Capture {
    std::vector<float> query = std::vector<float>(rows * heads * dim);
    std::vector<float> result = std::vector<float>(rows * heads * dim);
    std::vector<float> key, value;
    int window = 0;
};

void check(cudaError_t status) {
    if (status != cudaSuccess) {
        std::fprintf(stderr, "CUDA error: %s\n", cudaGetErrorString(status));
        std::exit(2);
    }
}

__device__ float warp_sum(float x) {
    for (int stride = 16; stride; stride >>= 1) x += __shfl_xor_sync(full, x, stride);
    return x;
}

__device__ float warp_max(float x) {
    for (int stride = 16; stride; stride >>= 1) x = fmaxf(x, __shfl_xor_sync(full, x, stride));
    return x;
}

template<int Group>
__global__ void tile(const float *q, const float *k, const float *v, float *split,
                     int count, int window, int first_query) {
    __shared__ float probability[Group][width];
    __shared__ float maximum[Group], mass[Group];
    int lane = threadIdx.x % 32, warp = threadIdx.x / 32;
    int tile_id = blockIdx.x, head = blockIdx.y, query = blockIdx.z * Group;
    int base_key = tile_id * width;
    int tile_count = gridDim.x;
    float queries[Group][4];
    #pragma unroll
    for (int r = 0; r < Group; ++r)
        #pragma unroll
        for (int j = 0; j < 4; ++j)
            queries[r][j] = q[((query+r)*heads+head)*dim+lane+32*j];
    for (int s = warp; s < width; s += 4) {
        int index = base_key + s;
        float kv[4] = {};
        if (index < count && index <= first_query + query + Group - 1) {
            #pragma unroll
            for (int j = 0; j < 4; ++j) kv[j] = k[index*dim+lane+32*j];
        }
        #pragma unroll
        for (int r = 0; r < Group; ++r) {
            int position = first_query + query + r;
            float dot = queries[r][0] * kv[0] + queries[r][1] * kv[1];
            dot = (dot + queries[r][2] * kv[2]) + queries[r][3] * kv[3];
            dot = warp_sum(dot);
            if (!lane) probability[r][s] = index <= position && index > position-window ?
                dot / 11.313708498984761f : -INFINITY;
        }
    }
    __syncthreads();
    if (warp < Group) {
        float x = probability[warp][lane];
        float y = probability[warp][lane+32];
        float top = warp_max(fmaxf(x,y));
        float a = isfinite(x) ? expf(x-top) : 0.0f;
        float b = isfinite(y) ? expf(y-top) : 0.0f;
        float total = warp_sum(a+b);
        probability[warp][lane] = a;
        probability[warp][lane+32] = b;
        if (!lane) {
            maximum[warp] = top;
            mass[warp] = total;
        }
    }
    __syncthreads();
    float weighted[Group] = {};
    for (int s = 0; s < width; ++s) {
        int index = base_key + s;
        if (index >= count || index > first_query+query+Group-1) break;
        if (index <= first_query+query-window) continue;
        float value = v[index*dim+threadIdx.x];
        #pragma unroll
        for (int r = 0; r < Group; ++r) weighted[r] += probability[r][s] * value;
    }
    #pragma unroll
    for (int r = 0; r < Group; ++r) {
        float *record = split + (((query+r)*heads+head)*tile_count+tile_id)*(dim+2);
        if (!threadIdx.x) {
            record[0] = maximum[r];
            record[1] = mass[r];
        }
        record[2+threadIdx.x] = weighted[r];
    }
}

__global__ void merge(const float *split, float *out, int tiles) {
    const float *part = split + (blockIdx.x * tiles) * (dim + 2);
    float maximum = -INFINITY;
    for (int i=0; i<tiles; ++i) maximum=fmaxf(maximum,part[i*(dim+2)]);
    float mass=0.0f, value=0.0f;
    for (int i=0; i<tiles; ++i) {
        const float *record=part+i*(dim+2);
        if (record[1]>0) {
            float scale=expf(record[0]-maximum);
            mass+=scale*record[1];
            value+=scale*record[2+threadIdx.x];
        }
    }
    out[blockIdx.x*dim+threadIdx.x]=value/mass;
}

template<int Group>
void run(const float *q, const float *k, const float *v, float *partial, float *out, int count, int window) {
    int tiles=(count+width-1)/width;
    tile<Group><<<dim3(tiles,heads,rows/Group),dim>>>(q,k,v,partial,count,window,count-rows);
    merge<<<rows*heads,dim>>>(partial,out,tiles);
}

float *upload(const std::vector<float>& data) {
    float *out;
    check(cudaMalloc(&out, data.size()*sizeof(float)));
    check(cudaMemcpy(out,data.data(),data.size()*sizeof(float),cudaMemcpyHostToDevice));
    return out;
}

bool check_output(const std::vector<float>& actual, const std::vector<float>& ref, float &error) {
    error=0;
    for (size_t i=0;i<ref.size();++i) {
        float diff=std::abs(actual[i]-ref[i]);
        error=std::max(error,diff);
        if (!std::isfinite(actual[i]) || diff>5e-6f+1e-5f*std::abs(ref[i])) return false;
    }
    return true;
}

std::vector<float> reference(const Capture &c,int count,int window) {
    std::vector<float> out(rows*heads*dim);
    std::vector<double> score(count);
    for(int r=0;r<rows;++r) {
        int end=count-rows+r+1, begin=std::max(0,end-window);
        for(int h=0;h<heads;++h) {
            int offset=(r*heads+h)*dim;
            double max=-INFINITY;
            for(int j=begin;j<end;++j) {
                double accum=0;
                for(int i=0;i<dim;++i) accum+=double(c.query[offset+i])*c.key[j*dim+i];
                score[j]=accum/std::sqrt(double(dim));
                max=std::max(max,score[j]);
            }
            double denominator=0;
            std::array<double,dim> weighted{};
            for(int j=begin;j<end;++j) {
                double p=std::exp(score[j]-max);
                denominator+=p;
                for(int i=0;i<dim;++i) weighted[i]+=p*c.value[j*dim+i];
            }
            for(int i=0;i<dim;++i) out[offset+i]=float(weighted[i]/denominator);
        }
    }
    return out;
}

std::array<Capture,2> read_data(int n,const char *path) {
    std::ifstream in(path,std::ios::binary);
    std::array<Capture,2> data;
    std::array<std::array<bool,rows>,2> seen{};
    for (int sample = 0; sample < rows * 2; ++sample) {
        int hdr[3];
        in.read(reinterpret_cast<char*>(hdr), sizeof hdr);
        if (!in || (hdr[0] != 0 && hdr[0] != 7) || hdr[2] < n) std::exit(3);
        int layer = hdr[0] == 7 ? 1 : 0;
        int r = hdr[1] - (n - rows + 1);
        if (r < 0 || r >= rows || seen[layer][r]) std::exit(3);
        seen[layer][r] = true;
        Capture &item = data[layer];
        if (item.window && item.window != hdr[2]) std::exit(3);
        item.window = hdr[2];
        in.read(reinterpret_cast<char*>(item.query.data()+r*heads*dim),heads*dim*sizeof(float));
        in.read(reinterpret_cast<char*>(item.result.data()+r*heads*dim),heads*dim*sizeof(float));
        if (r==rows-1) {
            item.key.resize(n*dim);
            item.value.resize(n*dim);
            in.read(reinterpret_cast<char*>(item.key.data()),n*dim*sizeof(float));
            in.read(reinterpret_cast<char*>(item.value.data()),n*dim*sizeof(float));
        }
    }
    if (!in || in.peek()!=EOF) std::exit(4);
    return data;
}

void measure(const Capture &c,int n,int window,int layer) {
    float *q=upload(c.query),*k=upload(c.key),*v=upload(c.value);
    float *out,*partial;
    int tiles=(n+width-1)/width;
    check(cudaMalloc(&out,c.result.size()*sizeof(float)));
    check(cudaMalloc(&partial,rows*heads*tiles*(dim+2)*sizeof(float)));
    auto expected=reference(c,n,window);
    auto actual=expected;
    float captured_error=0;
    if (window==c.window && !check_output(c.result,expected,captured_error)) {
        std::fprintf(stderr,"capture differs from independent reference: n=%d layer=%d %g\n",n,layer,captured_error);
        std::exit(5);
    }
    using Runner=void (*)(const float*,const float*,const float*,float*,float*,int,int);
    std::array<Runner,3> cases={run<1>,run<2>,run<4>};
    std::array<float,3> errors{};
    for(size_t i=0;i<cases.size();++i) {
        cases[i](q,k,v,partial,out,n,window);
        check(cudaMemcpy(actual.data(),out,actual.size()*sizeof(float),cudaMemcpyDeviceToHost));
        if (!check_output(actual,expected,errors[i])) {
            std::fprintf(stderr,"replay differs: n=%d window=%d group=%zu max_error=%g\n",n,window,1ul<<i,errors[i]);
            std::exit(6);
        }
    }
    cudaEvent_t a,b;
    check(cudaEventCreate(&a));
    check(cudaEventCreate(&b));
    constexpr int loops=8, repeats=12;
    std::array<std::vector<float>,3> timings;
    for(auto operation:cases)
        for(int warm=0;warm<3;++warm) operation(q,k,v,partial,out,n,window);
    for(int sample=0;sample<repeats;++sample)
        for(size_t j=0;j<cases.size();++j) {
            size_t i=sample%2?cases.size()-1-j:j;
            check(cudaEventRecord(a));
            for(int repeat=0;repeat<loops;++repeat) cases[i](q,k,v,partial,out,n,window);
            check(cudaEventRecord(b));
            check(cudaEventSynchronize(b));
            float elapsed;
            check(cudaEventElapsedTime(&elapsed,a,b));
            timings[i].push_back(elapsed/loops);
        }
    for(size_t i=0;i<cases.size();++i) {
        std::cout<<n<<','<<layer<<','<<window<<','<<(1u<<i)<<','<<errors[i]<<','<<captured_error;
        for(float x: timings[i]) std::cout<<','<<x;
        std::cout<<'\n';
    }
    check(cudaEventDestroy(b));
    check(cudaEventDestroy(a));
    for(float *ptr:{partial,out,v,k,q}) check(cudaFree(ptr));
}
}

int main(int argc,char **argv) {
    if(argc!=3) return 1;
    int n=std::atoi(argv[1]);
    if(n!=512 && n!=1024) return 1;
    auto inputs=read_data(n,argv[2]);
    for(int l=0;l<2;++l) {
        measure(inputs[l],n,inputs[l].window,l?7:0);
        measure(inputs[l],n,129,l?7:0);
    }
}
