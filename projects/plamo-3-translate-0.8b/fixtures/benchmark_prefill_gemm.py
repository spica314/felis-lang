"""Fixed PLaMo projections and layer-timing comparisons on an Ampere GPU."""
import argparse
from contextlib import contextmanager
import ctypes as C
import hashlib
import json
import os
from pathlib import Path
import statistics
import time

import torch
from transformers import AutoModelForCausalLM

from benchmark_gate_rows import Driver, HANDLE, PTR, UINT, INT
from validate_checkpoint import validate


SHAPES = ("qkv_proj", "o_proj", "gate_up_proj", "down_proj")
BATCHES = (16, 32, 64, 128, 256)
FP32_ABS = 2e-3
FP32_REL = 1e-3


def pointer(tensor):
    return PTR(tensor.data_ptr())


class Operators:
    def __init__(self, library, ptx):
        self.lt = C.CDLL(str(library))
        self.lt.plamo_lt_create.argtypes = [INT, INT, INT, C.c_size_t]
        self.lt.plamo_lt_create.restype = HANDLE
        self.lt.plamo_lt_run.argtypes = [HANDLE, HANDLE, HANDLE, HANDLE, C.c_float, HANDLE, C.c_size_t, HANDLE]
        self.lt.plamo_lt_run.restype = None
        self.lt.plamo_lt_destroy.argtypes = [HANDLE]
        self.lt.plamo_lt_destroy.restype = None
        self.plans = {}
        self.weights = {}
        self.workspace = torch.empty(16 * 1024 * 1024, device="cuda", dtype=torch.uint8)
        # Borrow PyTorch's primary CUDA context so buffers and events share a stream.
        self.driver = Driver.__new__(Driver)
        self.driver.lib = C.CDLL("libcuda.so.1")
        self.driver.modules = []
        names = ("joined_qkv", "joined_projection", "round_input", "bf16_mma_aligned16")
        self.ptx = {name: self.driver.module(ptx, name) for name in names}

    def bf16(self, w):
        if w.data_ptr() not in self.weights:
            self.weights[w.data_ptr()] = w.bfloat16().contiguous()
        return self.weights[w.data_ptr()]

    def lt_gemm(self, source, w, terms):
        shape = source.shape
        x = source.reshape(-1, shape[-1]).contiguous()
        packed = self.bf16(w)
        n,k = w.shape
        out = torch.empty((x.shape[0], n), dtype=torch.float32, device=x.device)
        dims = x.shape[0], n, k
        if dims not in self.plans:
            self.plans[dims] = self.lt.plamo_lt_create(*dims, self.workspace.numel())
        stream = torch.cuda.current_stream().cuda_stream
        residual = x
        for j in range(terms):
            a = residual.bfloat16()
            self.lt.plamo_lt_run(self.plans[dims], a.data_ptr(), packed.data_ptr(), out.data_ptr(),
                                  float(j != 0), self.workspace.data_ptr(), self.workspace.numel(), stream)
            if j + 1 < terms:
                residual = residual - a.float()
        return out.reshape(*shape[:-1], n)

    def cu_launch(self, name, grid, block, *args):
        params = (HANDLE * len(args))(*(C.addressof(arg) for arg in args))
        self.driver.call("cuLaunchKernel", [HANDLE]+[UINT]*7+[HANDLE,C.POINTER(HANDLE),HANDLE],
                         self.ptx[name], *grid, 1, block, 1, 1, 0,
                         torch.cuda.current_stream().cuda_stream, params, None)

    def felis(self, kind, source, w):
        shape = source.shape
        x = source.reshape(-1,shape[-1]).contiguous()
        m,k=x.shape
        n=w.shape[0]
        weight=pointer(self.bf16(w))
        y=torch.empty((m,n),device=x.device,dtype=torch.float32)
        if kind in ("qkv_proj","o_proj"):
            inds=(0,1,2) if kind=="qkv_proj" else (19,22,23)
            name="joined_qkv" if kind=="qkv_proj" else "joined_projection"
            for i in range(m):
                params=[PTR(0)]*35+[INT(0)]*7
                params[inds[0]]=PTR(x.data_ptr()+i*k*4)
                params[inds[1]]=weight
                params[inds[2]]=PTR(y.data_ptr()+i*n*4)
                self.cu_launch(name,(n//4,1),128,*params)
        else:
            if m%16:
                raise ValueError("the Felis MMA comparison needs a multiple of 16 rows")
            scratch=torch.empty(48*k,device=x.device,dtype=torch.float32)
            for i in range(0,m,16):
                self.cu_launch("round_input",((16*k)//128,1),128,
                               PTR(x.data_ptr()+i*k*4),pointer(scratch),INT(16*k))
                self.cu_launch("bf16_mma_aligned16",(n//8,1),32,pointer(scratch),weight,
                               PTR(y.data_ptr()+i*n*4),INT(n),INT(k))
        return y.reshape(*shape[:-1],n)

    def close(self):
        torch.cuda.synchronize()
        for plan in self.plans.values():
            self.lt.plamo_lt_destroy(plan)
        for module in self.driver.modules:
            self.driver.call("cuModuleUnload",[HANDLE],module)


def error(actual, expected):
    delta=(actual-expected).abs()
    bound=FP32_ABS+FP32_REL*expected.abs()
    return dict(values=actual.numel(), max_abs=float(delta.max()),
                rmse=float(delta.square().mean().sqrt()), outside=int((delta>bound).sum()),
                finite=bool(actual.isfinite().all()))


def timing(cases, repeats):
    keys=list(cases)
    result={name:[] for name in keys}
    a,b=torch.cuda.Event(enable_timing=True),torch.cuda.Event(enable_timing=True)
    for fn in cases.values():
        for _ in range(2):
            fn()
    torch.cuda.synchronize()
    for i in range(repeats):
        order=keys if i%2==0 else keys[::-1]
        for name in order:
            a.record()
            cases[name]()
            b.record()
            b.synchronize()
            result[name].append(a.elapsed_time(b))
    return {name:dict(ms=statistics.median(x), samples_ms=x) for name,x in result.items()}


def get_layer(model):
    return model.model.layers.layers[0]


def projections(layer):
    return dict(qkv_proj=layer.mixer.qkv_proj,o_proj=layer.mixer.o_proj,
                gate_up_proj=layer.mlp.gate_up_proj,down_proj=layer.mlp.down_proj)


def capture(model, ids):
    with torch.inference_mode():
        layer=get_layer(model)
        hidden=model.get_input_embeddings()(ids)
        inputs={}
        handles=[module.register_forward_pre_hook(
            lambda _, a, name=name: inputs.update({name:a[0].detach().contiguous()}))
            for name,module in projections(layer).items()]
        try:
            layer(hidden)
        finally:
            for h in handles:
                h.remove()
    return hidden,inputs


def sweep(model, ids, gpu):
    _,inputs=capture(model,ids[:,:256])
    rows=[]
    for name,module in projections(get_layer(model)).items():
        w=module.weight
        src=inputs[name].reshape(-1,w.shape[-1])
        assert len(src)==256
        for m in BATCHES:
            x=src[:m]
            expected=module(x)
            fns={"felis":lambda:gpu.felis(name,x,w)}
            fns.update({f"lt{n}":(lambda n=n:gpu.lt_gemm(x,w,n)) for n in (1,2,3)})
            results=timing(fns,12)
            for label,fn in fns.items():
                actual=fn()
                result=results[label]
                result.update(error(actual,expected), tflops=2*m*w.numel()/result["ms"]/1e9)
                assert result["finite"]
            item=dict(projection=name, m=m, n=w.shape[0], k=w.shape[1], methods=results)
            rows.append(item)
            print(name,m,{k:round(v["tflops"],2) for k,v in results.items()},flush=True)
    return rows


@contextmanager
def replace(model, gpu, method, rows=0, layer_only=False):
    layers=[get_layer(model)] if layer_only else model.model.layers.layers
    original=[]
    try:
        for layer in layers:
            for name,module in projections(layer).items():
                forward=module.forward
                def projection(x, forward=forward, w=module.weight, kind=name):
                    # Decode retains the model's reference precision for every layer.
                    if x.numel() == w.shape[1]:
                        return forward(x)
                    if method=="felis":
                        return gpu.felis(kind,x,w)
                    if rows:
                        return torch.cat([gpu.lt_gemm(chunk,w,method) for chunk in x.split(rows,dim=-2)],dim=-2)
                    return gpu.lt_gemm(x,w,method)
                original.append((module,forward))
                module.forward=projection
        yield
    finally:
        for module,forward in original:
            module.forward=forward


def accuracy(model, cases, gpu):
    results={}
    config=dict(do_sample=False,pad_token_id=1,eos_token_id=[1,16],use_cache=True)
    for case in cases:
        ids=torch.tensor([case["input_ids"]],device="cuda")
        n=ids.shape[1]
        expected_ids=case["samples"][0]["generated_ids"]
        baseline=model(input_ids=ids,use_cache=False,logits_to_keep=1).logits[:,-1]
        record={}
        candidates=[("fp32",None)]+[(f"lt{x}",x) for x in (1,2,3)]
        for label,kind in candidates:
            def sample():
                sample=model(input_ids=ids,use_cache=False,logits_to_keep=1).logits[:,-1]
                gen=model.generate(input_ids=ids,max_new_tokens=case["max_new_tokens"],**config)[0,n:].tolist()
                return dict(**error(sample,baseline), generated_ids=gen, ids_match=gen==expected_ids)
            if kind:
                with replace(model,gpu,kind):
                    record[label]=sample()
            else:
                record[label]=sample()
        results[case["name"]]=record
        print(case["name"],{k:(v["ids_match"],v["max_abs"],v["outside"]) for k,v in record.items()},flush=True)
    return results


def load_model(project):
    validate(project/".local")
    os.environ.update(HF_HUB_OFFLINE="1",TRANSFORMERS_OFFLINE="1")
    os.environ.setdefault("HF_MODULES_CACHE",str(project/".local"/"transformers-modules"))
    torch.backends.cuda.matmul.allow_tf32=False
    model=AutoModelForCausalLM.from_pretrained(project/".local",local_files_only=True,
             trust_remote_code=True,dtype=torch.float32,device_map={"":"cuda:0"}).eval()
    assert len(model.model.layers.layers)==16
    return model


def write_report(path, data):
    with path.open("x") as output:
        json.dump(data,output,ensure_ascii=False,indent=2)
        output.write("\n")


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    for name in ("project","library","ptx","reference","report"):
        parser.add_argument(name,type=Path)
    args=parser.parse_args()
    model=load_model(args.project)
    reference=json.loads(args.reference.read_text())
    ids=torch.tensor([reference["cases"][-1]["input_ids"]],device="cuda")
    gpu=Operators(args.library,args.ptx)
    try:
        with torch.inference_mode():
            rows=sweep(model,ids,gpu)
            correctness=accuracy(model,reference["cases"],gpu)
        write_report(args.report,dict(torch=torch.__version__,gpu=torch.cuda.get_device_name(),
            reference_sha256=hashlib.sha256(args.reference.read_bytes()).hexdigest(),
            sweeps=rows, precision=correctness))
    finally:
        gpu.close()


if __name__=="__main__":
    main()
