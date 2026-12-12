"""Prototype one layer with causal KV continuity and larger projection batches."""
import argparse
import json
from pathlib import Path

import torch
from transformers import DynamicCache

from benchmark_prefill_gemm import Operators, error, get_layer, load_model, replace, timing, write_report


def chunked(layer, hidden, mask, rows):
    cache = DynamicCache()
    parts = []
    for start in range(0, hidden.shape[-2], rows):
        end = min(start + rows, hidden.shape[-2])
        output = layer(hidden[:, start:end], attention_mask=mask[start:end, :end],
                       past_state=cache)
        parts.append(output[0])
    if cache.get_seq_length() != hidden.shape[-2]:
        raise ValueError("cache did not retain the complete causal history")
    return torch.cat(parts,dim=-2)


def run(model, gpu, cases, terms):
    layer = get_layer(model)
    results = {}
    for case in cases:
        if len(case["input_ids"]) < 512:
            continue
        ids = torch.tensor([case["input_ids"]], device="cuda")
        hidden = model.get_input_embeddings()(ids)
        row = torch.arange(hidden.shape[-2],device="cuda")
        mask = row[None,:] <= row[:,None]
        reference = layer(hidden)[0]
        kernels = {"fp32_full": lambda: layer(hidden)[0]}
        numerical = {}

        def evaluate(plan, method=None, rows=0):
            def apply():
                if method is None:
                    return plan()
                with replace(model, gpu, method, layer_only=True):
                    return plan()
            return apply

        kernels["felis_projections16"] = evaluate(lambda:chunked(layer,hidden,mask,16),"felis")
        for rows in (64,128,256):
            kernels[f"lt{terms}_chunk{rows}"] = evaluate(
                lambda rows=rows:chunked(layer,hidden,mask,rows),terms)
        for name,operation in kernels.items():
            numerical[name]=error(operation(),reference)
        measures=timing(kernels,12)
        for name in kernels:
            measures[name].update(numerical[name])

        result=dict(layer=0,tokens=ids.shape[1],precision_terms=terms,methods=measures)
        # Keep attention and the nonfinal head semantics fixed while batching
        # just the four projections at all 16 layers in the model prototype.
        def model_prefill():
            return model(input_ids=ids,use_cache=True,logits_to_keep=1).logits
        model_modes={"fp32":model_prefill}
        for rows in (64,128,256):
            def run_model(rows=rows):
                with replace(model,gpu,terms,rows):
                    return model_prefill()
            model_modes[f"lt{terms}_rows{rows}"]=run_model
        ref_logits=model_prefill()
        whole=timing(model_modes,12)
        for name,operation in model_modes.items():
            out=operation()
            whole[name].update(error(out,ref_logits), argmax_match=bool(
                torch.equal(out.argmax(-1),ref_logits.argmax(-1))))
        result["model_prefill"]=whole
        results[case["name"]]=result
        print(case["name"],{k:round(v["ms"],4) for k,v in measures.items()},
              {k:round(v["ms"],3) for k,v in whole.items()},flush=True)
    return results


def verify_generation(model, gpu, cases, terms, rows):
    results = {}
    for case in cases:
        ids = torch.tensor([case["input_ids"]], device="cuda")
        expected = model(input_ids=ids,use_cache=False,logits_to_keep=1).logits
        with replace(model, gpu, terms, rows):
            actual = model(input_ids=ids,use_cache=False,logits_to_keep=1).logits
            generated = model.generate(input_ids=ids, do_sample=False, pad_token_id=1,
                eos_token_id=[1,16], use_cache=True, max_new_tokens=case["max_new_tokens"])[0,ids.shape[1]:].tolist()
        result = error(actual, expected)
        result.update(generated_ids=generated, ids_match=generated==case["samples"][0]["generated_ids"])
        results[case["name"]] = result
    return results


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    for name in ("project","library","ptx","reference","sweep","report"):
        parser.add_argument(name,type=Path)
    args=parser.parse_args()
    records=json.loads(args.sweep.read_text())["precision"]
    terms=next(n for n in (1,2,3) if all(
        row[f"lt{n}"]["ids_match"] and row[f"lt{n}"]["outside"]==0 for row in records.values()))
    model=load_model(args.project)
    cases=json.loads(args.reference.read_text())["cases"]
    gpu=Operators(args.library,args.ptx)
    try:
        with torch.inference_mode():
            timed = run(model,gpu,cases,terms)
            chosen = min((64,128,256),key=lambda rows:sum(
                r["model_prefill"][f"lt{terms}_rows{rows}"]["ms"] for r in timed.values()))
            tests = verify_generation(model,gpu,cases,terms,chosen)
            write_report(args.report,dict(timings=timed,selected_rows=chosen,generation=tests))
    finally:
        gpu.close()


if __name__=="__main__":
    main()
