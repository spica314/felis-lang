"""Compare WMMA tile sharing and asynchronous loads on real prefill projections."""
import argparse
import ctypes
import json
from pathlib import Path

import torch

from benchmark_prefill_gemm import (
    Operators, capture, error, get_layer, load_model, projections, replace, timing, write_report,
)
from benchmark_prefill_layer import chunked, verify_generation


class Pipeline:
    def __init__(self, library, operators, height, asynchronous):
        self.operators = operators
        self.height = height
        self.asynchronous = asynchronous
        self.run = library.plamo_wmma_run

    def lt_gemm(self, source, weight, terms):
        n, k = weight.shape
        activation = source.reshape(-1, k).contiguous()
        packed = self.operators.bf16(weight)
        result = activation.new_empty((len(activation), n))
        stream = torch.cuda.current_stream().cuda_stream
        for term in range(terms):
            rounded = activation.bfloat16()
            status = self.run(
                rounded.data_ptr(), packed.data_ptr(), result.data_ptr(), len(activation),
                n, k, self.height, self.asynchronous, term != 0, stream,
            )
            if status:
                raise RuntimeError(f"WMMA launch failed with CUDA status {status}")
            if term + 1 < terms:
                activation = activation - rounded.float()
        return result.reshape(*source.shape[:-1], n)


def projection_results(model, ids, engines, rows, terms):
    _, inputs = capture(model, ids[:, :rows])
    results = {}
    for name, module in projections(get_layer(model)).items():
        source = inputs[name]
        weight = module.weight
        reference = module(source)
        calls = {key: lambda engine=engine: engine.lt_gemm(source, weight, terms)
                 for key, engine in engines.items()}
        methods = timing(calls, 12)
        for key, operation in calls.items():
            methods[key].update(error(operation(), reference),
                                tflops=2 * rows * weight.numel() / methods[key]["ms"] / 1e9)
        results[name] = methods
        print(name, {key: round(value["ms"], 4) for key, value in methods.items()}, flush=True)
    return results


def profile(calls):
    for operation in calls.values():
        operation()
    torch.cuda.synchronize()
    with torch.cuda.profiler.profile():
        for name, operation in calls.items():
            torch.cuda.nvtx.range_push(name)
            try:
                operation()
                torch.cuda.synchronize()
            finally:
                torch.cuda.nvtx.range_pop()


def run(model, cases, engines, rows, terms, trace):
    longest = max(cases, key=lambda case: len(case["input_ids"]))
    ids = torch.tensor([longest["input_ids"]], device="cuda")
    layer = get_layer(model)
    hidden = model.get_input_embeddings()(ids)
    positions = torch.arange(ids.shape[-1], device="cuda")
    mask = positions[None, :] <= positions[:, None]

    def layer_call(engine):
        with replace(model, engine, terms, layer_only=True):
            return chunked(layer, hidden, mask, rows)

    def model_call(engine):
        with replace(model, engine, terms, rows):
            logits = model(input_ids=ids, use_cache=True, logits_to_keep=1).logits
            return logits, logits.argmax(dim=-1)

    layer_calls = {name: lambda engine=engine: layer_call(engine)
                   for name, engine in engines.items()}
    if trace:
        calls = {f"layer_{name}": operation for name, operation in layer_calls.items()}
        calls.update({f"first_token_{name}": lambda engine=engines[name]: model_call(engine)
                      for name in ("lt", "async64")})
        profile(calls)
        return None

    projections_timed = projection_results(model, ids, engines, rows, terms)
    expected_hidden = layer(hidden)[0]
    layer_timed = timing(layer_calls, 12)
    for name, operation in layer_calls.items():
        layer_timed[name].update(error(operation(), expected_hidden))
    best_custom = min((key for key in engines if key != "lt"),
                      key=lambda key: layer_timed[key]["ms"])
    print("layer", {key: round(value["ms"], 4) for key, value in layer_timed.items()}, flush=True)

    reference = model(input_ids=ids, use_cache=True, logits_to_keep=1).logits
    first_token_calls = {name: lambda engine=engines[name]: model_call(engine)
                         for name in ("lt", best_custom)}
    first_token = timing(first_token_calls, 12)
    for name, operation in first_token_calls.items():
        logits, token = operation()
        first_token[name].update(error(logits, reference),
                                 argmax_match=bool(torch.equal(token, reference.argmax(dim=-1))))
    compatible = [case for case in cases if len(case["input_ids"]) % rows == 0]
    generation = verify_generation(model, engines[best_custom], compatible, terms, rows)
    print("first token", {key: round(value["ms"], 3) for key, value in first_token.items()}, flush=True)
    return dict(rows=rows, terms=terms, projections=projections_timed, layer=layer_timed,
                first_token=first_token, chosen_custom=best_custom, generation=generation)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("project", "lt_library", "ptx", "pipeline_library", "reference", "layer_report", "report"):
        parser.add_argument(name, type=Path)
    parser.add_argument("--trace", action="store_true")
    args = parser.parse_args()
    previous = json.loads(args.layer_report.read_text())
    cases = json.loads(args.reference.read_text())["cases"]
    rows = previous["selected_rows"]
    terms = next(iter(previous["timings"].values()))["precision_terms"]
    model = load_model(args.project)
    operators = Operators(args.lt_library, args.ptx)
    library = ctypes.CDLL(str(args.pipeline_library))
    library.plamo_wmma_run.argtypes = [ctypes.c_void_p] * 3 + [ctypes.c_int] * 6 + [ctypes.c_void_p]
    library.plamo_wmma_run.restype = ctypes.c_int
    engines = {"lt": operators}
    for height in (32, 64):
        for asynchronous in (False, True):
            name = f"{'async' if asynchronous else 'sync'}{height}"
            engines[name] = Pipeline(library, operators, height, asynchronous)
    try:
        with torch.inference_mode():
            results = run(model, cases, engines, rows, terms, args.trace)
        if results is not None:
            write_report(args.report, results)
    finally:
        operators.close()


if __name__ == "__main__":
    main()
