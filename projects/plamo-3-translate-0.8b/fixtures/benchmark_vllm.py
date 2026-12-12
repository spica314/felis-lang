"""Measure the same pinned PFN greedy prefill and decode cases inside a vLLM image."""
import argparse
from importlib import metadata
import json
import os
from pathlib import Path
import statistics
import time

from benchmark_transformers import cases
from contract_tools import ROOT, REVISION, pins
from pfml3 import build_prompt
from tokenizer_oracle import TokenizerOracle
from validate_checkpoint import validate


def benchmark(directory, warmup, repetitions, eager):
    validate(directory)
    os.environ['HF_HUB_OFFLINE'] = '1'
    os.environ['TRANSFORMERS_OFFLINE'] = '1'
    os.environ['VLLM_NO_USAGE_STATS'] = '1'
    import torch
    from vllm import LLM, SamplingParams

    started = time.perf_counter()
    llm = LLM(
        model=str(directory), trust_remote_code=True, dtype='bfloat16',
        tensor_parallel_size=1, max_model_len=2048, max_num_seqs=1,
        enable_prefix_caching=False, disable_log_stats=False, enforce_eager=eager,
        generation_config='vllm',
    )
    initialization = (time.perf_counter() - started) * 1000
    oracle = TokenizerOracle(directory / 'tokenizer.jsonl')
    result = []
    for label, source, target, expected_prefix, maximum in cases():
        ids = oracle.encode(build_prompt(source, target))
        if len(ids) != expected_prefix:
            raise ValueError(f'{label}: unexpected fixed prompt length')
        sampling = SamplingParams(
            temperature=0, max_tokens=maximum, stop_token_ids=[1, 16],
        )

        def sample():
            begin = time.perf_counter()
            (request,) = llm.generate(
                [{'prompt_token_ids': ids}], sampling, use_tqdm=False,
            )
            (output,) = request.outputs
            elapsed_ms = (time.perf_counter() - begin) * 1000
            generated = list(output.token_ids)
            if request.prompt_token_ids != ids or not generated:
                raise ValueError(f'{label}: wrong prompt IDs or empty output')
            metrics = request.metrics
            steps = len(generated) - 1
            if metrics is None:
                raise ValueError('vLLM request metrics must be enabled')
            # The engine timestamps use a different clock from request arrival.
            ttft_ms = metrics.first_token_latency * 1000
            engine_prefill_ms = (metrics.first_token_ts - metrics.scheduled_ts) * 1000
            if not 0 < engine_prefill_ms <= ttft_ms <= elapsed_ms:
                raise ValueError(f'{label}: invalid prefill or first-token timings')
            return {
                'generated_ids': generated,
                'stop': output.finish_reason,
                'translation': output.text,
                'decode_steps': steps,
                'generate_ms': elapsed_ms,
                'time_to_first_token_ms': ttft_ms,
                'engine_prefill_ms': engine_prefill_ms,
                'decode_ms_per_token': (metrics.last_token_ts - metrics.first_token_ts) * 1000 / steps if steps else None,
            }

        for _ in range(warmup):
            sample()
        observations = [sample() for _ in range(repetitions)]
        if any(r['generated_ids'] != observations[0]['generated_ids'] for r in observations):
            raise ValueError(f'{label}: generated IDs differ between samples')
        rates = [r['decode_ms_per_token'] for r in observations if r['decode_steps']]
        if any(r <= 0 for r in rates):
            raise ValueError(f'{label}: invalid engine decode timestamps')
        median = statistics.median(rates) if rates else None
        print(f'{label}: {observations[0]["decode_steps"]} decode steps, '
              f'{1000 / median:.2f} tokens/s' if median else f'{label}: no decode steps', flush=True)
        result.append(dict(name=label, source=source, target=target, input_ids=ids,
                           max_new_tokens=maximum, samples=observations,
                           median_time_to_first_token_ms=statistics.median(
                               r['time_to_first_token_ms'] for r in observations),
                           median_engine_prefill_ms=statistics.median(
                               r['engine_prefill_ms'] for r in observations),
                           median_decode_ms_per_token=median,
                           tokens_per_second=1000 / median if median else None))
    return dict(repository=pins()['repository'], revision=REVISION,
                checkpoint_sha256=pins()['files']['model.safetensors']['sha256'],
                dtype='BF16', gpu=torch.cuda.get_device_name(0), cuda_runtime=torch.version.cuda,
                engine_model=llm.llm_engine.model_config.architectures,
                vllm=metadata.version('vllm'), torch=metadata.version('torch'),
                transformers=metadata.version('transformers'), enforce_eager=eager,
                enable_prefix_caching=False, max_num_seqs=1, max_model_len=2048,
                warmup=warmup, repetitions=repetitions, model_initialization_ms=initialization,
                cases=result)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--directory', type=Path, default=ROOT / '.local')
    parser.add_argument('--warmup', type=int, default=2)
    parser.add_argument('--samples', type=int, default=6)
    parser.add_argument('--eager', action='store_true')
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    if args.warmup < 0 or args.samples < 1:
        parser.error('warmup must be non-negative and samples must be positive')
    if os.path.lexists(args.output):
        raise FileExistsError(args.output)
    report = benchmark(args.directory.resolve(), args.warmup, args.samples, args.eager)
    with args.output.open('x', encoding='utf-8') as f:
        json.dump(report, f, ensure_ascii=False, indent=2)
        f.write('\n')


if __name__ == '__main__':
    main()
