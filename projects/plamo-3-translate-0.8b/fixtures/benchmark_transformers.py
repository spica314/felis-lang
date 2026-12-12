"""Measure the pinned PFN model's Transformers greedy decode on one CUDA device."""
import argparse
from importlib import metadata
import json
import os
from pathlib import Path
import statistics
import time

from contract_tools import ROOT, REVISION, pins
from pfml3 import build_prompt
from tokenizer_oracle import TokenizerOracle
from validate_checkpoint import validate


def cases():
    sentence = '猫は窓のそばで眠っています。'
    digits = '1 2 3 4 5 6 7 8 9 0 '
    return (
        ('short-ja-en', sentence, 'en', 23, 32),
        ('short-en-ja', 'Please open the window.', 'ja', 20, 32),
        ('prefix143', sentence * 16, 'en', 143, 9),
        ('prefix512', sentence * 2 + digits * 46 + '1 2 3 4 ' + sentence * 2, 'en', 512, 9),
        ('prefix1024', sentence * 2 + digits * 97 + '1 2 3 4 5 6 ' + sentence * 2, 'en', 1024, 9),
    )


def benchmark(directory, device_name, warmup, repetitions):
    # Validate the exact local checkpoint and executable model/tokenizer source before loading.
    validate(directory)
    os.environ['HF_HUB_OFFLINE'] = '1'
    os.environ['TRANSFORMERS_OFFLINE'] = '1'
    os.environ.setdefault('HF_MODULES_CACHE', str(ROOT / '.local' / 'transformers-modules'))
    import torch
    from transformers import AutoModelForCausalLM, AutoTokenizer

    device = torch.device(device_name)
    if device.type != 'cuda' or not torch.cuda.is_available():
        raise ValueError('a CUDA device is required')
    torch.cuda.set_device(device)
    device = torch.device('cuda', torch.cuda.current_device())
    if not torch.cuda.is_bf16_supported(including_emulation=False):
        raise ValueError('native BF16 support required')

    tokenizer = AutoTokenizer.from_pretrained(directory, local_files_only=True, trust_remote_code=True)
    oracle = TokenizerOracle(directory / 'tokenizer.jsonl')
    torch.cuda.synchronize(device)
    start = time.perf_counter_ns()
    model = AutoModelForCausalLM.from_pretrained(
        directory, local_files_only=True, trust_remote_code=True,
        dtype=torch.bfloat16, device_map={'': str(device)},
    ).eval()
    torch.cuda.synchronize(device)
    initialization = (time.perf_counter_ns() - start) / 1e6
    if any(p.device != device or p.dtype != torch.bfloat16 for p in model.parameters()):
        raise ValueError('all model parameters must reside on the selected CUDA device in BF16')

    def sample(inputs, maximum):
        forwards = 0
        decode_start = None

        def mark_prefill_done(_module, _args):
            nonlocal forwards, decode_start
            forwards += 1
            if forwards == 2:
                torch.cuda.synchronize(device)
                decode_start = time.perf_counter_ns()

        hook = model.register_forward_pre_hook(mark_prefill_done)
        try:
            torch.cuda.synchronize(device)
            torch.cuda.reset_peak_memory_stats(device)
            request_start = time.perf_counter_ns()
            with torch.inference_mode():
                output = model.generate(**inputs, max_new_tokens=maximum, do_sample=False, use_cache=True)
            torch.cuda.synchronize(device)
            request_end = time.perf_counter_ns()
        finally:
            hook.remove()
        generated = output[0, inputs['input_ids'].shape[-1]:].tolist()
        if len(generated) != forwards or (len(generated) > 1) != (decode_start is not None):
            raise ValueError(f'unexpected greedy generation forward count {forwards}, IDs {generated}')
        steps = forwards - 1
        return {
            'generated_ids': generated,
            'stop': 'eos' if generated[-1] in (1, 16) else 'length',
            'translation': tokenizer.decode(generated, skip_special_tokens=True),
            'decode_steps': steps,
            'generate_ms': (request_end - request_start) / 1e6,
            'prefill_and_first_selection_ms': ((decode_start or request_end) - request_start) / 1e6,
            'decode_ms_per_token': (request_end - decode_start) / steps / 1e6 if steps else None,
            'peak_torch_allocated_bytes': torch.cuda.max_memory_allocated(device),
        }

    result = []
    for label, source, target, expected_prefix, maximum in cases():
        inputs = tokenizer.apply_chat_template(
            [{'role': 'user', 'content': source}], target_lang=target,
            add_generation_prompt=True, return_dict=True, return_tensors='pt',
        )
        ids = inputs['input_ids'][0].tolist()
        if len(ids) != expected_prefix or ids != oracle.encode(build_prompt(source, target)):
            raise ValueError(f'{label}: upstream prompt IDs differ from the fixed Felis input')
        inputs = inputs.to(device)
        for _ in range(warmup):
            sample(inputs, maximum)
        observations = [sample(inputs, maximum) for _ in range(repetitions)]
        if any(r['generated_ids'] != observations[0]['generated_ids'] for r in observations):
            raise ValueError(f'{label}: generated IDs differ between samples')
        rates = [r['decode_ms_per_token'] for r in observations if r['decode_steps']]
        median = statistics.median(rates) if rates else None
        print(f'{label}: {observations[0]["decode_steps"]} decode steps, '
              f'{1000 / median:.2f} tokens/s' if median else f'{label}: no decode steps', flush=True)
        result.append(dict(name=label, source=source, target=target, input_ids=ids,
                           max_new_tokens=maximum, samples=observations,
                           median_decode_ms_per_token=median,
                           tokens_per_second=1000 / median if median else None))
    return dict(repository=pins()['repository'], revision=REVISION,
                checkpoint_sha256=pins()['files']['model.safetensors']['sha256'],
                model_class=type(model).__name__, attention_implementation=model.config._attn_implementation,
                dtype='BF16', gpu=torch.cuda.get_device_name(device),
                cuda_runtime=torch.version.cuda, warmup=warmup, repetitions=repetitions,
                model_initialization_ms=initialization,
                packages={x.metadata['Name']: x.version for x in metadata.distributions()},
                cases=result)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--directory', type=Path, default=ROOT / '.local')
    parser.add_argument('--device', default='cuda:0')
    parser.add_argument('--warmup', type=int, default=2)
    parser.add_argument('--samples', type=int, default=6)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    if args.warmup < 0 or args.samples < 1:
        parser.error('warmup must be non-negative and samples must be positive')
    if os.path.lexists(args.output):
        raise FileExistsError(args.output)
    report = benchmark(args.directory.resolve(), args.device, args.warmup, args.samples)
    with args.output.open('x', encoding='utf-8') as f:
        json.dump(report, f, ensure_ascii=False, indent=2)
        f.write('\n')


if __name__ == '__main__':
    main()
