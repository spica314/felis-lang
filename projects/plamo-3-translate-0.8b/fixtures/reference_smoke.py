"""Explicit CPU upstream numerical smoke; not a Felis inference implementation.

Loads the verified BF16 checkpoint into an F32 upstream model. Compares all
107520 logits for a short prefix against incremental reference execution. No
translation wrapper or performance claim is made, and no GPU is used.
"""
import argparse
import importlib.util
import json
import os
from pathlib import Path
import time
from contract_tools import ROOT, REVISION, load, verify_sources
from reference_environment import verify_environment
from validate_checkpoint import validate


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--directory', type=Path, default=ROOT / '.local')
    p.add_argument('--output', type=Path, required=True)
    p.add_argument('--synthetic', action='store_true', help='small deterministic upstream model, including local-window cropping')
    a = p.parse_args()
    if os.path.lexists(a.output):
        raise FileExistsError(a.output)
    # Sources are verified before import; the synthetic model needs no weights.
    if a.synthetic:
        verify_sources(a.directory, include_weights=False)
    else:
        validate(a.directory)
    packages = verify_environment()
    os.environ['HF_HUB_OFFLINE'] = '1'
    os.environ['TRANSFORMERS_OFFLINE'] = '1'
    import torch
    torch.set_num_threads(1)
    torch.manual_seed(20261110)
    spec = importlib.util.spec_from_file_location('verified_plamo_model', a.directory / 'modeling_plamo.py')
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    start = time.monotonic()
    if a.synthetic:
        config = module.Plamo3Config(hidden_size=32, num_hidden_layers=2, num_attention_heads=2,
            num_key_value_heads=1, head_dim=16, intermediate_size=64, vocab_size=64,
            window_size=8, sliding_window_pattern=2, max_position_embeddings=32,
            rope_theta=10000, rope_local_theta=10000, rope_scaling_factor=1,
            tie_word_embeddings=False, pad_token_id=3)
        model = module.Plamo3ForCausalLM(config).eval().float()
        ids = [1, 9, 10, 4, 6, 8, 12, 15, 17, 19, 24, 32]
        tolerance = 0.0005
    else:
        from safetensors.torch import load_file
        config = module.Plamo3Config(**load(a.directory / 'config.json'))
        # Construction on meta avoids a large unnecessary random initialization.
        with torch.device('meta'):
            model = module.Plamo3ForCausalLM(config)
        state = load_file(str(a.directory / 'model.safetensors'), device='cpu')
        model.load_state_dict({k:v.float() for k,v in state.items()}, strict=True, assign=True)
        del state
        model = model.eval()
        ids = [1, 16, 4355, 19, 122, 116, 105, 100]
        tolerance = 0.0005
    init_seconds = time.monotonic() - start
    values = torch.tensor([ids], dtype=torch.long)
    with torch.inference_mode():
        full = model(input_ids=values, use_cache=False, output_hidden_states=True)
        if not torch.isfinite(full.logits).all():
            raise ValueError('nonfinite full-prefix logits')
        cache = None
        rows = []
        max_error = 0.0
        for pos in range(len(ids)):
            step = model(input_ids=values[:,pos:pos+1], past_key_values=cache, use_cache=True)
            cache = step.past_key_values
            if not torch.isfinite(step.logits).all():
                raise ValueError('nonfinite cached logits')
            error = float((full.logits[:,pos:pos+1,:] - step.logits).abs().max())
            max_error = max(max_error, error)
            if error > tolerance:
                raise ValueError(f'upstream prefix/cache mismatch at {pos}: {error} > {tolerance}')
            rows.append({'position':pos, 'max_absolute_error':error,
                         'argmax_id':int(step.logits[0,0].argmax())})
        # No persistent request state: a fresh full-prefix run must reproduce A.
        again = model(input_ids=values, use_cache=False)
        if not torch.equal(full.logits, again.logits):
            raise ValueError('fresh upstream full-prefix repeat mismatch')
        # Save only useful summaries; full logits and other generated arrays stay local.
        top_values, top_ids = full.logits[0,-1].topk(5)
        result = {'revision':REVISION, 'synthetic':a.synthetic, 'device':'cpu',
                  'checkpoint_dtype':'synthetic F32' if a.synthetic else 'BF16', 'compute_dtype':'F32', 'threads':1,
                  'input_ids':ids, 'tolerance_max_absolute':tolerance,
                  'max_absolute_error':max_error, 'positions':rows,
                  'last_top5_ids':top_ids.tolist(), 'last_top5_logits':top_values.tolist(),
                  'hidden_state_count':len(full.hidden_states),
                  'initialization_seconds_observation':init_seconds, 'packages':packages,
                  'scope':'upstream CPU smoke only; no Felis numerical or translation validation'}
    golden = next(item for item in load(ROOT / 'fixtures/reference-golden.json')['numerical_smoke']
                  if item['synthetic'] == a.synthetic)
    if result['input_ids'] != golden['input_ids'] or result['last_top5_ids'] != golden['last_top5_ids']:
        raise ValueError('fixed upstream diagnostic ID/top5 fixture mismatch')
    if max(abs(x-y) for x,y in zip(result['last_top5_logits'],golden['last_top5_logits'], strict=True)) > tolerance:
        raise ValueError('fixed upstream diagnostic logits fixture mismatch')
    with a.output.open('x') as output:
        output.write(json.dumps(result,indent=2)+'\n')
    print({k:result[k] for k in ('revision','synthetic','device','max_absolute_error','last_top5_ids')})


if __name__ == '__main__':
    main()
