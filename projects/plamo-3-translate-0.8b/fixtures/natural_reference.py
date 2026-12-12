"""Independent CPU natural-EOS oracle, retaining every generated-step logit.

No Felis output or framework computes expectations. Uses the existing pinned
math/struct reference and independent PFML3/tokenizer implementation.
"""
import argparse
from array import array
import hashlib
import json
from pathlib import Path
import time
from contract_tools import ROOT, pins
from translation_reference import Reference
from tokenizer_oracle import TokenizerOracle
from pfml3 import build_prompt


def prepare(source, target, output, maximum=32):
    if not 1 <= maximum <= 64:
        raise ValueError('bounded generation required')
    output.mkdir(exist_ok=False)
    start = time.monotonic()
    tokenizer = TokenizerOracle(ROOT/'.local/tokenizer.jsonl')
    prompt = build_prompt(source, target, None)
    prefix = tokenizer.encode(prompt)
    if not 1 <= len(prefix) <= 32 or len(prefix)+maximum > 2048:
        raise ValueError('bounded prefix required')
    reference = Reference()
    generated = []
    stop = 'length'
    values = array('f')
    try:
        for index, token in enumerate(prefix):
            result = reference.step(token, logits=index == len(prefix)-1)
            print('prefill', index+1, len(prefix), time.monotonic()-start, flush=True)
        for step in range(maximum):
            _, logits = result
            values.extend(logits)
            best = max(range(len(logits)), key=lambda index: logits[index])
            generated.append(best)
            print('selected', generated, time.monotonic()-start, flush=True)
            if best in (1, 16):
                stop = 'eos'
                break
            if step+1 < maximum:
                result = reference.step(best)
    finally:
        reference.close()
    with (output/'logits.bin').open('xb') as f:
        values.tofile(f)
    manifest = dict(source=source, target_lang=target, source_lang=None,
                    max_new_tokens=maximum, prompt=prompt, prompt_ids=prefix,
                    generated_ids=generated, output=tokenizer.decode(generated, skip_special_tokens=True), stop=stop,
                    absolute_tolerance=.002, relative_tolerance=.001,
                    oracle='independent Python double scalar math/struct, absolute full-prefix K/V, PFML3/tokenizer',
                    source_revision=pins()['revision'], checkpoint_sha256=pins()['files']['model.safetensors']['sha256'],
                    logits_sha256=hashlib.sha256((output/'logits.bin').read_bytes()).hexdigest(), seconds=time.monotonic()-start)
    (output/'reference.json').write_text(json.dumps(manifest, ensure_ascii=False, indent=2)+'\n')

def combine(inputs, output):
    """Combine complete independently generated cases; never accept partial data."""
    output.mkdir(exist_ok=False)
    cases=[]
    with (output/'logits.bin').open('xb') as destination:
        for index, path in enumerate(inputs):
            reference=json.loads((path/'reference.json').read_text())
            data=(path/'logits.bin').read_bytes()
            if ((reference['absolute_tolerance'],reference['relative_tolerance']) != (.002,.001)
                    or reference['source_revision'] != pins()['revision']
                    or reference['checkpoint_sha256'] != pins()['files']['model.safetensors']['sha256']
                    or reference['stop'] != 'eos'
                    or len(data) != len(reference['generated_ids'])*107520*4
                    or hashlib.sha256(data).hexdigest() != reference['logits_sha256']):
                raise ValueError('complete fixed independent natural reference required')
            case=dict(reference,name=f'case{index}',prefix=reference['prompt_ids'],expected_ids=reference['generated_ids'])
            cases.append(case);destination.write(data)
    manifest=dict(cases=cases,absolute_tolerance=.002,relative_tolerance=.001,
                  source_revision=pins()['revision'],checkpoint_sha256=pins()['files']['model.safetensors']['sha256'],
                  logits_sha256=hashlib.sha256((output/'logits.bin').read_bytes()).hexdigest(),
                  oracle='combined independent natural_reference math/struct cases')
    (output/'reference.json').write_text(json.dumps(manifest,ensure_ascii=False,indent=2)+'\n')


if __name__ == '__main__':
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--source');p.add_argument('--target');p.add_argument('--combine',type=Path,nargs='+')
    p.add_argument('--output',type=Path,required=True);p.add_argument('--maximum',type=int,default=32)
    a=p.parse_args()
    if a.combine:combine(a.combine,a.output)
    elif a.source and a.target:prepare(a.source,a.target,a.output,a.maximum)
    else:p.error('--source/--target or --combine required')
