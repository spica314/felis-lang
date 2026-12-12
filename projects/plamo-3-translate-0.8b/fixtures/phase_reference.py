"""Explicit independent CPU phase oracle for bounded translation prompts/decode4.

Uses the existing math/struct model and tokenizer/PFML3 oracles, never Felis
output. Four feedback steps continue through EOS to compare identical work;
this is not natural-stopping translation performance or a production runtime.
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

CASES = (
    ('short-ja', '猫は窓のそばで眠っています。', 'en'),
    ('short-en', 'Please open the window.', 'ja'),
    ('longer-ja', '今日は晴れています。猫は窓のそばで眠っています。', 'en'),
)


def prepare(output):
    output.mkdir(exist_ok=False)
    tokenizer = TokenizerOracle(ROOT/'.local/tokenizer.jsonl')
    cases = []
    values = array('f')
    before = time.monotonic()
    for name, text, target in CASES:
        ids = tokenizer.encode(build_prompt(text, target, None))
        if not 1 <= len(ids) <= 32:
            raise ValueError('bounded prefix required')
        reference = Reference()  # Verifies fixed checkpoint/custom source/tokenizer.
        expected = []
        offset = len(values)
        try:
            for index, token in enumerate(ids):
                result = reference.step(token, logits=index == len(ids)-1)
                print(name, 'prefill', index+1, len(ids), time.monotonic()-before, flush=True)
            for step in range(5):
                _, logits = result
                values.extend(logits)
                best = max(range(len(logits)), key=lambda index: logits[index])
                expected.append(best)
                print(name, 'selected', expected, flush=True)
                if step < 4:
                    result = reference.step(best)
        finally:
            reference.close()
        cases.append(dict(name=name, source=text, target_lang=target, prefix=ids,
                          expected_ids=expected, decode_steps=4, logits_offset=offset))
        # Partial observations remain local and are never accepted as a reference.
        (output/'progress.json').write_text(json.dumps(cases, ensure_ascii=False, indent=2)+'\n')
    with (output/'logits.bin').open('xb') as destination:
        values.tofile(destination)
    manifest = dict(cases=cases, oracle='independent Python math/struct Reference and tokenizer/PFML3; fixed4 feedback steps even if EOS',
                    absolute_tolerance=.002, relative_tolerance=.001,
                    source_revision=pins()['revision'],
                    checkpoint_sha256=pins()['files']['model.safetensors']['sha256'],
                    logits_sha256=hashlib.sha256((output/'logits.bin').read_bytes()).hexdigest(),
                    seconds=time.monotonic()-before)
    (output/'reference.json').write_text(json.dumps(manifest, ensure_ascii=False, indent=2)+'\n')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    prepare(parser.parse_args().output)
