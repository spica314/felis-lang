"""Explicit CPU reference: execute verified upstream tokenizer and Jinja only.

No model/framework translation is run. Output stays local and is never loaded by
normal build/test. This compares the independent contract oracles to upstream.
"""
import argparse
import importlib.util
import json
import os
from pathlib import Path
import platform
import random
from contract_tools import ROOT, REVISION, load, pins, verify_sources
from pfml3 import build_prompt
from tokenizer_oracle import TokenizerOracle


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--directory', type=Path, default=ROOT / '.local')
    p.add_argument('--output', type=Path, required=True)
    p.add_argument('--all-pieces', action='store_true', help='also compare encoding all 107520 vocabulary spellings')
    a = p.parse_args()
    if os.path.lexists(a.output):
        raise FileExistsError(a.output)
    # Identity checks happen before executing any upstream source.
    verify_sources(a.directory, include_weights=False)
    from reference_environment import verify_environment
    actual = verify_environment()
    os.environ['HF_HUB_OFFLINE'] = '1'
    os.environ['TRANSFORMERS_OFFLINE'] = '1'
    os.environ['NUMBA_NUM_THREADS'] = '1'
    spec = importlib.util.spec_from_file_location('verified_plamo_tokenizer', a.directory / 'tokenization_plamo.py')
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    tok = module.Plamo3Tokenizer.from_pretrained(str(a.directory), local_files_only=True)
    oracle = TokenizerOracle(a.directory / 'tokenizer.jsonl')
    from jinja2.sandbox import ImmutableSandboxedEnvironment
    def fail(message):
        raise ValueError(message)
    env = ImmutableSandboxedEnvironment(trim_blocks=True, lstrip_blocks=True)
    env.globals['raise_exception'] = fail
    template = env.from_string((a.directory / 'chat_template.jinja').read_text())
    cases = load(ROOT / 'fixtures/reference_cases.json')
    rng = random.Random(20261110)
    alphabet = list('ab09 !?\t\r\n') + ['日', 'é', '😀', '\u0301', '\uee00']
    texts = cases['tokenizer_texts'] + [''.join(rng.choices(alphabet, k=rng.randrange(1, 80))) for _ in range(120)]
    # Every CONTROL/UNKNOWN spelling exercises special splitting.
    texts += [piece for piece, score, kind in oracle.rows if kind in ('CONTROL', 'UNKNOWN')]
    records = []
    for text in texts:
        ids = tok.encode(text, add_special_tokens=False)
        if ids != oracle.encode(text):
            raise ValueError(f'independent tokenizer mismatch: {text!r}: {ids} vs {oracle.encode(text)}')
        if tok.encode(text, add_special_tokens=True) != [1] + ids:
            raise ValueError('BOS insertion mismatch')
        for skip in (False, True):
            if tok.decode(ids, skip_special_tokens=skip) != oracle.decode(ids, skip):
                raise ValueError(f'decode mismatch: {text!r}, skip={skip}, upstream={tok.decode(ids,skip_special_tokens=skip)!r}, oracle={oracle.decode(ids,skip)!r}, HF_special_ids={tok.all_special_ids}')
        records.append({'text':text, 'ids':ids, 'decoded':tok.decode(ids, skip_special_tokens=False)})
    prompts = []
    for case in cases['translations']:
        options = {k:v for k,v in case.items() if k != 'source'}
        messages = [{'role':'user', 'content':case['source']}]
        upstream = template.render(messages=messages, bos_token=tok.bos_token,
                                   add_generation_prompt=True, **options)
        prompt = build_prompt(**case)
        if prompt != upstream:
            raise ValueError('PFML3 byte mismatch')
        ids = tok.encode(upstream, add_special_tokens=False)
        if oracle.encode(prompt) != ids:
            raise ValueError('PFML3 token-ID mismatch')
        # apply_chat_template also checks the full Transformers integration and
        # uses add_special_tokens=False; the prompt already contains BOS.
        integrated = tok.apply_chat_template(messages, chat_template=(a.directory/'chat_template.jinja').read_text(),
                                   tokenize=True, return_dict=False, add_generation_prompt=True, **options)
        if integrated != ids:
            raise ValueError(f'Transformers chat-template ID mismatch: {integrated!r} vs {ids!r}, type={type(integrated)}')
        prompts.append({**case, 'prompt':prompt, 'ids':ids})
    rejected = 0
    for source, target in [('', 'en'), ('  \n', 'en'), ('<|plamo:tag|>x', 'ja'), ('x', 'EN'), ('x', 'en-US')]:
        for function in (lambda: build_prompt(source, target),
                         lambda: template.render(messages=[{'role':'user','content':source}],
                             bos_token=tok.bos_token, target_lang=target, add_generation_prompt=True)):
            try:
                function()
            except ValueError:
                rejected += 1
            else:
                raise ValueError('invalid PFML3 request unexpectedly accepted')
    golden = load(ROOT / 'fixtures/reference-golden.json')
    if golden['tokenizer'] != records[:len(cases['tokenizer_texts'])] or golden['pfml3'] != prompts:
        raise ValueError('fixed representative golden fixture mismatch')
    # Decode every ID, including malformed standalone UTF-8 byte fragments.
    for i in range(len(oracle.rows)):
        if tok.decode([i], skip_special_tokens=False) != oracle.decode([i]):
            raise ValueError(f'vocabulary decode mismatch at ID {i}')
    all_pieces = 0
    if a.all_pieces:
        for piece, score, kind in oracle.rows:
            if tok.encode(piece, add_special_tokens=False) != oracle.encode(piece):
                raise ValueError(f'vocabulary encode mismatch: {piece!r}')
            all_pieces += 1
    report = {'all_piece_encodes':all_pieces, 'revision':REVISION, 'packages':actual, 'python':platform.python_version(),
              'source_sha256':{name:entry['sha256'] for name,entry in pins()['files'].items()},
              'tokenizer_cases':len(records), 'decode_ids':len(oracle.rows), 'rejection_checks':rejected,
              'tokenizer':records, 'pfml3':prompts}
    with a.output.open('x', encoding='utf-8') as output:
        output.write(json.dumps(report,ensure_ascii=False,indent=2)+'\n')
    print({k:report[k] for k in ('revision','tokenizer_cases','decode_ids','rejection_checks','all_piece_encodes')})


if __name__ == '__main__':
    main()
