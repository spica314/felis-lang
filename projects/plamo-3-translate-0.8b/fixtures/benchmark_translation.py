"""Explicit one-shot native phase probe vs independent translation IDs and bytes.

Private translate_workspace --phase-probe builds only. Pipe-observed phase
intervals include marker overhead; they are diagnostic, not headline benchmarks.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import selectors
import subprocess
import time
from contract_tools import ROOT


def framework_case(report, name):
    matches = [case for case in report['cases'] if case['name'] == name]
    if len(matches) != 1 or not matches[0]['samples']:
        raise ValueError(f'expected one measured framework case named {name!r}')
    case = matches[0]
    first = case['samples'][0]
    ids = first['generated_ids']
    stop = 'eos' if ids and ids[-1] in (1, 16) else 'length'
    if any(r['generated_ids'] != ids or r['translation'] != first['translation']
           or r['stop'] != ('stop' if stop == 'eos' else 'length') for r in case['samples']):
        raise ValueError('framework samples disagree about the translation or stop')
    return dict(source=case['source'], source_lang=None, target_lang=case['target'],
                max_new_tokens=case['max_new_tokens'], prompt_ids=case['input_ids'],
                generated_ids=ids, output=first['translation'], stop=stop)


def run(binary, reference, tokenizer, report, timeout=180, case=None):
    if report.exists() or not 0 < timeout <= 180:
        raise ValueError('fresh report and child<=180s required')
    ref=json.loads(reference.read_text())
    if case is not None:
        ref = framework_case(ref, case)
    ids = ref['generated_ids']
    if not ids or ref['stop'] not in ('eos', 'length'):
        raise ValueError('expected a reference with generated IDs and a stop reason')
    if (ids[-1] in (1, 16)) != (ref['stop'] == 'eos'):
        raise ValueError('reference EOS and stop reason disagree')
    if ref['stop'] == 'length' and len(ids) != ref['max_new_tokens']:
        raise ValueError('length-limited reference must reach its token budget')
    source=report.with_suffix('.input.txt')
    with source.open('x',encoding='utf8') as f:f.write(ref['source'])
    args=[str(binary.resolve()),str(tokenizer.resolve()),str((ROOT/'.local/model.safetensors').resolve()),ref['target_lang'],ref['source_lang'] or '-',str(ref['max_new_tokens']),str(source.resolve()),'--diagnostics']
    start=time.monotonic();deadline=start+timeout
    child=subprocess.Popen(args,stdout=subprocess.PIPE,stderr=subprocess.PIPE,cwd=ROOT.parents[1])
    selector=selectors.DefaultSelector();selector.register(child.stdout,selectors.EVENT_READ,'out');selector.register(child.stderr,selectors.EVENT_READ,'err')
    raw=bytearray();err=bytearray();pending=bytearray();marks=[]
    labels=['tokenize','initialize','prefill','generate','decode','cleanup']
    try:
        while selector.get_map():
            remaining=deadline-time.monotonic()
            if remaining <= 0:raise TimeoutError('native phase deadline')
            for key,_ in selector.select(remaining):
                block=os.read(key.fileobj.fileno(),65536)
                if not block:selector.unregister(key.fileobj);continue
                if key.data=='out':raw.extend(block);continue
                err.extend(block);pending.extend(block)
                while b'\n' in pending:
                    line,_,rest=pending.partition(b'\n');pending=bytearray(rest)
                    if line.startswith(b'PHASE '):
                        label=line[6:].decode('ascii')
                        if label != labels[len(marks)]:raise RuntimeError('phase marker order')
                        marks.append((label,time.monotonic()-start))
        code=child.wait(timeout=max(.001,deadline-time.monotonic()))
        if code or [x[0] for x in marks]!=labels:raise RuntimeError((code,err))
        diagnostics=(f"ids={','.join(map(str, ids))}\nstop={ref['stop']}\n").encode()
        cleaned=b'\n'.join(line for line in bytes(err).split(b'\n') if not line.startswith(b'PHASE '))
        if cleaned != diagnostics or raw != ref['output'].encode('utf8'):raise AssertionError((cleaned,raw,ref))
        intervals={};previous=0.
        for label,at in marks:intervals[label]=at-previous;previous=at
        intervals['output_exit']=time.monotonic()-start-previous
        result=dict(intervals_seconds=intervals,total_seconds=time.monotonic()-start,phase_endpoints_seconds=marks,
                    reference_sha256=hashlib.sha256(reference.read_bytes()).hexdigest(),binary_sha256=hashlib.sha256(binary.read_bytes()).hexdigest(),
                    framework_case=case,generated_ids=ref['generated_ids'],output=ref['output'],stop=ref['stop'],prompt_tokens=len(ref['prompt_ids']),
                    cuda_visible_devices=os.environ.get('CUDA_VISIBLE_DEVICES'),metric='one-shot pipe-observed diagnostic phases; marker overhead included; startup not forced cold')
        with report.open('x') as f:json.dump(result,f,indent=2,ensure_ascii=False);f.write('\n')
        print(json.dumps(result,ensure_ascii=False),flush=True)
    finally:
        selector.close()
        if child.poll() is None:child.kill();child.wait()

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--binary',type=Path,required=True);p.add_argument('--reference',type=Path,required=True)
    p.add_argument('--tokenizer',type=Path,required=True);p.add_argument('--report',type=Path,required=True);p.add_argument('--timeout',type=float,default=180)
    p.add_argument('--case', help='select a case by name from a vLLM benchmark JSON')
    a=p.parse_args();run(a.binary,a.reference,a.tokenizer,a.report,a.timeout,a.case)
