"""Explicit resident prefill/feedback benchmark with independent IDs.

Prepare fixed4 phase_reference.py output, or --natural natural_reference.py output.
CPU preparation never runs CUDA.
Execution requires a separately granted device and escalated CUDA permission.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import select
import shutil
import statistics
import subprocess
import time
from contract_tools import ROOT, real_directory, pins


def prepare(name, cli, reference, runtime, fixture, natural=False):
    if not name or Path(name).name != name or name in ('.', '..'):
        raise ValueError('fresh name required')
    stats = json.loads((reference/'reference.json').read_text())
    fixture_stats=json.loads((fixture/'expectations.json').read_text())
    if (fixture_stats['absolute_tolerance'],fixture_stats['relative_tolerance']) != (.002,.001):
        raise ValueError('strict checkpoint fixture tolerance required')
    if (stats.get('absolute_tolerance'),stats.get('relative_tolerance')) != (.002,.001):
        raise ValueError('unchanged checkpoint reference tolerance required')
    if stats.get('source_revision') != pins()['revision'] or stats.get('checkpoint_sha256') != pins()['files']['model.safetensors']['sha256']:
        raise ValueError('fixed upstream/checkpoint reference identity required')
    steps = sum(len(c['expected_ids']) for c in stats['cases']) if natural else len(stats['cases'])*5
    if not stats['cases'] or (reference/'logits.bin').stat().st_size != steps*107520*4:
        raise ValueError('complete independent logits reference required')
    if hashlib.sha256((reference/'logits.bin').read_bytes()).hexdigest() != stats['logits_sha256']:
        raise ValueError('reference logits identity')
    d = real_directory(ROOT/'.local', create=True)/name
    d.mkdir()
    (d/'std').symlink_to(ROOT.parents[1]/'std', target_is_directory=True)
    for pkg in ('plamo-math', 'plamo-weights'):
        shutil.copytree(runtime/pkg, d/pkg, ignore=shutil.ignore_patterns('.neco'))
    helpers = (fixture/'session-check/src/main.fe').read_text()
    a = helpers.index('#entrypoint main;')
    b = helpers.index('#let model <- #match r', a)
    b = helpers.index('\n', b)+1
    prologue = helpers[:b]
    greedy = '''#let out <- require r; #let (out,host) <- download out; #let _ <- free out;
'''
    def phases(check):
        # One model call site per phase; avoid unrolling the 16-layer stack for
        # every case and feedback step in generated compiler input.
        state = 'model' if check else '(model,word)'
        carry = '' if check else ' (word : ArrayVL u8 = word)'
        code = f'#let {state} <- #loop (model : Session = model){carry} (case_index : i32 = 0i32) {{\n'
        code += f'#if i32_lt case_index {len(stats["cases"])}i32 {{\n'
        if not check:
            code += '#let word <- #if i32_eq case_index 0i32 { word } #else { #let (word,k) <- IO::sys_read stdin word 1i32; #let _ <- require_true (i32_eq k 1i32); word };\n'
        code += '#let (ids,expected) = '
        for index, case in enumerate(stats['cases']):
            ids = case['prefix']; expected = case['expected_ids']
            if (not 1 <= len(ids) <= 32 or (not 1 <= len(expected) <= 64 if natural else len(expected) != 5) or
                    any(type(token) is not int or not 0 <= token < 107520 for token in ids+expected)):
                raise ValueError('bounded prefix and feedback decode required')
            if natural and (expected[-1] not in (1,16) or any(t in (1,16) for t in expected[:-1])):
                raise ValueError('natural EOS required without post-EOS work')
            if index < len(stats['cases'])-1:
                code += f'#if i32_eq case_index {index}i32 {{\n'
            else:
                code += '{\n'
            code += f'#let ids = arrayvl_new i32 {len(ids)}i32; #let expected = arrayvl_new i32 {len(expected)}i32;\n'
            for i, token in enumerate(ids):
                code += f'#let ids = array_set ids {i}i32 {token}i32;\n'
            for i, token in enumerate(expected):
                code += f'#let expected = array_set expected {i}i32 {token}i32;\n'
            code += '(ids,expected) }'
            if index < len(stats['cases'])-1: code += ' #else '
        code += ';\n#let (ids,n) = std_core::primitive::array::array_len ids;\n'
        code += '#let (model,ids,r) <- plamo-math::session::prefill_checked model ids n; array_free ids;\n'+greedy
        if check: code += '#let host <- compare_logits host;\n'
        code += '#let (expected,best) = array_get expected 0i32; #let id <- select_id host best;\n'
        if not check:
            code += '#let _ <- IO::sys_write stdout "P\\n" 2i32;\n#let (word,k) <- IO::sys_read stdin word 1i32; #let _ <- require_true (i32_eq k 1i32);\n'
        code += '#let (expected,selected_count) = std_core::primitive::array::array_len expected;\n'
        code += '#let (model,expected) <- #loop (model : Session = model) (expected : ArrayVL i32 = expected) (id : i32 = id) (step : i32 = 0i32) {\n#if i32_lt step (i32_sub selected_count 1i32) {\n'
        code += '#let (model,r) <- step_checked model id (i32_add n step);\n'+greedy
        if check: code += '#let host <- compare_logits host;\n'
        code += '#let (expected,best) = array_get expected (i32_add step 1i32); #let id <- select_id host best;\n#continue model expected id (i32_add step 1i32);\n} #else { #break (model,expected); }; };\narray_free expected; #let model <- reset model;\n'
        if not check: code += '#let _ <- IO::sys_write stdout "D\\n" 2i32;\n'
        code += '#continue model '+('' if check else 'word ')+'(i32_add case_index 1i32);\n} #else { #break '+state+'; }; };\n'
        return code
    extra = '''#fn select_id : (host : ArrayVL f32) -> (expected : i32) -> i32 #with IO {
#let (host,r) = greedy_checked host; array_free host;
#let id <- #match r { Result::ok _ _ id => id, Result::err _ _ _ => { #let _ <- IO::panic "phase nonfinite"; }, };
#let _ <- require_true (i32_eq id expected); id
}
#fn compare_logits : (host : ArrayVL f32) -> ArrayVL f32 #with IO {
#let expected <- read_array 107520i32;
#let (host,expected) <- #loop (host : ArrayVL f32 = host) (expected : ArrayVL f32 = expected) (i : i32 = 0i32) {
#if i32_lt i 107520i32 {
#let (host,a) = array_get host i; #let (expected,b) = array_get expected i;
#let _ <- require_true (plamo-math::finite a);
#let _ <- close a b;
#continue host expected (i32_add i 1i32);
} #else { #break (host,expected); };
}; array_free expected; host
}
'''
    # Helper declarations must precede the entrypoint.
    prologue = prologue.replace('#entrypoint main;', extra+'\n#entrypoint main;')
    members = ['plamo-math', 'plamo-weights', 'phase-bench', 'phase-check']
    (d/'neco-package.json').write_text(json.dumps({'workspace': {'members': members}})+'\n')
    for check in (False, True):
        pkg = d/('phase-check' if check else 'phase-bench');(pkg/'src').mkdir(parents=True)
        (pkg/'neco-package.json').write_text(json.dumps({'name':pkg.name,'native-link-mode':'libc-start','native-libraries':['cuda'],'dependencies':{'plamo-math':{'workspace':True},'plamo-weights':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']})+'\n')
        code = prologue
        if not check:
            code += '''#let stdout <- IO::stdout; #let stdin <- IO::stdin;
#let _ <- IO::sys_write stdout "READY\\n" 6i32;
#let (model,word) <- #loop (model : Session = model) (word : ArrayVL u8 = arrayvl_new u8 1i32) {
#let (word,k) <- IO::sys_read stdin word 1i32;
#if i32_eq k 0i32 { #break (model,word); };
#let _ <- require_true (i32_eq k 1i32);
'''
        code += phases(check)
        if not check: code += '#continue model word; }; array_free word;\n'
        code += '#let _ <- session_free model; #let s <- IO::cu_ctx_destroy_v2 ctx; #let _ <- check s; ()\n}\n'
        (pkg/'src/main.fe').write_text(code)
    for package in ('phase-bench', 'phase-check'):
        subprocess.run([str(cli.resolve()),'build',str(d/package)],check=True,timeout=600)
    stats['runtime_sha256'] = {str(p.relative_to(d)):hashlib.sha256(p.read_bytes()).hexdigest() for pkg in ('plamo-math','plamo-weights') for p in sorted((d/pkg).rglob('*.fe'))}
    stats['compiler_sha256'] = hashlib.sha256(cli.read_bytes()).hexdigest()
    stats['generated_sha256'] = {str(p.relative_to(d)):hashlib.sha256(p.read_bytes()).hexdigest() for package in ('phase-bench','phase-check') for p in sorted((d/package).rglob('*')) if p.is_file() and (p.suffix in ('.ptx','.fe') or p.name in ('main','neco-package.json'))}
    stats['tensor_gate'] = fixture_stats.get('tensor_gate',False)
    if fixture_stats.get('tensor_down'): stats['tensor_down'] = True
    stats['natural_eos'] = natural
    stats['metric'] = 'resident prefill+download+CPU checked greedy; decode4 feedback+downloads+checked greedy+reset; each includes pipe handshake'
    if natural:
        stats['metric'] = 'resident prefill+download+checked greedy; feedback through natural EOS+downloads+checked greedy+reset; pipe handshake included'
    (d/'benchmark.json').write_text(json.dumps(stats,indent=2,ensure_ascii=False)+'\n')
    print(d,flush=True)


def run(d, report, timeout, warmup, repetitions, driver_profile=None):
    if os.path.lexists(report) or warmup < 1 or repetitions < 3 or not 0 < timeout <= 180:
        raise ValueError('fresh report, warmup>=1, repetitions>=3, child<=180s')
    stats=json.loads((d/'benchmark.json').read_text());start=time.monotonic();deadline=start+timeout
    profile_intervals = [] if driver_profile or os.environ.get('PLAMO_KERNEL_TIMES') else None
    env = None
    if driver_profile:
        mode, library, trace = driver_profile
        if os.path.lexists(trace) or trace.resolve() == report.resolve():
            raise ValueError('fresh driver trace separate from the phase report required')
        if not library.is_file():
            raise ValueError('driver observer shared library required')
        env = os.environ.copy()
        for key in ('LD_PRELOAD', 'PLAMO_KERNEL_TIMES', 'PLAMO_DRIVER_TRACE', 'PLAMO_DRIVER_PROFILE_MODE'):
            if env.get(key):
                raise ValueError(f'unset {key} for child-only driver profiling')
        env.update(LD_PRELOAD=str(library), PLAMO_DRIVER_TRACE=str(trace), PLAMO_DRIVER_PROFILE_MODE=mode)
    child=subprocess.Popen([str((d/'phase-bench/.neco/main').resolve())],stdin=subprocess.PIPE,stdout=subprocess.PIPE,cwd=ROOT.parents[1],env=env)
    def expect(line):
        if not select.select([child.stdout],[],[],max(0,deadline-time.monotonic()))[0]:raise TimeoutError('phase deadline')
        if child.stdout.readline()!=line:raise RuntimeError('phase protocol/child failure')
    try:
        expect(b'READY\n');initialization=time.monotonic()-start
        samples={c['name']:{'prefill':[],('decode' if stats.get('natural_eos') else 'decode4'):[]} for c in stats['cases']}
        if stats.get('natural_eos'):
            for phases in samples.values():phases['request']=[]
        for repetition in range(warmup+repetitions):
            for case in stats['cases']:
                for phase,line in (('prefill',b'P\n'),('decode' if stats.get('natural_eos') else 'decode4',b'D\n')):
                    before=time.monotonic_ns();child.stdin.write(b'R');child.stdin.flush();expect(line)
                    after=time.monotonic_ns()
                    elapsed=(after-before)*1e-9
                    if profile_intervals is not None:
                        profile_intervals.append(dict(case=case['name'], phase=phase,
                                                      repetition=repetition, start_ns=before, end_ns=after))
                    if repetition>=warmup:samples[case['name']][phase].append(elapsed)
                if repetition>=warmup and stats.get('natural_eos'):
                    samples[case['name']]['request'].append(samples[case['name']]['prefill'][-1]+samples[case['name']]['decode'][-1])
        child.stdin.close();code=child.wait(timeout=max(.001,deadline-time.monotonic()))
        if code:raise RuntimeError(f'phase child exit {code}')
        stats.update(samples_seconds=samples,initialization_seconds=initialization,total_seconds=time.monotonic()-start,warmup=warmup,repetitions=repetitions,binary_sha256=hashlib.sha256((d/'phase-bench/.neco/main').read_bytes()).hexdigest(),cuda_visible_devices=os.environ.get('CUDA_VISIBLE_DEVICES'))
        if profile_intervals is not None:
            stats['profile_intervals'] = profile_intervals
        if driver_profile:
            if not trace.is_file():
                raise RuntimeError('driver observer did not create a trace')
            stats['driver_profile'] = dict(mode=mode, library_sha256=hashlib.sha256(library.read_bytes()).hexdigest())
        stats['summary']={name:{phase:dict(median=statistics.median(values),minimum=min(values),maximum=max(values)) for phase,values in phases.items()} for name,phases in samples.items()}
        with report.open('x') as f:json.dump(stats,f,indent=2,ensure_ascii=False);f.write('\n')
        print(json.dumps(stats['summary']),flush=True)
    finally:
        if child.poll() is None:child.kill();child.wait()

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--natural',action='store_true');p.add_argument('--name');p.add_argument('--cli',type=Path);p.add_argument('--reference',type=Path);p.add_argument('--fixture',type=Path);p.add_argument('--runtime',type=Path,default=ROOT)
    p.add_argument('--run',type=Path);p.add_argument('--report',type=Path);p.add_argument('--timeout',type=float,default=180);p.add_argument('--warmup',type=int,default=1);p.add_argument('--repetitions',type=int,default=3)
    p.add_argument('--driver-profile', choices=('api', 'sync'))
    p.add_argument('--profile-library', type=Path)
    p.add_argument('--driver-trace', type=Path)
    a=p.parse_args()
    profile = None
    if any((a.driver_profile, a.profile_library, a.driver_trace)):
        if not all((a.run, a.report, a.driver_profile, a.profile_library, a.driver_trace)):
            p.error('driver profiling requires --run --report --driver-profile --profile-library --driver-trace')
        profile = (a.driver_profile, a.profile_library.resolve(), a.driver_trace.absolute())
    if a.run and a.report:run(a.run.resolve(),a.report,a.timeout,a.warmup,a.repetitions,profile)
    elif a.name and a.cli and a.reference and a.fixture:prepare(a.name,a.cli,a.reference,a.runtime,a.fixture,a.natural)
    else:p.error('prepare with --name --cli --reference --fixture [--runtime], or execute --run --report')
