"""Build a GPU load regression with a tiny generated schema; run separately."""
import argparse
import json
from pathlib import Path
import shutil
import struct
import subprocess

from contract_tools import ROOT, real_directory
from generate_weight_schema import generate


CHUNK = 4 * 1024 * 1024
WORDS = (0, 0x8000, 1, 0x807F, 0x80, 0x7F7F, 0xFF7F, 0xBF80)
PROBE = """
#use std_core::io::IO;
#use std_core::result::Result;
#use std_core::primitive::array::ArrayVL;
#use std_core::primitive::array::array_len;
#use std_core::primitive::array::array_get;
#use std_core::primitive::array::array_free;
#use std_core::primitive::i32::i32_add;
#use std_core::primitive::i32::i32_sub;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::i32::i32_mod;
#use std_core::primitive::i32::i32_mul;
#use std_core::primitive::i32::i32_shl;
#use std_core::primitive::i32::i32_from_u8;
#use std_core::primitive::i32::i32_bits_from_f32;
#use std_core::primitive::static_bytes::static_bytes_get;
#use std_core::option::Option;
#use std_core::path::pathbuf_new;
#use std_core::path::pathbuf_push;
#use std_core::string::string_free;
#use plamo-math::bf16_load::DeviceWeights;
#use plamo-weights::loader::PlamoLoadError;
#entrypoint main;

#fn check_cuda : (status : i32) -> () #with IO {
    #if i32_eq status 0i32 { () } #else { #let _ <- IO::panic "probe CUDA failure"; }
}
#fn check_values : (values : ArrayVL f32) -> (id : i32) -> bool {
    #let (values,length) = array_len values;
    #let (values,valid) = #loop (values : ArrayVL f32 = values) (i : i32 = 0i32) {
        #if i32_eq i length { #break (values,true); };
        #let p = i32_mul (i32_mod (i32_add i id) 8i32) 4i32;
        #let bits = #loop (shift : i32 = 0i32) (bits : i32 = 0i32) {
            #if i32_eq shift 4i32 { #break bits; };
            #let digit = i32_sub (i32_from_u8 (static_bytes_get WORD_BYTES (i32_add p shift))) 65i32;
            #continue (i32_add shift 1i32) (i32_add (i32_shl bits 4i32) digit);
        };
        #let expected = i32_shl bits 16i32;
        #let (values,value) = array_get values i;
        #if i32_eq (i32_bits_from_f32 value) expected { #continue values (i32_add i 1i32); }
        #else { #break (values,false); };
    };
    array_free values;
    valid
}
#fn check_weights : (weights : DeviceWeights) -> i32 #with IO {
    #let (weights,status) <- #loop (weights : DeviceWeights = weights) (id : i32 = 0i32) {
        #if i32_eq id 163i32 { #break (weights,0i32); };
        #let (weights,slot) = plamo-math::bf16_load::take weights id;
        #match slot {
            Option::none _ => { #break (weights,10i32); },
            Option::some _ buffer => {
                #let (buffer,values) <- plamo-math::download buffer;
                #let valid = check_values values id;
                #let _ <- plamo-math::free buffer;
                #if valid { #continue weights (i32_add id 1i32); }
                #else { #break (weights,11i32); };
            },
        };
    };
    #let _ <- plamo-math::bf16_load::free_weights weights;
    status
}
#fn main : () #with IO {
    #let arg <- IO::arg 1i32;
    #let (path,arg) = pathbuf_push (pathbuf_new 4096i32) arg;
    string_free arg;
    #let status <- IO::cu_init 0i32; #let _ <- check_cuda status;
    #let (status,device) <- IO::cu_device_get 0i32; #let _ <- check_cuda status;
    #let (status,ctx) <- IO::cu_ctx_create_v2 0i32 device; #let _ <- check_cuda status;
    #let result <- plamo-math::bf16_load::load path;
    #let code <- #match result {
        Result::ok _ _ weights => check_weights weights,
        Result::err _ _ error => #match error {
            PlamoLoadError::eof => 2i32, PlamoLoadError::trailing => 3i32,
            PlamoLoadError::nonfinite => 4i32, PlamoLoadError::schema => 5i32,
            PlamoLoadError::header => 6i32, PlamoLoadError::io _ => 7i32,
        },
    };
    #let status <- IO::cu_ctx_destroy_v2 ctx; #let _ <- check_cuda status;
    #let _ <- IO::sys_exit code;
    ()
}
"""


def checkpoint():
    schema = {}
    payload = bytearray()
    for tensor in reversed(range(163)):
        count = CHUNK // 2 + 11 if tensor == 162 else 3 + tensor % 13
        words = WORDS[tensor % 8:] + WORDS[:tensor % 8]
        pattern = struct.pack('<8H', *words)
        start = len(payload)
        payload.extend((pattern * ((count + 7) // 8))[:2 * count])
        schema[f'tensor_{tensor:03d}'] = dict(dtype='BF16', shape=[count], data_offsets=[start, len(payload)])
    header = json.dumps(schema, separators=(',', ':')).encode()
    return dict(reversed(schema.items())), struct.pack('<Q', len(header)) + header, payload


def prepare(name, cli):
    if not name or Path(name).name != name or name in ('.', '..'):
        raise ValueError('fresh workspace name must be one path component')
    directory = real_directory(ROOT/'.local', create=True)/name
    directory.mkdir(exist_ok=False)
    (directory/'std').symlink_to(ROOT.parents[1]/'std', target_is_directory=True)
    for package in ('plamo-math', 'plamo-weights'):
        shutil.copytree(ROOT/package, directory/package, ignore=shutil.ignore_patterns('.neco'))
    schema, _, _ = checkpoint()
    (directory/'plamo-weights/src/schema.fe').write_text(generate(schema))
    (directory/'neco-package.json').write_text(json.dumps(
        {'workspace': {'members': ['plamo-math', 'plamo-weights', 'probe']}}))
    (directory/'probe/src').mkdir(parents=True)
    (directory/'probe/neco-package.json').write_text(json.dumps({
        'name': 'probe', 'native-link-mode': 'libc-start', 'native-libraries': ['cuda'],
        'dependencies': {package: {'workspace': True} for package in ('plamo-math', 'plamo-weights')},
        'felis-bin-entrypoints': ['src/main.fe'],
    }))
    word_bytes = ''.join(chr(65 + ((word >> shift) & 15)) for word in WORDS for shift in (12, 8, 4, 0))
    (directory/'probe/src/main.fe').write_text(PROBE.replace('WORD_BYTES', f'"{word_bytes}"'))
    subprocess.run([cli.resolve(), 'build', directory/'probe'], check=True, timeout=600)
    print(directory)


def run(directory):
    _, header, payload = checkpoint()
    binary = directory/'probe/.neco/main'
    cases = [
        ('valid', header, payload, 0),
        ('truncated-word', header, payload[:-1], 2),
        ('trailing', header, payload + b'x', 3),
        ('wrong-schema', header.replace(b'tensor_162', b'invalid_162'), b'', 5),
    ]
    for bits in (0x7F80, 0xFF80, 0x7F81, 0xFFC1):
        offset = CHUNK + 6
        invalid = bytearray(payload)
        struct.pack_into('<H', invalid, offset, bits)
        cases.append((f'nonfinite-{bits:04x}', header, invalid, 4))
    for name, header, body, expected in cases:
        path = directory/'probe-input.safetensors'
        with path.open('xb') as output:
            output.write(header)
            output.write(body)
        try:
            result = subprocess.run([binary, path], capture_output=True, timeout=30)
            assert result.returncode == expected, (name, result)
        finally:
            path.unlink()
    print(f'{len(cases)} BF16 GPU cases passed, including complete bitwise comparison')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    modes = parser.add_subparsers(dest='mode', required=True)
    build = modes.add_parser('prepare')
    build.add_argument('--name', required=True)
    build.add_argument('--cli', type=Path, required=True)
    execute = modes.add_parser('run')
    execute.add_argument('directory', type=Path)
    args = parser.parse_args()
    if args.mode == 'prepare':
        prepare(args.name, args.cli)
    else:
        run(args.directory.resolve())
