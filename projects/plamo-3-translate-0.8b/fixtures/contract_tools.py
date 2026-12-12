"""Offline, framework-free checks for the fixed PLaMo distribution (Python 3.11+)."""
import hashlib
import json
import math
import os
from pathlib import Path
import re
import stat
import struct

ROOT = Path(__file__).resolve().parents[1]
REPOSITORY = 'pfnet/plamo-3-translate-0.8b'
REVISION = '8b4d42855622093e610ba9b90c2d2b59f8d5c15d'
FILES = {'LICENSE/en', 'LICENSE/ja', 'README.md', 'chat_template.jinja',
         'config.json', 'generation_config.json', 'model.safetensors',
         'modeling_plamo.py', 'special_tokens_map.json', 'tokenization_plamo.py',
         'tokenizer.jsonl', 'tokenizer_config.json'}


def unique_object(pairs):
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError(f'duplicate JSON key: {key}')
        result[key] = value
    return result


def load(path):
    return json.loads(Path(path).read_text(encoding='utf-8'), object_pairs_hook=unique_object)


def digest(path):
    with Path(path).open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


def pins(path=None):
    p = load(path or ROOT / 'model-files.json')
    if p['repository'] != REPOSITORY or p['revision'] != REVISION or set(p['files']) != FILES:
        raise ValueError('repository/revision/file inventory mismatch')
    for name, entry in p['files'].items():
        if (entry['url'] != f'https://huggingface.co/{REPOSITORY}/resolve/{REVISION}/{name}' or
                type(entry['size_bytes']) is not int or entry['size_bytes'] <= 0 or
                not isinstance(entry['sha256'], str) or not re.fullmatch('[0-9a-f]{64}', entry['sha256'])):
            raise ValueError(f'invalid immutable source identity: {name}')
    return p


def real_directory(path, create=False):
    """Reject symlink ancestors as well as symlink leaves; never replace a path."""
    path = Path(path).absolute()
    for part in reversed((path, *path.parents)):
        if os.path.lexists(part):
            if not stat.S_ISDIR(part.lstat().st_mode):
                raise ValueError(f'expected a real directory: {part}')
        elif create:
            part.mkdir()
    return path


def regular(path):
    path = Path(path)
    real_directory(path.parent)
    if not stat.S_ISREG(path.lstat().st_mode):
        raise ValueError(f'expected a regular non-symlink source: {path}')


def verify_file(path, entry):
    # Runtime .local links are allowed; acquisition/cache callers also call regular().
    path = Path(path)
    if not path.is_file() or path.stat().st_size != entry['size_bytes'] or digest(path) != entry['sha256']:
        raise ValueError(f'file identity mismatch: {path}')


def verify_sources(directory, include_weights=True):
    directory = Path(directory)
    for name, entry in pins()['files'].items():
        if include_weights or name != 'model.safetensors':
            verify_file(directory / name, entry)


def read_header(path):
    with Path(path).open('rb') as stream:
        prefix = stream.read(8)
        if len(prefix) != 8:
            raise ValueError('short safetensors prefix')
        length, = struct.unpack('<Q', prefix)
        if not 0 < length <= 1024 * 1024:
            raise ValueError('invalid safetensors header length')
        data = stream.read(length)
        if len(data) != length:
            raise ValueError('short safetensors header')
    return length, json.loads(data, object_pairs_hook=unique_object)


def expected_shapes():
    shapes = {'model.embed_tokens.weight': [107520, 1536],
              'model.norm.weight': [1536], 'lm_head.weight': [107520, 1536]}
    for layer in range(16):
        prefix = f'model.layers.layers.{layer}.'
        for norm in ('pre_mixer_norm', 'post_mixer_norm', 'pre_mlp_norm', 'post_mlp_norm'):
            shapes[prefix + norm + '.weight'] = [1536]
        for name, shape in {'mixer.qkv_proj': [2304, 1536], 'mixer.o_proj': [1536, 2048],
                            'mixer.q_norm': [128], 'mixer.k_norm': [128],
                            'mlp.gate_up_proj': [12288, 1536], 'mlp.down_proj': [1536, 6144]}.items():
            shapes[prefix + name + '.weight'] = shape
    return shapes


def check_header(header, length, file_size, shapes=None):
    shapes = expected_shapes() if shapes is None else shapes
    tensors = {name: item for name, item in header.items() if name != '__metadata__'}
    if set(tensors) != set(shapes):
        raise ValueError('missing/extra tensor names')
    cursor = 0
    for name, item in sorted(tensors.items(), key=lambda kv: kv[1]['data_offsets']):
        if (set(item) != {'dtype', 'shape', 'data_offsets'} or item['dtype'] != 'BF16' or
                item['shape'] != shapes[name] or
                any(type(d) is not int or d <= 0 for d in item['shape']) or
                len(item['data_offsets']) != 2 or
                any(type(d) is not int or d < 0 for d in item['data_offsets'])):
            raise ValueError(f'tensor dtype/shape/offset mismatch: {name}')
        size = math.prod(item['shape']) * 2
        if cursor + size > 2**63 - 1 or item['data_offsets'] != [cursor, cursor + size]:
            raise ValueError(f'noncontiguous/overlapping/overflowing tensor: {name}')
        cursor += size
    if file_size != 8 + length + cursor:
        raise ValueError('trailing or truncated tensor payload')
    return tensors


def inspect_tokenizer(directory):
    rows = [json.loads(line) for line in (Path(directory) / 'tokenizer.jsonl').read_text(encoding='utf-8').splitlines()]
    if len(rows) != 107520 or len({row[0] for row in rows}) != len(rows):
        raise ValueError('tokenizer vocabulary length/duplicates')
    for row in rows:
        if (len(row) != 3 or not isinstance(row[0], str) or not row[0] or
                type(row[1]) not in (float, int) or not math.isfinite(row[1]) or
                row[2] not in {'NORMAL', 'CONTROL', 'UNKNOWN', 'BYTE', 'UNUSED'}):
            raise ValueError('invalid tokenizer row')
    byte_ids = {row[0]: i for i, row in enumerate(rows) if row[2] == 'BYTE'}
    if set(byte_ids) != {f'<0x{i:02X}>' for i in range(256)}:
        raise ValueError('incomplete byte fallback')
    return {'vocab_size': len(rows), 'types': {t: sum(row[2] == t for row in rows) for t in sorted({r[2] for r in rows})},
            'special_ids': {r[0]: i for i, r in enumerate(rows) if r[2] in ('CONTROL', 'UNKNOWN')},
            'byte_ids': byte_ids}


def check_tracked_contracts():
    """Validate checked-in derived contracts without model bytes or frameworks."""
    manifest = pins()
    schema = load(ROOT / 'weight-schema.json')
    tokenizer = load(ROOT / 'tokenizer-contract.json')
    for contract in (schema, tokenizer):
        if contract['repository'] != REPOSITORY or contract['revision'] != REVISION:
            raise ValueError('derived contract source identity mismatch')
    if schema['source'] != 'model.safetensors' or tokenizer['source'] != 'tokenizer.jsonl':
        raise ValueError('derived contract source filename mismatch')
    check_header(schema['tensors'], schema['header_bytes'],
                 manifest['files']['model.safetensors']['size_bytes'])
    expected = {'score_quantization':10000, 'invalid_score':-20000000, 'unknown_score':-10000000,
                'boundary_codepoint':0xEE00, 'boundary_token_id':10000000,
                'break_around_consecutive_spaces_threshold':2, 'break_around_repeated_chars_threshold':4,
                'add_bos_token':True, 'add_eos_token':False, 'bos_token_id':1, 'eos_token_id':1,
                'pad_token_id':3, 'generation_stop_ids':[1,16], 'hf_skip_special_ids':[0,1,3,16],
                'added_token_metadata_ids':[0,1,2,3,16]}
    for key, value in expected.items():
        if type(tokenizer[key]) is not type(value) or tokenizer[key] != value:
            raise ValueError(f'fixed tokenizer contract mismatch: {key}')
    vocab = tokenizer['vocabulary']
    if (vocab['vocab_size'] != 107520 or vocab['types'] != {'BYTE':256,'CONTROL':58,'NORMAL':107205,'UNKNOWN':1} or
            vocab['special_ids'].get('<|plamo:bos|>') != 1 or
            vocab['special_ids'].get('<|plamo:eos|>') != 2 or
            vocab['special_ids'].get('<|plamo:tag|>') != 16 or
            set(vocab['byte_ids']) != {f'<0x{i:02X}>' for i in range(256)} or
            len(set(vocab['byte_ids'].values())) != 256):
        raise ValueError('fixed tokenizer inventory mismatch')
    golden = load(ROOT / 'fixtures/reference-golden.json')['provenance']
    if (golden['upstream_revision'] != REVISION or
            golden['source_manifest_sha256'] != digest(ROOT / 'model-files.json') or
            # This immutable golden records its original capture environment.
            # Current execution uses reference_environment.verify_environment,
            # including the current package inventory and artifact guard.
            golden['reference_environment_sha256'] != 'dc7a3d903050a351fa19753dbf5e0d07ada636ad2c9a02c48d313d93770e9aba'):
        raise ValueError('representative reference provenance mismatch')
    return tokenizer


def check_source_settings(directory, contract):
    config = load(Path(directory) / 'config.json')
    expected = {'architectures':['Plamo3ForCausalLM'], 'hidden_size':1536, 'intermediate_size':6144,
                'num_hidden_layers':16, 'num_attention_heads':16, 'num_key_value_heads':1,
                'head_dim':128, 'vocab_size':107520, 'rms_norm_eps':1e-6,
                'window_size':2048, 'sliding_window_pattern':8, 'scale_embedding':False,
                'tie_word_embeddings':False, 'dtype':'bfloat16', 'rope_theta':1000000,
                'rope_local_theta':10000, 'rope_scaling_factor':256.0, 'initial_context_length':4096}
    for key, value in expected.items():
        if config[key] != value:
            raise ValueError(f'model source setting mismatch: {key}')
    generation = load(Path(directory) / 'generation_config.json')
    if (generation['eos_token_id'] != contract['generation_stop_ids'] or
            generation['bos_token_id'] != contract['bos_token_id'] or
            generation['pad_token_id'] != contract['pad_token_id']):
        raise ValueError('generation stop/special contract mismatch')
    settings = load(Path(directory) / 'tokenizer_config.json')
    for key in ('add_bos_token', 'add_eos_token', 'break_around_consecutive_spaces_threshold',
                'break_around_repeated_chars_threshold'):
        if settings[key] != contract[key]:
            raise ValueError(f'tokenizer source setting mismatch: {key}')
    if (settings['bos_token'] != '<|plamo:bos|>' or settings['eos_token'] != '<|plamo:bos|>' or
            settings['clean_up_tokenization_spaces'] is not False or
            sorted(map(int, settings['added_tokens_decoder'])) != contract['added_token_metadata_ids']):
        raise ValueError('tokenizer source special-token mismatch')
