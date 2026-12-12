"""Verify the packed server's 32K budget on one CUDA device."""

import argparse
import contextlib
import http.client
import json
from pathlib import Path
import selectors
import socket
import subprocess

from benchmark_openai import measure
from contract_tools import pins, verify_file
from pfml3 import build_prompt
from tokenizer_oracle import TokenizerOracle


MODEL = 'plamo-3-translate-0.8b'
CAPACITY = 32768
SENTENCE = '猫は窓のそばで眠っています。'


def payload(text, count, key='max_tokens', stream=False):
    return json.dumps({
        'model': MODEL,
        'messages': [{'role': 'user', 'content': text}],
        key: count,
        'stream': stream,
    }, ensure_ascii=False).encode()


def request(port, timeout, expected, body=None):
    method, path = ('GET', '/v1/models') if body is None else ('POST', '/v1/chat/completions')
    with contextlib.closing(http.client.HTTPConnection('127.0.0.1', port, timeout=timeout)) as conn:
        conn.request(method, path, body, {'Content-Type': 'application/json'} if body else {})
        response = conn.getresponse()
        raw = response.read()
        assert response.status == expected, (response.status, expected, raw[:512])
        return json.loads(raw)


def complete(port, timeout, body):
    choice = request(port, timeout, 200, body)['choices'][0]
    return choice['message']['content'], choice['finish_reason']


def run(binary, vocab, checkpoint, source_vocab, timeout):
    verify_file(source_vocab, pins()['files']['tokenizer.jsonl'])
    oracle = TokenizerOracle(source_vocab)
    short_count = len(oracle.encode(build_prompt(SENTENCE, 'en')))
    assert short_count == 23, short_count
    short_limit = CAPACITY - short_count

    long_text = '1 2 3 4 5 6 7 8 9 0 ' * 3274 + '1 2 3 4 '
    long_count = len(oracle.encode(build_prompt(long_text, 'en')))
    assert long_count == 32760, long_count
    long_limit = CAPACITY - long_count
    assert len(payload(long_text, long_limit)) > 65536

    with socket.socket() as probe:
        probe.bind(('127.0.0.1', 0))
        port = probe.getsockname()[1]
    args = [binary, vocab, checkpoint, 'en', '-', str(port), '9']
    with subprocess.Popen(args, stderr=subprocess.PIPE) as server:
        try:
            with selectors.DefaultSelector() as ready:
                ready.register(server.stderr, selectors.EVENT_READ)
                assert ready.select(timeout), 'server readiness timeout'
                assert server.stderr.readline() == b'R\n', 'server startup failed'

            models = request(port, timeout, 200)
            assert [model['id'] for model in models['data']] == [MODEL], models
            request(port, timeout, 400, payload(SENTENCE, short_limit + 1))
            expected_short = ('The cat is sleeping by the window.', 'stop')
            assert complete(port, timeout, payload(SENTENCE, short_limit, 'max_completion_tokens')) == expected_short
            print('near-32K requested output accepted and stopped normally at EOS', flush=True)

            longer_output = SENTENCE * 100
            expected_output = complete(port, timeout, payload(longer_output, 65))
            assert expected_output[0] and expected_output[1] == 'length', expected_output
            output_sse = measure(port, payload(longer_output, 65, stream=True), timeout)
            assert (output_sse['output'], output_sse['finish_reason']) == expected_output
            print('65 generated tokens matched in JSON and SSE', flush=True)

            request(port, timeout, 400, payload(long_text, long_limit + 1, stream=True))
            long_sse = measure(port, payload(long_text, long_limit, stream=True), timeout)
            assert long_sse['output'], long_sse
            print(json.dumps({'prompt_tokens': long_count, 'requested_tokens': long_limit,
                              **long_sse}, ensure_ascii=False), flush=True)
            assert complete(port, timeout, payload(long_text, long_limit)) == (
                long_sse['output'], long_sse['finish_reason'])
            assert complete(port, timeout, payload(SENTENCE, 16)) == expected_short
            assert server.wait(timeout=timeout) == 0
            print('exact 32K JSON/SSE match and short-request reset passed', flush=True)
        finally:
            if server.poll() is None:
                server.terminate()
                try:
                    server.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    server.kill()
                    server.wait()
            errors = server.stderr.read().decode(errors='replace')
            if errors:
                print(errors, end='', flush=True)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('binary', type=Path)
    parser.add_argument('vocab', type=Path)
    parser.add_argument('checkpoint', type=Path)
    parser.add_argument('source_vocab', type=Path)
    parser.add_argument('--timeout', type=float, default=300)
    args = parser.parse_args()
    if args.timeout <= 0:
        parser.error('--timeout must be positive')
    run(args.binary.resolve(), args.vocab, args.checkpoint, args.source_vocab, args.timeout)
