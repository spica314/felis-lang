"""Single-source PFML3 contract oracle, not a translation runtime or tokenizer.

The independent reference check compares this builder with the verified upstream
Jinja template. Advanced options deliberately remain outside this initial scope.
"""
import re


def text(value, name):
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f'{name} must be a nonempty string')
    # Python permits surrogate strings; the public source contract is UTF-8.
    value.encode('utf-8', errors='strict')
    if '<|plamo:' in value:
        raise ValueError(f'{name} contains a reserved PFML token prefix')
    return value


def language(value, name):
    if value == 'ja(easy)':
        value = 'ja-easy'
    text(value, name)
    # The official template checks syntax, not membership in the language list.
    if not re.fullmatch(r'[a-z]{2,3}(?:-[a-z]{4})?', value):
        raise ValueError(f'{name} requires lowercase language syntax')
    return value


def build_prompt(source, target_lang, source_lang=None, **options):
    """Preserve source bytes; reject all advanced options, including unknown keys."""
    if options:
        raise ValueError(f'unsupported translation options: {sorted(options)}')
    source = text(source, 'source')
    target_lang = language(target_lang, 'target_lang')
    if source_lang is not None:
        source_lang = language(source_lang, 'source_lang')
    prompt = '<|plamo:bos|><|plamo:tag|>dataset<|plamo:msg|>translation<|plamo:tag|>input'
    if source_lang is not None:
        prompt += '<|plamo:key|>lang<|plamo:val|>' + source_lang
    return (prompt + '<|plamo:msg|>' + source + '<|plamo:tag|>output<|plamo:key|>lang<|plamo:val|>'
            + target_lang + '<|plamo:msg|>')
