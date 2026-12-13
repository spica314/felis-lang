"""Slow, independent CPU contract oracle; not the Felis runtime.

A forward vocabulary trie and backwards minimum-cost DP implement the published
score contract. This deliberately does not use upstream Aho-Corasick tables or
NumPy/Numba, so it can cross-check upstream reference IDs before a Felis port.
"""
import json
from pathlib import Path
import re


class TokenizerOracle:
    def __init__(self, path):
        self.rows = [json.loads(line) for line in Path(path).read_text(encoding='utf-8').splitlines()]
        self.trie = {}
        self.byte_ids = {}
        self.raw = []
        for index, (piece, score, kind) in enumerate(self.rows):
            self.raw.append(bytes([int(piece[3:5], 16)]) if kind == 'BYTE' else piece.encode())
            if kind == 'BYTE':
                self.byte_ids[int(piece[3:5], 16)] = index
                continue
            node = self.trie
            for char in piece:
                node = node.setdefault(char, {})
            node[None] = (index, round(score * 10000))
        # Upstream inserts an internal zero-cost boundary token last. The PUA
        # scalar is reserved internally even when supplied literally by a caller.
        self.trie['\uee00'] = {None: (10000000, 0)}

    def encode(self, text, add_special_tokens=False):
        text.encode('utf-8', errors='strict')
        text = re.sub(r'(<\|plamo:[^|\s]{,64}\|>)', '\uee00' + r'\1' + '\uee00', text)
        text = re.sub(r'((.)\2{3,}| {2,})', '\uee00' + r'\1' + '\uee00', text)
        n = len(text)
        scores = [2**60] * n + [0]
        paths = [None] * n
        for pos in range(n - 1, -1, -1):
            node = self.trie
            candidates = []
            for end in range(pos, n):
                node = node.get(text[end])
                if node is None:
                    break
                if None in node:
                    index, score = node[None]
                    if score > -20000000:
                        candidates.append((end + 1, index, score))
            # Upstream enumerates longer matches first and only changes the
            # winner on a strict improvement. Unknown fallback is considered last.
            candidates.reverse()
            candidates.append((pos + 1, -1, -10000000))
            for end, index, score in candidates:
                cost = scores[end] - score
                if cost < scores[pos]:
                    scores[pos] = cost
                    paths[pos] = end, index
        ids = [1] if add_special_tokens else []
        pos = 0
        while pos < n:
            end, index = paths[pos]
            if index == -1:
                ids.extend(self.byte_ids[b] for b in text[pos].encode())
            elif index != 10000000:
                ids.append(index)
            pos = end
        return ids

    def decode(self, ids, skip_special_tokens=False):
        if any(type(i) is not int or not 0 <= i < len(self.rows) for i in ids):
            raise ValueError('token ID out of range')
        # HF skip_special_tokens uses registered role/additional tokens. Although
        # ID 2 has special=true metadata, it is not a registered EOS role.
        special = {0, 1, 3, 16}
        return b''.join(self.raw[i] for i in ids if not skip_special_tokens or i not in special).decode('utf-8', errors='replace')
