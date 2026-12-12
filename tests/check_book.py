"""Check public book links, SUMMARY coverage, and canonical teaching excerpts.

Run from felis-lang/: python3 -B tests/check_book.py. No renderer dependency.
"""
from pathlib import Path
import json
import re
from urllib.parse import unquote, urlsplit

root = Path(__file__).resolve().parent.parent
book = root / "docs/the-felis-programming-language/src"
chapters = sorted(book.rglob("*.md"))
files = chapters.copy()
files += sorted((root / "tests/testcases").glob("book*/**/README.md"))
links = 0
for path in files:
    for target in re.findall(r"\]\(([^)]+)\)", path.read_text()):
        url = urlsplit(target)
        if url.scheme or url.netloc:
            upstream = re.fullmatch(r"/spica314/felis-lang/(?:blob|tree)/main/(.+)", url.path)
            if url.netloc != "github.com" or upstream is None:
                continue
            resolved = (root / unquote(upstream[1])).resolve()
        else:
            resolved = (path.parent / unquote(url.path)).resolve() if url.path else path.resolve()
            if path.is_relative_to(book):
                assert resolved.is_relative_to(book), (path, target, "outside rendered book")
        assert resolved.is_relative_to(root), (path, target, "outside public tree")
        assert resolved.exists(), (path, target)
        anchor = unquote(url.fragment)
        if anchor and resolved.suffix == ".md":
            headings = re.findall(r"^#+\s+(.+)$", resolved.read_text(), re.M)
            anchors = [re.sub(r"[^\w\- ]", "", h.lower()).replace(" ", "-") for h in headings]
            assert anchor in anchors, (path, target, "missing anchor")
        links += 1
summary = (book / "SUMMARY.md").read_text()
entries = re.findall(r"\]\(\./([^)]+)\)", summary)
expected = {path.relative_to(book).as_posix() for path in chapters if path.name != "SUMMARY.md"}
assert len(entries) == len(set(entries)), "duplicate chapter in SUMMARY"
assert set(entries) == expected, (set(entries) - expected, expected - set(entries))
for chapter, sources in [
    ("practice-01-owned-state.md", ["tests/testcases/book-owned-state/src/main.fe"]),
    ("practice-02-data-and-sharing.md", ["tests/testcases/book-data-sharing/src/main.fe"]),
    ("ch-13-propositions-and-proofs.md", ["std/std_math/src/math/eq/eq.fe", "std/std_math/src/math/nat/nat_add.fe"]),
]:
    canonical = [re.sub(r"\s+", "", (root / s).read_text()) for s in sources]
    for snippet in re.findall(r"```felis\n(.*?)\n```", (book / chapter).read_text(), re.S):
        assert any(re.sub(r"\s+", "", snippet) in src for src in canonical), (chapter, snippet)
for manifest in (root / "tests/testcases").glob("book*/**/neco-package.json"):
    json.loads(manifest.read_text())
print(f"Book links: {links}; SUMMARY, teaching excerpts, manifests: OK")
