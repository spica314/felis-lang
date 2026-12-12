"""Regenerate the embedded case table from the reviewed independent vectors.tsv.

Run: python3 -B tests/testcases/base64/generate-fixture.py
No compiler, third-party package, or generated ELF editing is involved.
"""
import csv
import re
from pathlib import Path

root = Path(__file__).resolve().parent
rows = []
with (root / "vectors.tsv").open() as source:
    for row in csv.DictReader(source, delimiter="\t"):
        data = bytes.fromhex(row["source_hex"])
        output = bytes.fromhex(row["expected_hex"])
        rows.append(
            f'{len(data):04d}{len(output):04d}{row["decode"]}'
            f'{int(row["alphabet"] == "url_safe")}{int(row["padding"] == "required")}'
            f'{int(row["capacity"]):04d}{int(row["offset"]) + 1:04d}{int(row["result"]) + 4:04d}'
            + data.hex() + output.hex()
        )
fixture = root / "src/base64.fe"
text, count = re.subn(r'#let result = run_cases "[0-9a-f]*" [0-9]+i32;',
                     '#let result = run_cases "' + "".join(rows) + f'" {len(rows)}i32;',
                     fixture.read_text())
assert count == 1
fixture.write_text(text)
print(f"generated {len(rows)} independent cases")
