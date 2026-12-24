"""Freeze jiter's partial-mode output for json-protocol's :partial tests.

Run once from the repository root and commit the result:

    uv run --with jiter==0.21.0 --with partial-json-parser==0.2.1.1.post7 python -I tools/gen-partial-reference.py > tests/partial-reference.sexp

Each line of the output is one Lisp form (INPUT JITER PJP): INPUT the
truncated or malformed JSON text, JITER the compact JSON text
jiter.from_json(INPUT, partial_mode='trailing-strings') returns, PJP the
same for partial_json_parser.loads; :ERROR where the library raises. No
Python is needed at test time. tests/partial-test.lisp checks how many
rows json-protocol agrees with (the brief records the counts).
"""

import json

import jiter
from partial_json_parser import loads

INPUTS = [
    '{"a": [1, 2', '{"a": 1, "b"', '{"a": 1, "b":', '[1,', '"abc', '"abc\\u00',
    '[tru', '[1.', '[1e', '[-', '[12', '{"a": "x', '{', '[{"b": [true, {"c": "d',
    '{"a": nul', '[1.5', '{"a": "x\\', '["a", "b', '{"a', '[[], [',
    '[1, @, 2]', '{"a":1}garbage', '[1 2]', '{"a": 1, "b": x}', '[1, 2]]',
]


def lisp_string(s):
    return '"' + s.replace('\\', '\\\\').replace('"', '\\"') + '"'


def run(f, text):
    try:
        return lisp_string(json.dumps(f(text), separators=(',', ':')))
    except Exception:
        return ':error'


for text in INPUTS:
    jit = run(lambda t: jiter.from_json(t.encode(), partial_mode='trailing-strings'), text)
    pjp = run(loads, text)
    print(f'({lisp_string(text)} {jit} {pjp})')
