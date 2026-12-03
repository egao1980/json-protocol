"""Freeze Python json.dumps output for json-protocol's :style :python tests.

Run once from the repository root and commit the result:

    uv run python -I tools/gen-python-dumps.py > tests/python-dumps.sexp

Each line of the output is one Lisp form (ID VALUE OPTIONS EXPECTED):
VALUE in json-protocol's data model, OPTIONS a plist for ENCODE (always
with :style :python), EXPECTED the exact json.dumps string. No Python is
needed at test time.

Value notation (tests/python-test.lisp builds the Lisp value):
  dict          -> alist (("k" . v) ...)       ordered input
  Hash(dict)    -> (:hash ("k" . v) ...)       hash-table input
  {} / Hash()   -> (:hash)                     empty object
  list          -> #(...)                      vector
  None/True/False -> :null / T / NIL
  float         -> double-float literal, or (:float "inf"|"-inf"|"nan")
  str           -> "..." literal, or (:codes N ...) when it holds control
                   characters other than newline
"""

import json
import math
import sys


class Hash(dict):
    """A dict that stands for a Lisp hash-table: members in sorted order."""


def lisp_string(s):
    if any((ord(c) < 0x20 and c != "\n") or 0xD800 <= ord(c) <= 0xDFFF
           or ord(c) == 0x7F for c in s):
        return "(:codes " + " ".join(str(ord(c)) for c in s) + ")"
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def lisp_float(x):
    if math.isnan(x):
        return '(:float "nan")'
    if math.isinf(x):
        return '(:float "inf")' if x > 0 else '(:float "-inf")'
    r = repr(x)
    if "e" in r:
        m, e = r.split("e")
        return f"{m}d{e}"
    return f"{r}d0"


def lisp_value(v):
    if v is None:
        return ":null"
    if v is True:
        return "T"
    if v is False:
        return "NIL"
    if isinstance(v, int):
        return str(v)
    if isinstance(v, float):
        return lisp_float(v)
    if isinstance(v, str):
        return lisp_string(v)
    if isinstance(v, list):
        return "#(" + " ".join(lisp_value(x) for x in v) + ")"
    if isinstance(v, dict):
        members = " ".join(f"({lisp_string(k)} . {lisp_value(x)})"
                           for k, x in v.items())
        if isinstance(v, Hash) or not v:
            return f"(:hash {members})" if members else "(:hash)"
        return f"({members})"
    raise TypeError(v)


def to_python(v):
    """Hash members are encoded in sorted (code point) order."""
    if isinstance(v, Hash):
        return {k: to_python(v[k]) for k in sorted(v)}
    if isinstance(v, dict):
        return {k: to_python(x) for k, x in v.items()}
    if isinstance(v, list):
        return [to_python(x) for x in v]
    return v


VALUES = [
    ("null", None), ("true", True), ("false", False),
    ("int-0", 0), ("int-neg", -7), ("int-big", 123456789012345678901234567890),
    ("float-1", 1.0), ("float-0.1", 0.1), ("float-neg-zero", -0.0),
    ("float-zero", 0.0), ("float-1e-05", 1e-05), ("float-1e-04", 1e-04),
    ("float-1e+20", 1e20), ("float-1e16", 1e16), ("float-1e15", 1e15),
    ("float-123.456", 123.456), ("float-1.5e-07", 1.5e-07),
    ("float-third", 1 / 3), ("float-1e22", 1e22), ("float-min", 5e-324),
    ("float-max", 1.7976931348623157e308), ("float-100", 100.0),
    ("float-big-digits", 12345678901234567.0), ("float-neg", -2.5e-10),
    ("float-inf", math.inf), ("float-ninf", -math.inf), ("float-nan", math.nan),
    ("str-empty", ""), ("str-hello", "hello"),
    ("str-quote", 'quote " backslash \\ slash /'),
    ("str-escapes", "\n\r\t\b\f"), ("str-controls", "\x00\x01\x1f\x7f"),
    ("str-latin", "café"), ("str-cjk", "日本語"),
    ("str-astral", "😀 emoji 𝄞"), ("str-ls-ps", "a b c"),
    ("list-empty", []), ("dict-empty", {}),
    ("list-nested", [1, [2, [3, []]], {}]),
    ("dict-empties", {"a": {}, "b": []}),
    ("dict-nested", {"name": "x", "args": {"z": 1, "a": [True, False, None]},
                     "list": [{"q": 1.5, "b": "é"}, []]}),
    ("dict-keys", {"b": 1, "a": 2, "é": 3, "Z": 4, "aa": 5, "😀": 6,
                   "ｚ": 7, "\n": 8}),
    ("hash", Hash({"b": [1, 2], "a": Hash({"y": None, "x": "日"}), "c": {}})),
    ("list-of-dicts", [{"role": "user", "content": "hi"},
                       {"role": "assistant", "content": "", "tool_calls": []}]),
]

OPTIONS = [
    ("default", {}, ""),
    ("no-ascii", {"ensure_ascii": False}, ":ensure-ascii nil"),
    ("indent-2", {"indent": 2}, ":indent 2"),
    ("indent-4", {"indent": 4}, ":indent 4"),
    ("indent-0", {"indent": 0}, ":indent 0"),
    ("indent-2-no-ascii", {"indent": 2, "ensure_ascii": False},
     ":indent 2 :ensure-ascii nil"),
    ("sort", {"sort_keys": True}, ":sort-keys t"),
    ("sort-indent-2", {"sort_keys": True, "indent": 2},
     ":sort-keys t :indent 2"),
    ("compact", {"separators": (",", ":")},
     ':item-separator "," :key-separator ":"'),
    ("compact-no-ascii", {"separators": (",", ":"), "ensure_ascii": False},
     ':item-separator "," :key-separator ":" :ensure-ascii nil'),
    ("odd-separators-indent-2", {"separators": (" ; ", " = "), "indent": 2},
     ':item-separator " ; " :key-separator " = " :indent 2'),
]


def main():
    out = sys.stdout
    out.write(";;;; Generated by tools/gen-python-dumps.py -- do not edit.\n")
    for vid, value in VALUES:
        for oid, kwargs, lisp_opts in OPTIONS:
            expected = json.dumps(to_python(value), **kwargs)
            out.write(f'("{vid}/{oid}" {lisp_value(value)} '
                      f"(:style :python {lisp_opts}) {lisp_string(expected)})\n")


if __name__ == "__main__":
    main()
