# decode-all (json-protocol #88)

Contract for team-solve. Needed by egao1980/yaml-protocol#53: its yaml-test-suite check reads `in.json` files that hold several JSON texts one after another (18 of 274 cases, e.g. `6XDY`, `9DXL`, `M7A3`), and drops its private JSON reader once json-protocol can read them.

Tests: `tests/decode-all-test.lisp` (new). Every case runs on the built-in backend, jzon, yason and with `*json-backend*` NIL. At contract time those 17 tests fail (`decode-all` is not defined); the rest of the suite passes.

## API

```lisp
(json-protocol:decode-all (format nil "{~%  \"a\": 1~%}~%{\"b\": 2}~%"))
;; → #(#<hash-table "a"→1> #<hash-table "b"→2>), a simple-vector

(json-protocol:decode-all "")          ; → #()
(json-protocol:decode-all "1 2 [3]")   ; → #(1 2 #(3))
(json-protocol:decode-all "[1] x")     ; json-syntax-error, position 4, line 1, column 4
```

- New export from `json-protocol`: function `decode-all`.
- `(decode-all source &key max-string-length max-depth max-number-length duplicate-keys)`, the keys and their defaults as `decode` has them (`*json-max-string-length*`, `*json-max-depth*`, `*json-max-number-length*`, `*json-duplicate-keys*`). No `:partial`.
- Sources as `decode`: string, UTF-8 octet vector, character stream (read to its end).

## Locked decisions

1. **What a source holds.** Zero or more JSON texts. Between two texts, and before the first and after the last, any amount of JSON whitespace (space, tab, CR, LF), including none. A text ends where its value ends: `{}[1]"a"` is three texts; `12` is one number; two numbers or literals need whitespace between them. A comma, a BOM, a record separator or any other character between texts is a syntax error.
2. **Result.** A fresh `simple-vector` of the values in source order; `#()` for an empty or whitespace-only source.
3. **Each value is `decode`'s.** On every backend, each element is what `decode` gives for that text alone on the same backend (numbers `eql`, so `-0` → `-0.0d0` on jzon and the built-in backend; strings, vectors, `equal` hash-tables).
4. **Backends.** `decode-all` dispatches like `decode`: `*json-backend*`, or the built-in backend while it is NIL (`*json-backend*` stays NIL). Same results on built-in, jzon and yason. How a backend finds where a text ends is the solver's choice; no new generic function is required by this slice.
5. **Limits and duplicates per text.** `max-depth`, `max-number-length` and `max-string-length` apply to each text as `decode` applies them, and signal `json-parse-limit-error`. `duplicate-keys` applies in every text: `:first`, `:last`, `:error` (`json-duplicate-name-error`), and `:backend` does what `decode` does on that backend (`:last` on jzon and the built-in backend; yason signals).
6. **Errors.** Malformed text signals `json-syntax-error` with position, line and column counted in the whole source (0-based position and column, 1-based line, as `decode` reports them) and `eof-p` true when the source ends inside a text. Trailing garbage after the last value is an error. `decode-all` does not offer `serdes-protocol:close-document`.
7. **Not in this slice.** `:partial`, a lazy reader (`do-json-values` / `map-json-values`), RFC 7464 record separators, and the serdes `:json` input stream (still one value per line).

## Starting point

`decode` and the built-in backend in `src/builtin.lisp` (it reads by position over one string). jzon can keep reading after one element; yason reads from a stream. A backend that cannot say where a text ended may fall back on the built-in reader to find the boundaries, then decode each text with its own `backend-decode` (offsetting the error position).

## Dependents

- yaml-protocol#53: `tests/suite-test.lisp` `%read-json` becomes `json-protocol:decode-all`; raise its json-protocol floor.

## Done when

- `tests/decode-all-test.lisp` passes on all four rows and the full suite stays green; nothing in `tests/` edited.
- `.asd` minor bump (json-protocol 0.18.0); README section "Several texts"; a line in the capability brief `cl-stack/docs/capabilities/` for JSON (separate docs PR).
- Demo: cl-stack-demos `harness/json`, `decode-all` over a file of several pretty-printed texts, and one syntax error naming its line in the whole file.
