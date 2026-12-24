# Partial JSON documents (json-protocol #93)

Contract for team-solve. Tests: `tests/partial-test.lisp` (failing until built), fixture `tests/partial-reference.sexp` (generator `tools/gen-partial-reference.py`).

Builds on serdes-protocol#47 / #48 (brief: serdes-protocol `docs/refs-partial.md`, branch `agent/refs-partial-contract-fdaf`). **serdes-protocol 0.6.0 must be published first**: these tests name its new exports and do not load before it.

User request (2026-12-24): "On malformed documents - both json and yaml - add mode that allows partial document to be parsed (effectively closing off the unbalanced \", (, [, { etc)".

## API

```lisp
(json-protocol:decode "{\"a\": [1, 2" :partial t)       ; → #<hash a → #(1 2)>, #<json-syntax-error eof position 11>
(json-protocol:decode-octets octets :partial t)          ; same
(serdes:decode "[1, @, 2]" :format :json :partial t)    ; → #(1), #<json-syntax-error position 4>
(serdes:with-event-parser (p source :format :json :partial t) …)
(handler-bind ((json-syntax-error #'serdes:close-document)) (decode "[1,")) ; → #(1)
```

- `json-syntax-error`: new, exported. A `json-parse-error` and a `serdes-protocol:serdes-syntax-error`. `decode` / `decode-octets` signal it for any malformed text, on every backend; readers `serdes-parse-error-position` (0-based characters into the decoded text), `-line` (1-based), `-column` (0-based), `serdes-syntax-error-eof-p`. Its `json-error-cause` is the backend's condition when the backend signalled one (hardening-test `decode-invalid-utf-8` keeps checking that).
- `decode` / `decode-octets` take `:partial` (default NIL). NIL: one value, as before. T: `(values value incomplete)`, INCOMPLETE the closed `json-syntax-error` or NIL.
- Strict `decode` offers `close-document` with every `json-syntax-error` it can close.
- The jzon event parser (`json-serdes-backend`'s `backend-make-event-parser` method) accepts `:aliases` (any value; JSON has no anchors, the events never change) and `:partial`. With `:partial t` its events are those of the value partial `decode` gives; `serdes:event-parser-incomplete` returns the closed condition after EOF.

## Closing-off rules (locked)

The cut point is the end of input, or the first character the grammar rejects. Text after it is ignored. At the cut:

| Case | Rule | Example → value |
| --- | --- | --- |
| Open array / object | closed | `{"a": [1, 2` → `{"a": [1, 2]}` |
| Trailing comma | dropped | `[1,` → `[1]` |
| Key with no value (or cut inside the key) | dropped with its key | `{"a": 1, "b":` → `{"a": 1}`; `{"a` → `{}` |
| String value cut short | kept as read | `{"a": "x` → `{"a": "x"}` |
| Escape cut short (`\`, `\u00`) | dropped | `"abc\u00` → `"abc"` |
| Literal cut short (`tru`, `nul`, `f`) | dropped | `[tru` → `[]` |
| Number not complete in JSON grammar (`-`, `1.`, `1e`, `1e+`) | dropped | `[1.` → `[]` |
| Number complete at the cut | kept | `[12` → `[12]` |
| Rejected character | cut there | `[1, @, 2]` → `[1]`; `[1 2]` → `[1]` |
| Text after a complete value | ignored, reported | `{"a":1}garbage` → `{"a":1}`, position 7, eof-p NIL |
| Nothing began (`""`, `"   "`, `tru`, `-`, `@`, `]`) | error stands, no `close-document` | — |
| UTF-8 octets cut inside a sequence (`decode-octets`) | the partial sequence is a truncation | `["ab` + `#xC3` → `["ab"]`, position 4 |
| Invalid UTF-8 inside the text | `json-parse-error`, not a syntax error, never closed | — |

- Limits stay: `:max-depth`, `:max-string-length` (a cut string counts), `:max-number-length` signal `json-parse-limit-error`. `:duplicate-keys :error` still signals `json-duplicate-name-error`; other policies apply to the closed value.
- Events: no `:object-key` for a key that gets no value; end events for every open collection; then EOF.

## Backend (investigated)

- jzon (third-party, our fork `egao1980/jzon`) stops at the first error and does not expose its state; a string cut short is lost inside it. yason the same, and it is lenient on bad numbers (#95).
- So the closing-off is first-party, in json-protocol, over any `*json-backend*`: a small grammar scanner over the decoded text finds the cut point, the last point where the prefix closes into valid JSON, the open strings and collections; the closed text then goes to the backend's strict decode. Position, line, column and eof-p come from the scanner. The same scanner can run before the backend in strict mode to raise `json-syntax-error` uniformly (it also covers #94 and #95 for malformed input).
- Event parser in `:partial t` mode may read the whole source into memory first (partial mode is for small, cut-off documents: LLM output, logs). Strict streaming is unchanged.

## Parity

`tests/partial-reference.sexp`, from jiter 0.21.0 `partial_mode='trailing-strings'` and partial-json-parser 0.2.1.1.post7:

- jiter: 22 of 25 rows agree; the 3 others (`[1, @, 2]`, `[1 2]`, `{"a": 1, "b": x}`) are mid-document errors, where jiter raises.
- partial-json-parser: 16 of 25 (it completes `tru` / `nul` / `1.` and raises on any malformed text).
- Node and Java: serdes-protocol brief, Prior art.

## For the user to confirm

1. Half literals and half numbers are dropped (jiter), not completed (partial-json-parser, Vercel AI SDK).
2. `:partial t` also closes at the first malformed character, not only at the end of input.
3. A truncated UTF-8 sequence at the end of the octets counts as truncation.
4. The event parser reads the whole source in `:partial` mode.

## Done when

- `tests/partial-test.lisp` passes on jzon and yason; the full suite stays green.
- `.asd` minor bumps (json-protocol 0.16.0, json-backend-jzon 0.13.0) with the serdes-protocol 0.6.0 floor; README.
- Demo: cl-stack-demos `harness/serdes` (an LLM-style truncated JSON stream decoded chunk by chunk).
