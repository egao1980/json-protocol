---
system: json-protocol
test-system: json-protocol/tests
brief: docs/refs-partial.md
---

Implement partial JSON documents (egao1980/json-protocol#93), exactly as `docs/refs-partial.md` locks them. Needs serdes-protocol 0.6.0 (egao1980/serdes-protocol#47, #48) published first; raise the `:depends-on` floor.

- `json-syntax-error` (a `json-parse-error` and a `serdes-protocol:serdes-syntax-error`) for malformed text on every backend, with position, line, column, eof-p and the backend's condition as cause.
- `close-document` offered by strict `decode` / `decode-octets`; `:partial t` → `(values value incomplete)`.
- The closing-off rules of the brief, in a first-party layer over `*json-backend*` (jzon and yason).
- The jzon event parser: accepts `:aliases`, and `:partial t` gives the events of the partial value and `serdes-protocol:event-parser-incomplete`.
- serdes-protocol through its exported API only.

Done when `tests/partial-test.lisp` passes and the full suite stays green. Do not edit `tests/`, `tools/gen-partial-reference.py`, this file or `docs/refs-partial.md`.
