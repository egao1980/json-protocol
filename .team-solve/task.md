---
system: json-protocol
test-system: json-protocol/tests
brief: docs/decode-all.md
---

Implement `json-protocol:decode-all` (egao1980/json-protocol#88, needed by egao1980/yaml-protocol#53), exactly as `docs/decode-all.md` locks it.

- Export `decode-all` from `json-protocol`: every JSON text of a source of concatenated texts, as a simple-vector; same keys, limits, duplicate-name policy and sources as `decode`.
- Each value is what `decode` gives for that text on the same backend; results the same on the built-in backend, jzon, yason and with `*json-backend*` NIL.
- Syntax errors carry position, line and column in the whole source; no `close-document` restart.
- No new dependency.

Done when `tests/decode-all-test.lisp` passes and the full suite stays green. Do not edit `tests/`, this file or `docs/decode-all.md`.
