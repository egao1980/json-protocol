---
system: json-protocol
test-system: json-protocol/tests
brief: docs/builtin-backend.md
---

Implement the built-in backend (egao1980/json-protocol#98, slice of egao1980/yaml-protocol#34), exactly as `docs/builtin-backend.md` locks it.

- Exports `builtin-backend`, `make-builtin-backend`, `use-builtin-backend`; `backend-encode` / `backend-decode` methods taking the limits and the duplicate-name policy.
- `decode`, `decode-octets`, `encode`, `encode-to-octets` use it when `*json-backend*` is NIL, without setting `*json-backend*`.
- Same outcome as jzon on every shared case: numbers, strings and surrogates, key order, condition kinds.
- In the `json-protocol` system, no new dependency. Start from yaml-protocol 0.12.0's reader and writer (the brief names the gaps); json-protocol's own exported mapping for the writer.
- Measure `decode` of `(%corpus-document 20000)` against the brief's baseline and put the figure in the PR.

Done when `tests/builtin-test.lisp` and every `builtin` row pass and the full suite stays green. Do not edit `tests/`, this file or `docs/builtin-backend.md`.
