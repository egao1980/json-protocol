# Built-in backend (json-protocol #98)

Contract for team-solve. Slice of egao1980/yaml-protocol#34, option 2 (user decision 2026-12-24): yaml-protocol's dependency-free JSON reader and writer move here as a backend, with the protocol's limits and duplicate-name policy. yaml-protocol then uses it for its JSON fast path and `:style :json` (its own step, after this ships).

Tests: `tests/builtin-test.lisp` (new) and a `"builtin"` row in every cross-backend suite (`conformance-test`, `hardening-test`, `surrogate-test`, `partial-test`, `python-test`, `mapping-test`). At contract time 58 of 209 tests fail, every one on the built-in backend; the jzon and yason rows pass.

## API

```lisp
(json-protocol:make-builtin-backend)   ; → #<builtin-backend>, a json-backend
(json-protocol:use-builtin-backend)    ; sets *json-backend*, returns it (as use-jzon-backend)

(let ((json-protocol:*json-backend* nil))   ; no backend loaded or selected
  (json-protocol:decode "[1,2.5,null]")      ; → #(1 2.5d0 :null), via the built-in backend
  (json-protocol:encode '(("z" . 1))))      ; → "{\"z\":1}"
```

- New exports from `json-protocol`: class `builtin-backend`, `make-builtin-backend`, `use-builtin-backend`.
- `backend-encode` and `backend-decode` methods on `builtin-backend`. `backend-decode` takes `:max-string-length`, `:max-depth` and `:duplicate-keys` itself, as jzon's method does. Sources: string, UTF-8 octet vector, character stream.
- `use-builtin-backend` also runs `install-serdes-json-hooks`, as `use-jzon-backend` does.

## Locked decisions

1. **Default when `*json-backend*` is NIL.** `decode`, `decode-octets`, `encode` and `encode-to-octets` use the built-in backend; the "load json-backend-jzon" errors go. `*json-backend*` stays NIL: nothing is selected as a side effect. Loading json-backend-jzon still selects jzon when nothing is selected (#64), so a stack with jzon loaded keeps jzon.
2. **In json-protocol itself.** No new system and no new dependency of any kind. The code lives in `src/` of the `json-protocol` system.
3. **Limits.** `:max-depth` (default 512), `:max-number-length` (default 4300), `:max-string-length` (default none, member names count) and their `*json-max-…*` variables signal `json-parse-limit-error` with the limit's kind and value, through `decode` and through `backend-decode` directly.
4. **Duplicate names.** `:first`, `:last`, `:error` (`json-duplicate-name-error` with its `continue` / `use-value` restarts) through `store-member`. The backend's own policy (`:backend`, the default) is `:last`, as jzon, `JSON.parse` and `json.loads`.
5. **Same outcome as jzon.** For every shared case the decoded value is the same (numbers `eql`, so type and the sign of zero count) and the encoded text is the same string; for failing input, the same condition kind (`json-syntax-error`, `json-parse-limit-error`, `json-duplicate-name-error`, `json-parse-error`; encode: `json-unsupported-value-error`, `json-circular-value-error`, `json-key-error`, `json-encode-error`). Corpus: `*builtin-decode-corpus*`, `%builtin-encode-corpus` and a JSON-shaped document (`builtin-decodes-as-jzon`, `builtin-encodes-as-jzon`).
6. **Numbers.** Integers read as integers of any size (subject to `max-number-length`). Any number with `.` or an exponent reads as a `double-float`, whatever `*read-default-float-format*` says. `-0` reads as `-0.0d0` (jzon). A number outside the double range (`1e400`, and underflow such as `1e-400` or `2e-324`) is a `json-parse-error`; `5e-324` reads as the smallest denormal. Leading zeros, `+1`, `.5`, `1.`, `NaN`, `Infinity` are syntax errors. Encode: floats as jzon writes them (`1.0e300`, `-0.0`, `0.5` for `1/2`); infinities and NaN signal `json-encode-error`.
7. **Strings.** `\uXXXX` pairs combine into one character (a pair on ABCL). A lone surrogate escape decodes to its own code point, U+FFFD where the Lisp has no surrogate characters (README "Surrogates", #29). Raw control characters below U+0020 inside a string are a syntax error. On output: `\"`, `\\`, `\b`, `\f`, `\n`, `\r`, `\t`, other controls as `\u00XX` (uppercase hex), lone surrogates as `\uXXXX`; DEL, U+2028, U+2029 and characters past U+FFFF raw.
8. **Key order.** Encode: an alist in alist order (first occurrence of a name wins), a hash-table in code-point order of its names (`code-point<`), never `maphash` order; nested values too; `json-members` is the one mapping. Decode: objects are `equal` hash-tables, so no order.
9. **Whitespace and leftovers.** Space, tab, CR, LF only. Text after the value, a BOM, form feed or NBSP is a syntax error (yaml-protocol strips its own BOM before it calls `decode`).
10. **Errors.** Malformed text signals `json-syntax-error` with position, line, column and eof-p, and `decode` offers `serdes-protocol:close-document` as for every backend (#93). The built-in backend has no third-party condition, so `json-error-cause` may be NIL for its syntax errors (the one place `hardening-test` treats it differently).
11. **Partial documents.** `:partial t` and `close-document` work the same with the built-in backend and with no backend (`partial-test` rows).
12. **Not in this slice.** The serdes event parser (`serdes:make-event-parser … :format :json`) stays jzon's. Python style (`:style :python`) is unchanged and independent of the backend.

## Starting point

yaml-protocol 0.12.0 `src/parser.lisp` (`%json-ws` … `try-json-fast-path`, L1663–1886) and `src/emitter.lisp` (`emit-json`, L483). Gaps against this contract: no limits other than depth, no duplicate policy, lone and paired `\u` surrogates not combined, `%read-decimal-float` instead of jzon's float reading, a BOM accepted, `%emit-quoted` escapes that differ from jzon's. Port the reader's shape (one pass over a simple-string, no intermediate events); the writer goes through `json-members`, `json-value`, `write-json-string` and `float-special`, which json-protocol already exports.

## Speed

Baseline (SBCL 2.6.11, arm64, best of 5, a 3.6 MB JSON-shaped document, `%corpus-document 20000`): yaml-protocol 0.12.0 fast path 44 ms; `json-protocol:decode` on jzon 77 ms. Report the built-in backend's `decode` on the same document in the PR; it must beat jzon's 77 ms. The yaml-protocol step measures its decode before and after the switch.

## Dependents

- rpc-backend-htmx `tests/session-test.lisp` L261 expects a `json-error` with `*json-backend*` NIL; that test changes when this ships (file it on rpc-backend-htmx with the release).
- yaml-protocol tests bind `json:*json-backend*` to NIL to reach its private writer; they move with the yaml-protocol step.

## For the user to confirm

1. The built-in backend is the default when `*json-backend*` is NIL; jzon stays the default once loaded.
2. jzon is the reference for every number, string and error case, quirks included: `-0` → `-0.0d0`, underflow (`1e-400`) is an error, floats written as `1.0e300`.
3. `:backend` duplicate policy of the built-in backend is `:last`.
4. BOM, form feed and NBSP around the value are syntax errors (JSON grammar), as jzon.

## Done when

- The full suite passes on jzon, yason and the built-in backend; nothing in `tests/` edited.
- `.asd` minor bump (json-protocol 0.17.0); README section "Built-in backend"; the speed figure in the PR.
- Demo: cl-stack-demos `harness/json`, decode and encode with no backend system loaded, one limit error with its condition.
