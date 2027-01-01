# json-protocol

CLOS JSON encode/decode for [cl-stack](https://github.com/egao1980/cl-stack) (RFC 8259).

YAML 1.2 is a **superset of JSON**. [`yaml-protocol`](https://github.com/egao1980/yaml-protocol) is a **separate repo** that CLOS-extends this protocol (`yaml-backend` ⊆ `json-backend`). jzon stays the RFC 8259 `:json` path — we do not parse JSON through YAML by default, and this package does **not** depend on YAML.

| System | Role |
|--------|------|
| `json-protocol` | Generics, conditions, `encode` / `decode`, the built-in backend (used while no backend is selected) |
| `json-backend-jzon` | Selected once loaded, for an application that wants it — [com.inuoe.jzon](https://github.com/Zulu-Inuoe/jzon) |
| `json-backend-yason` | Alternate — [yason](https://github.com/phmarek/yason) |

OCI **0.3.0** (all three systems; `:style :python` json.dumps output; alist key order guaranteed; octets decode through `encoding-protocol`; no decode size limits by default) — hard-implements [`serdes-protocol`](https://github.com/egao1980/serdes-protocol) `:json` (JSONL + event pull).  
Backends **0.3.1**: jzon event reads keep the depth limit across `parse-next-event` and `parse-next-element`; `close-event-parser` closes a pathname source (serdes-protocol 0.4.0). yason `decode` rejects content after the value.  
**Cookbook:** [json.md](https://github.com/egao1980/cl-stack/blob/main/docs/cookbooks/json.md) · [serdes.md](https://github.com/egao1980/cl-stack/blob/main/docs/cookbooks/serdes.md) · Brief: [json-protocol.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/json-protocol.md).

**JSON octets** (`json-protocol` 0.3.2, Jzon and Yason backends 0.3.5) always use UTF-8, even when the caller binds `encoding-protocol:*encoding*` to another codec. This applies to `encode-to-octets`, `decode-octets`, octet input to `decode`, and the Jzon event parser.

## Publish

`publish-checkout.yml` publishes each system as its own package, tagged with its own `.asd` `:version`. Bump the `.asd` to release; there is no tag override.

## Duplicate object names

In 0.6.0, `decode`, `decode-octets` and `backend-decode` accept
`:duplicate-keys`. Use `:first` to keep the first value, `:last` to
keep the last or `:error` to signal `json-duplicate-name-error` (a
`json-parse-error`; 0.13.0). Read the name with
`json-duplicate-name-error-name`, not from the message text. Restart
`continue` keeps the first value, `use-value` stores the value given.
For example, use
`(stack-json:decode text :duplicate-keys :error)` to require unique names.
Backends store members through `store-member`.

**Encode errors** (0.13.0; 0.14.0 on every backend): a value with no
mapping (see below) signals `json-unsupported-value-error`
(`json-error-datum`) with a `use-value` restart, on jzon, yason and in
Python style. A bad or colliding
object key signals `json-key-error` (`json-error-datum`,
`json-key-error-collision-p`). `json-error-message` falls back to the
condition's report.

The keyword defaults to `*json-duplicate-keys*`. Its initial value,
`:backend`, preserves the existing behavior. Jzon keeps the last value
and Yason rejects duplicates. An explicit keyword overrides a binding.

Names are compared after decoding escapes, case sensitively and separately
for each object. All values must still parse, including discarded values.
The option concerns document decoding. It does not change encoding or
the event reader. Custom `backend-decode` methods must accept the new keyword.

## Built-in backend

`json-protocol` 0.17.0 (#98) has its own JSON reader and writer, with no dependency. `decode`, `decode-octets`, `encode` and `encode-to-octets` work with no backend system loaded:

```lisp
(asdf:load-system "json-protocol")
(json-protocol:decode "[1,2.5,null]")       ; => #(1 2.5d0 :NULL)
(json-protocol:encode '(("z" . 1)))         ; => "{\"z\":1}"
json-protocol:*json-backend*                ; => NIL, still
```

- API: class `builtin-backend` (a `json-backend`), `make-builtin-backend`, `use-builtin-backend` (sets `*json-backend*`, installs the serdes hooks, returns the backend, as `use-jzon-backend`). `backend-decode` on it takes a string, UTF-8 octets or a character stream, and `:max-string-length`, `:max-depth`, `:duplicate-keys` itself; numbers follow `*json-max-number-length*` (`decode` binds it to its own `:max-number-length`).
- Default rule: while `*json-backend*` is NIL the four facade functions use the built-in backend and leave the variable NIL. Loading `json-backend-jzon` still selects jzon when nothing is selected, so a stack with jzon loaded keeps jzon.
- Limits: `:max-depth` (512), `:max-number-length` (4300), `:max-string-length` (none; member names count) signal `json-parse-limit-error` through `decode` and through `backend-decode`. A number with an exponent past ±100000 is a `json-parse-error`.
- Duplicate names: `:first`, `:last`, `:error` through `store-member`; the backend's own policy (`:backend`) is `:last`, as jzon.
- jzon is the reference: the same decoded values (numbers `eql`), the same encoded text and the same condition kinds. Integers of any size; `.` or an exponent gives a `double-float` whatever `*read-default-float-format*` says, rounded exactly; `-0` is `-0.0d0`; a number outside the double range (`1e400`, `1e-400`) is a `json-parse-error`. Floats are written as jzon writes them (`1.0e300`, `4.9e-324`, `0.5` for `1/2`). Malformed text is a `json-syntax-error` with no cause (there is no third-party condition), with `close-document` and `:partial t` as on every backend. Strings: `\uXXXX` pairs combine, a lone surrogate is its own code point. Whitespace is space, tab, CR and LF only; a BOM is a syntax error.
- Speed: `decode` of a 3.6 MB JSON-shaped document (`%corpus-document 20000`) takes 39 ms, jzon 78 ms (SBCL 2.6.11, arm64, best of 5). The reader uses an explicit stack, so a direct `backend-decode` with `:max-depth nil` does not exhaust the control stack.
- serdes-protocol (0.22.0, #109): loading `json-protocol` registers `:json`, so `(serdes-protocol:decode "[1]" :format :json)` works with no backend system loaded.
- Still jzon's: the serdes event parser (`serdes:make-event-parser … :format :json`). `:style :python` does not depend on the backend.

## Quick use

```lisp
(asdf:load-system "json-backend-jzon")              ; selects jzon unless a backend is selected
(json-protocol:encode '(("a" . 1) ("b" . :null))) ; => "{\"a\":1,\"b\":null}"
(stack-json:decode "{\"a\":false}")                 ; nick; "a" → NIL
```

**Loading selects little** (`json-protocol` 0.8.0, `json-backend-jzon` 0.8.0): loading jzon sets `*json-backend*` only when it is NIL. Loading `json-protocol` registers `:json` with serdes-protocol (0.22.0) without changing `serdes-protocol:*serdes-format*` or `*serdes-backend*`. Select explicitly with `use-jzon-backend`, `use-yason-backend`, `use-json-serdes-backend` or a `let`.

**HTTP bodies:** `(asdf:load-system "json-protocol/http")` registers `:json` through `http-protocol:register-data-codec` (http-protocol 0.9.0 or later); the codec calls `encode` / `decode`, so it follows `*json-backend*`. `json-protocol/http:register-http-json-codec` registers it again after `http-protocol:unregister-data-codec`. `install-http-json-hooks` is gone.

**Decode limits** (`json-protocol` 0.4.0, backends 0.4.0): strings have no length limit by default, since JSON-RPC peers (ACP, MCP) carry whole files. Nesting stops at 512 (`*json-max-depth*`) and a number token at 4300 characters (`*json-max-number-length*`, Python's `int_max_str_digits`); `nil` lifts either. A number with an exponent beyond ±100000 is always a `json-parse-error`. Depth and numbers are checked in one pass before the backend parses (`check-source-limits`), so hostile input fails at once and never exhausts the stack. Past a limit `decode` signals `json-parse-limit-error` (both a `json-parse-error` and a `json-limit-error`; `json-limit-error-limit` → `:max-string-length` / `:max-depth` / `:max-number-length`). The jzon event parser uses the same specials, for events and elements alike; it checks numbers for every source kind.

**Streams** (`json-protocol` 0.5.0, `json-backend-jzon` 0.5.0): the jzon event parser checks a stream or pathname source as jzon reads it, through `(make-source-limits-stream stream :max-number-length n :max-depth d)`: a character or UTF-8 octet stream that signals what `check-source-limits` signals from the read that passes the limit, without reading ahead or keeping the text. `[1e1000000000]` from a stream is now a `json-parse-error` at once (it hung in jzon's number reader). Event-parser errors that are neither jzon's nor the protocol's (`floating-point-overflow` for `1e400`) are `json-parse-error`s too, with the original as `json-error-cause`.

**Decode errors:** every decode failure is a `json-parse-error`: syntax errors from the event parser, invalid UTF-8 in octets, backend errors. `json-error-cause` returns the original condition.

**Syntax errors and partial documents** (`json-protocol` 0.16.0, `json-backend-jzon` 0.13.0, serdes-protocol 0.6.0, #93): `decode` and `decode-octets` check the text against the RFC 8259 grammar in one pass (no recursion) on every backend, and signal `json-syntax-error` for malformed text. It is a `json-parse-error` and a `serdes-protocol:serdes-syntax-error`: `serdes-parse-error-position` (0-based characters into the decoded text), `-line` (1-based), `-column` (0-based), `serdes-syntax-error-eof-p`; `json-error-cause` / `serdes-error-cause` give the backend's own condition, or NIL when the backend signalled none. yason gets stricter: `-`, `[01]`, `[1,]`, `2.`, `1E+` and raw control characters in strings are now errors there too (#94, #95). When a value began, strict `decode` offers the `serdes-protocol:close-document` restart; `:partial t` returns `(values value incomplete)`, INCOMPLETE the closed condition or NIL. The cut is the end of input or the first rejected character; text after it is ignored. At the cut open collections are closed, a cut string value is kept as read, and a trailing comma, a key with no value, a cut escape (half a surrogate pair included), a half literal and a number not complete in the grammar (`-`, `1.`, `1e`, `1e+`) are dropped. Nothing began (`""`, `tru`, `-`, `]`): the error stands, no restart. Octets that end inside a UTF-8 sequence are a truncation (eof-p); invalid UTF-8 inside is a `json-parse-error`, never closed. Limits and `:duplicate-keys :error` still signal. `close-json-text` gives the closed text and the condition, for backends whose parser cannot close a document itself; `:backend` (default `*json-backend*`) names whose condition is the cause, and the jzon event parser passes jzon (#97).

```lisp
(json-protocol:decode "{\"a\": [1, 2" :partial t)  ; → {"a": [1, 2]}, #<json-syntax-error … end of input>
(handler-bind ((json-protocol:json-syntax-error #'serdes-protocol:close-document))
  (json-protocol:decode "[1, @, 2]"))                ; → #(1)
(serdes-protocol:decode "[1, \"ab" :format :json :partial t) ; → #(1 "ab"), condition
```

The jzon event parser (`backend-make-event-parser`) takes `:aliases` (no effect: JSON has no anchors) and `:partial`. With `:partial t` it reads the whole source, closes it as `decode :partial t` does and emits the events of that value; `serdes-protocol:event-parser-incomplete` returns the condition after EOF. Strict streaming is unchanged.

**Error translation** (`json-protocol` 0.7.0, backends 0.7.0): backends translate only foreign conditions (the JSON library's own, `json-foreign-error`: reader, arithmetic, stream and encoding errors), with `handler-bind`, so the stack is not unwound: restarts offered where the original was signalled stay available to the caller's handlers. A `type-error` or other programming error inside a backend reaches the caller as itself. Backends use `(with-json-translation (json-parse-error :prefix "…" :types (lib:error)) …)` and `translate-json-error`; `source-text` reads a string, UTF-8 octet or stream source. Encoding a NaN or an infinity is a `json-encode-error` on both backends (`float-special`). `backend-encode` no longer takes `:false-nil`.

```lisp
(json-protocol:decode text :max-string-length (* 16 1024 1024) :max-depth 64)
(json-protocol:decode text :max-depth nil :max-number-length nil) ; no limits
(let ((json-protocol:*json-max-string-length* 65536)) (json-protocol:decode text))
```

Value mapping: objects → string-key hash-tables; arrays → vectors; `null` → `:null`; `false`/`true` → `nil`/`t`. Encoding `nil` → `false`.

**Deterministic encoding (every backend and implementation):** the same value always encodes to the same bytes, so output can feed content hashes, prompt-cache prefixes and golden files.

- An alist (ordered input) keeps its order, nested alists included. On a duplicate key the first occurrence wins (`assoc` semantics).
- A hash-table (unordered input) encodes with its keys sorted by code point (`code-point<`, 0.9.0), never in `maphash` order; on a Lisp with UTF-16 strings (ABCL) a key past U+FFFF still sorts after U+E000–U+FFFF. Keys that name the same member (`:a` and `"a"`) signal `json-encode-error`.
- A plist is a list, so it encodes as an array, not an object.
- One mapping for every writer (`json-protocol` 0.12.0, backends 0.10.0 / 0.11.0): `json-kind` says what a value is (`:null :true :false :string :number :object :array`, or NIL outside the mapping), `json-members` / `do-json-members` give an object's members, `json-member-name` a key's name (string, downcased symbol, or an integer in decimal: integer hash-table keys now encode on every backend). Backend authors use these, and write every value through `with-json-value` / `call-with-json-value` (0.14.0).
- Output is compact (no whitespace).
- Strings are written by `write-json-string` (`json-protocol` 0.10.0, `json-backend-yason` 0.10.0): a character past U+FFFF is raw UTF-8 on every backend, as `JSON.stringify` writes it; control characters and lone surrogates are `\uXXXX`.

```lisp
(json-protocol:encode '(("z" . 1) ("a" . (("y" . 2) ("b" . 3))) ("z" . 9)))
;; => "{\"z\":1,\"a\":{\"y\":2,\"b\":3}}"
```

### Values outside the mapping (0.14.0, #83)

Every other value is written as its `json-value`, a generic function in
the protocol. The default methods give what jzon wrote for them, and
jzon, yason and `:style :python` all go through it, so the bytes are the
same everywhere.

| Value | Written as | Example |
|-------|------------|---------|
| `cl:null` | null | `null` |
| other symbol | its name, case kept, package dropped | `:foo` → `"FOO"`, `'\|camelCase\|` → `"camelCase"` |
| character | one-character string | `#\a` → `"a"` |
| pathname | native namestring | `#p"a b.txt"` → `"a b.txt"` |
| array of rank 0 or ≥ 2 | nested arrays | `#2A((1 2) (3 4))` → `[[1,2],[3,4]]` |
| structure, standard object | object of its bound slots | `{"x":1,"y":null}` |
| complex number | `json-complex-value` (0.15.0, #89): no default method, so `json-unsupported-value-error` + `use-value` until you define one | |
| dotted list, function, anything else | `json-unsupported-value-error`, `use-value` restart | |

Objects: bound slots only, in `closer-mop:class-slots` order (inherited
slots first on SBCL and CCL). The member name is the slot name, downcased
unless it has a lower-case letter. A slot holding NIL writes `false` when
its `:type` is `boolean`, `[]` when `list`, else `null`. No bound slots:
`{}`. Slot values go through the mapping like any other value (an alist
slot is an object). An object that contains itself signals
`json-circular-value-error` (a `json-unsupported-value-error`, same
restart), and so does an array or object that contains itself (0.21.0).

**Encode limits** (0.21.0, #103): arrays and objects nest at most
`*json-max-depth*` deep (512, as for `decode`; `nil` lifts it). Past it
every backend and style signals `json-encode-limit-error` (a
`json-encode-error` and a `json-limit-error`, limit `:max-depth`), so a
deep value never exhausts the stack.

Changes for jzon callers: complex numbers and functions were `{}`, dotted
lists a `type-error`; values in slots were written by jzon's own rules
(alists failed, hash-tables in `maphash` order). Values that worked before
encode as before.

Specialise `json-value` for your own classes, or to change a kind:

```lisp
(defmethod json-protocol:json-value ((m money))
  `(("amount" . ,(money-text m)) ("currency" . ,(money-currency m))))

(defmethod json-protocol:json-value ((s symbol)) ; keywords as lower case
  (string-downcase (symbol-name s)))
```

Complex numbers have no JSON form, so `json-value` hands them to their
own generic, `json-complex-value`, which has no method until you define
one. Then every writer writes the same bytes:

```lisp
(defmethod json-protocol:json-complex-value ((n complex))
  (vector (realpart n) (imagpart n)))
(json-protocol:encode '(("z" . #c(3 -4))))  ; => "{\"z\":[3,-4]}"
```

A method may return any value; one still outside the mapping goes through
`json-value` again. Returning the object itself maps it to nothing.
`call-next-method` gives the default (for an object, its slot alist).

**Python `json.dumps` output (`:style :python`):** Both backends use `write-python-json`. Starting in `json-protocol` 0.3.3, `:ensure-ascii nil` leaves ordinary Unicode characters intact and still escapes lone surrogates as `\uXXXX` in keys and values so the output remains valid UTF-8. Options take `json.dumps` defaults. With no `:style`, any of them selects the Python style; with an explicit `:style :compact` one of them signals `json-encode-error` (0.11.0; `:false-nil` is gone too). With `:stream`, `encode` writes and returns no values in both styles. The options: `:indent` (NIL, an integer or a string), `:item-separator` / `:key-separator` (`", "` and `": "`; `","` with `:indent`), `:ensure-ascii` (T; `\uXXXX`, surrogate pairs above the BMP), `:sort-keys` (code point order), `:allow-nan` (T: `NaN`, `Infinity`). Floats print as Python's `repr` (`1.0`, `1e-05`, `1e+16`, `-0.0`). `encode-to-octets` takes the same options. Tests compare against frozen `json.dumps` output (`tools/gen-python-dumps.py`).

**Surrogates (`\uXXXX` escapes):** a high + low surrogate pair decodes to its code point in planes 1–16, on every backend. A lone surrogate escape, high or low (`"abc\ud83d"`, which Chrome and other JS engines send when a string cuts an emoji in half), decodes to its own code point, as Python's `json.loads` and `JSON.parse` do; on a Lisp without surrogate characters it becomes U+FFFD. Encoding writes surrogate characters as `\uXXXX` escapes, as `JSON.stringify` does, so the output stays valid UTF-8 and decodes back to the same string. On ABCL (`char-code-limit` #x10000) a code point past U+FFFF is its UTF-16 surrogate pair of characters, escaped or raw UTF-8, as `encoding-protocol` 0.12.0 holds it (`encoding-protocol:code-point-string`, `string-code-points`). jzon needs `com.inuoe.jzon` 1.1.4.4 (egao1980/jzon; #37, #29, #43), yason needs `yason` 0.8.3.2 (egao1980/yason; #39, #43). Tests compare every high surrogate and the lone cases against frozen `json.loads` output (`tools/gen-python-surrogates.py`).

0.22.1:

- Floats encode much faster, with the same text (#120): the shortest digits are found in scaled integers, no longer in ratios. A batch with 408 doubles takes 20 ms instead of 261 ms on Miser in WebAssembly, 0.23 ms instead of 1.1 ms on SBCL.

0.22.0:

- Loading `json-protocol` registers `:json` with serdes-protocol on the backend in use, the built-in one included (#109). A library depends on `json-protocol` only; the application names a backend system when it wants another one.

0.21.0 (`json-backend-jzon` 0.13.3):

- `encode` stops at `*json-max-depth*` with `json-encode-limit-error`, and at a container that contains itself with `json-circular-value-error`, on every backend and style (#103). A list whose tail comes back to itself is outside the mapping (`json-unsupported-value-error`); it used to hang. The jzon writer's own cap of 128 is gone. `check-decode-limits` needs no stack.

0.20.0 (`json-backend-jzon` 0.13.2):

- Float digits are computed exactly for both styles (#106). Python style now breaks ties to even as CPython does (`-1733099691197917.25` → `-1733099691197917.2`).
- A float overflow in `:style :python` is a `json-encode-error` (#102).
- `decode-octets` takes octets only. A string signals `type-error`: use `decode` (#110).
- The jzon element reader (`serdes-protocol:parse-next-element`) follows `*json-duplicate-keys*` as `decode` does (#104).

```lisp
;; transformers' tojson: json.dumps(x, ensure_ascii=False, indent=2)
(json-protocol:encode '(("role" . "user") ("content" . "héllo")) :style :python :ensure-ascii nil :indent 2)
(json-protocol:encode '(("b" . 1) ("a" . 2)) :sort-keys t) ; => "{\"a\": 2, \"b\": 1}"
```

## Several texts

`decode-all` (0.18.0, #88) reads a source that holds several JSON texts
one after another and returns them as a fresh simple-vector, in order.

```lisp
(json-protocol:decode-all (format nil "{~%  \"a\": 1~%}~%{\"b\": 2}~%"))
;; → #(#<hash-table "a"→1> #<hash-table "b"→2>)
(json-protocol:decode-all "")          ; → #()
(json-protocol:decode-all "1 2 [3]")   ; → #(1 2 #(3))
(json-protocol:decode-all "[1] x")     ; json-syntax-error, position 4, line 1, column 4
```

- Sources as `decode`: string, UTF-8 octets, character stream (read to its end).
- Between texts: JSON whitespace only (space, tab, CR, LF), any amount or none.
  `{}[1]"a"` is three texts. Two numbers or literals need whitespace:
  `12` is one number, `1-2` and `truefalse` are errors. A comma, a BOM or a
  record separator between texts is a syntax error.
- Each element is what `decode` gives for that text on the same backend.
- `:max-depth`, `:max-number-length`, `:max-string-length` and
  `:duplicate-keys` default and apply as in `decode`, per text.
- A malformed text or trailing garbage signals `json-syntax-error`; position,
  line and column count in the whole source, `eof-p` is true when the source
  ends inside a text. No `close-document` restart, no `:partial`.

## License

MIT — see [LICENSE](LICENSE).
