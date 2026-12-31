# schema-protocol-json

JSON Schema for [`schema-protocol`](https://github.com/egao1980/schema-protocol): the **json** format implementor, and a full JSON Schema **validator** for drafts 2020-12, 2019-09, draft-07, draft-06 and draft-04.

| System | Role | OCI |
|--------|------|-----|
| `schema-protocol-json` (`stack-schema-json`) | Validator + emit + load + compile → CLOS schema-class | **0.9.2** |
| `schema-protocol-json/formats` | Built-in `format` checkers on stack libraries | same package |
| `schema-protocol-json/http` | Opt-in `http-resolver` for remote `$ref` (http-protocol) | same package |

`schema-protocol` owns models / validate / dump. This package owns **JSON Schema documents**: it emits them from `defschema` classes, compiles them back to classes, and validates JSON values against them.

## Validate

```lisp
(asdf:load-system "schema-protocol-json")

(let ((v (stack-schema-json:compile-validator
          (json-protocol:decode "{\"type\":\"object\",\"required\":[\"name\"],
                                  \"properties\":{\"name\":{\"type\":\"string\"}},
                                  \"unevaluatedProperties\":false}"))))
  (stack-schema-json:valid-instance-p v (json-protocol:decode "{\"name\":\"Ada\"}"))  ; => T
  (stack-schema-json:evaluate-instance v (json-protocol:decode "{\"x\":1}") :output :basic)
  ;; => NIL, {"valid":false,"errors":[{"keywordLocation":"/required", …}]}
  (stack-schema-json:validate-instance v (json-protocol:decode "{}")))  ; signals json-schema-validation-error
```

- **Compile once, validate many.** `compile-validator` resolves every `$ref`, compiles regexes and builds closures; the validator is read-only afterwards and safe to share between threads.
- **Values** are json-protocol trees: objects = `equal` hash-tables, arrays = vectors, `null` = `:null`, `false`/`true` = `nil`/`t`. Plists and alists are converted; any other non-empty list is an array (0.6.0). A keyword value of the wrong JSON type (`"required": "name"`) signals `json-schema-invalid-schema`.
- **Dialect** comes from `$schema`; `:draft` (or `*default-draft*`, `:2020-12`) applies when there is none. Embedded resources and referenced documents keep their own `$schema`, so a 2020-12 schema can `$ref` a draft-07 one.
- **Output** (`evaluate-instance … :output`): `:flag`, `:basic` (flat list) and `:detailed` (nested), with `keywordLocation`, `absoluteKeywordLocation` and `instanceLocation`, as JSON-ready hash-tables. `validate-instance` puts the leaf errors in `schema-validation-error-issues` and the basic output in `json-schema-validation-error-output`.
- **Full semantics:** annotation collection for `unevaluatedProperties` / `unevaluatedItems`, dynamic scope for `$dynamicRef` / `$recursiveRef`, `$id` / `$anchor` / `$dynamicAnchor` / draft-04 `id` resolution, bundled (compound) schemas, `$vocabulary` from custom meta-schemas.

### References, registry, resolver

The official meta-schemas of all five drafts ship in `metaschemas/` and resolve offline. Other documents go in a registry; anything else is asked of the resolver.

```lisp
(stack-schema-json:register-schema "https://example.com/address.json" address-schema)
(stack-schema-json:compile-validator schema :registry my-registry
                                            :resolver (lambda (uri) (fetch-it uri)))
```

`*schema-resolver*` defaults to `offline-resolver`, which fetches nothing. A resolver is a function or a `schema-resolver` with a `resolve-schema-uri` method returning a JSON tree or `NIL`.

Remote documents over HTTP(S) are opt-in: load `schema-protocol-json/http` and pass the resolver. It uses `http-protocol` with your `*http-backend*` (for example `http-backend-async`), caches per resolver, and can be limited to hosts and a size. Redirects are followed by the resolver, one hop at a time, each checked against `:allowed-hosts` (`:max-redirects`, 5). The body is read under `:max-bytes`; `:timeout` (30 s) goes to every request. With no allow-list, IP literals that are not global addresses are refused unless `:allow-private-addresses t`: loopback, private, link-local, unspecified, multicast, the special-purpose ranges (0/8, 100.64/10, 240/4, IPv4-compatible, Teredo, …), NAT64 and 6to4 around such an IPv4 address, zoned IPv6 (`[fe80::1%25en0]`), and hosts that end in a number but are not a canonical IPv4 literal (`127.1`, `2130706433`, `0x7f.0.0.1`, `0177.0.0.1`), which resolvers read as addresses (0.6.1). Host names are not resolved, so use `:allowed-hosts` for schemas you did not write.

```lisp
(asdf:load-system "schema-protocol-json/http")
(stack-schema-json:compile-validator schema
  :resolver (stack-schema-json:make-http-resolver :allowed-hosts '("schemas.example.com")
                                                  :max-bytes (* 1024 1024)))
```

### Unicode backend

Since 0.9.0 this library depends on `unicode-protocol` only and loads no Unicode backend ([#54](https://github.com/egao1980/schema-protocol-json/issues/54)). Your application chooses one in its own `:depends-on`: [`cl-stack-unicode`](https://github.com/egao1980/cl-stack-unicode) picks the best one for the Lisp (ICU, then the implementation's tables, then cl-unicode), or name a `unicode-backend-*` system.

```lisp
(defsystem "my-app"
  :depends-on ("schema-protocol-json" "cl-stack-unicode"))
```

Only these need one. Without it they signal `json-schema-unicode-unavailable`, because either answer could be wrong; everything else works the same.

| What | Signalled when |
|------|----------------|
| `\p{…}` / `\P{…}` in `pattern`, `patternProperties` | the schema is compiled (`compile-validator`, `compile-schema`) |
| asserted `hostname` with an `xn--` label; asserted `idn-hostname` with an `xn--` label or a non-ASCII character | the value is validated |
| asserted `regex` on a pattern with `\p{Script=…}` | the value is validated |

`use-value` supplies the answer: a predicate of a character for `\p{…}`, true or false for a format. A `*regex-property-resolver*` of your own needs no backend.

### Untrusted schemas and instances

Errors are conditions with restarts:

| Condition | When | Restarts |
|-----------|------|----------|
| `json-schema-ref-error` | `$ref` / `$schema` target not found | `use-value` (a schema), `register-schema` (a document for the URI, then retry) |
| `json-schema-unknown-dialect` | `$schema` is neither standard nor registered | `use-value` (a draft keyword) |
| `json-schema-unknown-vocabulary` | a meta-schema requires an unknown vocabulary | `continue` |
| `json-schema-invalid-schema` / `json-schema-regex-error` | bad keyword value / pattern | — |
| `json-schema-unicode-unavailable` | a pattern or format needs Unicode data and no backend is loaded (above) | `use-value` |
| `json-schema-limit-error` | evaluation nested deeper than `:max-depth` (`*max-evaluation-depth*`, 512); a pattern that backtracks past `*max-regex-steps*` (limit `:regex-steps`); a repeated group whose recursion runs out of stack on a long string (limit `:regex-stack`, 0.6.1); a remote body over `:max-bytes` | — |
| `json-schema-class-clash` | `compile-schema` would redefine a class another schema made under the same name | `continue` (redefine) |
| `json-schema-ref-cycle` | a `$ref` chain applies the same schema to the same value again | — |

### Regular expressions

Patterns are ECMA-262 (`u` flag). They run on cl-ppcre after a translation step: `\d` `\w` `\s` `\b` use the ECMA sets (`\d` is ASCII only, `\s` includes the Unicode spaces), `.` stops at line terminators, `$` means end of input (no "before a final newline"), `\uXXXX` / `\u{…}` / surrogate pairs become the code point, `\cX` / `\0` / `\v` become control characters, and `\p{…}` / `\P{…}` (General_Category and Script) are answered by `unicode-protocol` (an unknown script name is a pattern error). They need a [Unicode backend](#unicode-backend), which your application loads. Inside brackets `\D` `\W` `\S` are the ECMA complements too. Repeated groups that can backtrack count steps: past `*max-regex-steps*` (1,000,000, plus 64 per character; `nil` turns it off) the match signals `json-schema-limit-error`. cl-ppcre recurses once per iteration of a group that is not a single character (`^(ab|c)*$`), so a long enough string runs the stack out: the match signals `json-schema-limit-error` with limit `:regex-stack` instead of a storage condition. Not covered: ECMA-only syntax cl-ppcre rejects (for example a lone `{`), and Perl-only syntax cl-ppcre accepts where ECMA would refuse.

### format

`format` is an annotation by default (2019-09 and 2020-12 semantics). `:format-assertion t`, or the 2020-12 format-assertion vocabulary in a custom meta-schema, makes it an assertion through `*format-checkers*` (`register-format-checker`). Load `schema-protocol-json/formats` for the built-in checkers; each goes through the stack library that owns the syntax:

| format | Library | Known gaps (issues) |
|--------|---------|---------------------|
| `date-time` `date` `time` | datetime-protocol | strict RFC 3339; `date-time` also takes RFC 9557 suffixes (`[Europe/London]`, `[u-ca=chinese]`), an unknown zone name is still valid syntax (0.5.2) |
| `duration` | datetime-protocol | RFC 3339 Appendix A grammar (0.5.2) |
| `ipv4` `ipv6` | ip-protocol | non-ASCII digits, IPv4-tail IPv6 ([ip-protocol#5](https://github.com/egao1980/ip-protocol/issues/5)) |
| `hostname` `idn-hostname` | cl-stack-idna | UTS #46 with CONTEXTO; `hostname` allows RFC 1123 `ab--cd`; trailing full stops rejected (0.5.3); labels are letters, digits and hyphens only, 1–63 long, 253 in all (0.6.0). Left: IDNA2008-only rejections ([cl-stack-idna#7](https://github.com/egao1980/cl-stack-idna/issues/7)) |
| `email` `idn-email` | mail-protocol | domain literals, label hyphens ([mail-protocol#25](https://github.com/egao1980/mail-protocol/issues/25)) |
| `uri` `uri-reference` `iri` `iri-reference` | quri | lenient parse ([cl-stack#672](https://github.com/egao1980/cl-stack/issues/672)) |
| `uri-template` | — | no RFC 6570 parser in the stack (cl-stack#672) |
| `json-pointer` `relative-json-pointer` | json-patch | — |
| `regex` | this package (ECMA-262 → cl-ppcre) | — |
| `uuid` | 8-4-4-4-12 hex shape | — |

## Compliance: JSON-Schema-Test-Suite

`tests/suite/` vendors [JSON-Schema-Test-Suite](https://github.com/json-schema-org/JSON-Schema-Test-Suite) at `e2a68a15` (2026-11-16, see `tests/suite/PIN`). `(asdf:test-system "schema-protocol-json")` runs every compatible case per draft and prints per-file counts; required tests must all pass.

| Draft | Required | `optional/` | format-assertion cases, with `/formats` |
|-------|----------|-------------|-----------------------------------|
| 2020-12 | **1319 / 1319** | 192 / 206 | 683 / 763 |
| 2019-09 | **1292 / 1292** | 173 / 187 | 679 / 751 |
| draft-07 | **972 / 972** | 134 / 152 | 611 / 683 |
| draft-06 | **878 / 878** | 103 / 112 | 293 / 340 |
| draft-04 | **672 / 672** | 100 / 107 | 223 / 239 |

Measured with `cl-stack-unicode` loaded. Without a Unicode backend 9 required 2020-12 tests (`pattern.json`, `patternProperties.json`: `\p{Letter}`) and 108 optional ones (`ecmascript-regex`, `format-hostname`, `format-idn-hostname`) signal `json-schema-unicode-unavailable`; no result is different otherwise.

Skipped: none. Optional gaps:

- `optional/bignum.json` (high-precision decimals): json-protocol decodes decimals as double floats, so `972783798187987123879878123.188781371` and `…369` are the same number.
- `optional/content.json` (draft-07): `contentEncoding` / `contentMediaType` are annotations here.
- format-assertion cases and `optional/format-*.json`: the gaps in the table above.

## Node cross-check

`tests/node/` runs the same suite through [@hyperjump/json-schema](https://github.com/hyperjump-io/json-schema) 1.18.1 and [ajv](https://ajv.js.org/) 8.20.0 (pinned in `package-lock.json`, installed locally with `npm ci`; nothing global). CI runs it on ubuntu (`node-check` job, Node 26).

```sh
cd tests/node && npm ci && node check.mjs     # --update rewrites gold-hyperjump.json
```

- Our results come from `tests/node/fixtures/results/*.json`, written by `(schema-protocol-json/tests::write-node-fixtures)`. A Rove test fails when they are stale.
- Every difference from hyperjump is listed with a note in `tests/node/gold-hyperjump.json`. A new or vanished difference fails the check.
- Schemas emitted by `emit` (`fixtures/emitted/`, five drafts) must pass hyperjump's and ajv's meta-schema checks and compile in ajv.
- `fixtures/openapi/*.json` must be valid OpenAPI 3.1 (hyperjump `openapi-3-1`, schema-base).

Required + `optional/` tests (format-assertion cases left out), counted against the suite's expected result:

| Draft | Tests | schema-protocol-json | @hyperjump/json-schema | ajv | ours = hyperjump |
|---|---|---|---|---|---|
| 2020-12 | 1495 | 1486 | 1459 | 1413 | 1468 |
| 2019-09 | 1453 | 1444 | 1417 | 1405 | 1426 |
| draft-07 | 1098 | 1085 | 1068 | 1065 | 1081 |
| draft-06 | 990 | 981 | 964 | 965 | 973 |
| draft-04 | 779 | 772 | 756 | 758 | 763 |

In all 104 differences our result is the suite's expected one. They come from:

- `file:` `$id`s, which hyperjump refuses to register by design.
- draft-04 … 07 `$ref` next to `$id`: hyperjump applies the sibling `$id`.
- `optional/bignum.json`: hyperjump compares JS doubles. Our remaining `bignum` misses are high-precision decimals (json-protocol decodes doubles), and hyperjump misses them too.
- `optional/non-schemas.json`: hyperjump indexes `$id` / `$anchor` inside `enum` and unknown keywords.
- `optional/dependencies-compatibility.json` (2019-09, 2020-12) and `optional/zero-terminated-floats.json` (draft-04).

### Benchmark

Compile once, validate 200 000 times, alternating a valid and an invalid instance of the emitted `node-user` schema (2020-12). Apple M-series laptop; numbers only, not a gate.

| Validator | Per validation |
|---|---|
| ajv 8.20.0 (generated JS code) | 0.06 µs |
| schema-protocol-json 0.5.0, SBCL 2.6.11 (closure graph) | 0.46 µs |
| @hyperjump/json-schema 1.18.1 (interpreter) | 1.06 µs |

`node bench.mjs` in `tests/node`; Lisp side: `(schema-protocol-json/tests::bench-validate)`.

## Emit / compile (CLOS)

```lisp
(stack-schema-json:emit 'user)
(stack-schema:emit-schema 'user :format :json)
(stack-schema:json-schema 'user)   ; same

(let ((class (stack-schema:parse-schema
              '(:type "object"
                :required #("name")
                :additional-properties nil
                :properties (:name (:type "string")))
              :format :json)))
  (stack-schema:parse class '(:name "Ada")))
```

Emit defaults to Draft-07; `:draft` picks the dialect (`:draft-04` … `:2020-12`). Shared classes go to `definitions` up to draft-07 and to `$defs` after, each under its downcased name. When two classes have the same one (two packages, or a difference in case only), the first keeps it and the next is `package.name`, then `package.name-2` (0.8.0). Constant slot defaults emit `default`. Emitted schemas are checked against the official meta-schema of each draft in the tests. Tagged schemas emit OpenAPI `oneOf` + `discriminator`; compile rebuilds `:tag` + subclasses.

Compile (0.4.0):

- The source is a table, a plist or alist, or a string of JSON text (0.9.1). Anything that is no schema signals `json-schema-error`.
- local `$ref` (`#/$defs/…`, `#/definitions/…`) become nested classes when the definition describes objects. A reference to any other definition (an integer, an array, an enum, `["object","null"]`, …) gives the slot the type and options of that definition, as if written inline, and the validator checks it (0.8.5). A definition, or the root, that is only a `$ref` is the class of its target: `(find-class 'alias)` and `(find-class 'target)` are the same class.
- Class names come from `title`, definition keys and property names, in `*generated-package*` unless you pass `:package`. A name another schema already compiled to a different definition signals `json-schema-class-clash` (0.6.0); compiling the same schema again, or one with the same root `$id`, redefines quietly. A name that would be a symbol of `COMMON-LISP` (a property `log` or `list` with a `:package` that uses `CL`) signals `json-schema-error`: pass a package that does not use it; the restart `continue` shadows the symbol in the package (0.9.1).
- `pattern` becomes a `:pattern` predicate using the ECMA-262 translation; emit writes the source back.
- Keywords a schema-class cannot express (`oneOf` without a discriminator, `not`, `allOf`, `if`/`then`/`else`, `multipleOf`, `uniqueItems`, `patternProperties`, schema-valued `additionalProperties`, tuple `items`, …) are checked by the validator. `parse` runs it from a `validate-object :after` method on the dumped object and signals `json-schema-validation-error` (a `schema-validation-error`). So `oneOf` means exactly one, even though the slot type is `(or …)`. A class made from a `$defs` / `definitions` entry, or from an inline object, is checked by the validator of its own schema, parsed directly or as a slot value (0.8.4). The validator also checks string, number and length keywords inside `items` and `anyOf`, the `anyOf` of a class itself, and an `anyOf` beside `type`, `properties`, `required` or `items` (0.8.6). The keywords beside `oneOf` + `discriminator` are checked for a value parsed as the union (directly, as a slot value or array item, or `validate` of an instance), not for a variant parsed on its own (0.8.7, `validate-object-as` of schema-protocol 0.10.0). That includes `properties` and `required`: their slots are on the class of the union and inherited, so an accessor works for every variant, but a variant parsed on its own takes any value there, or none (0.9.1). A keyword is left to a slot or class only where that one checks it; without a fitting `type`, `properties`, `required`, `items`, `additionalProperties: false`, lengths, bounds and `pattern` go to the validator, and so do a `required` name without an entry in `properties`, `$dynamicRef`, and `const` / `enum` with a number, an array or an object, beside a `type` that excludes a value, or of a class (0.9.2). Strings in `const` / `enum` match exactly.
- `emit` of a compiled class writes those keywords back (0.5.1): a property the slot type cannot express is copied from the source schema, and so are class-level keywords (`allOf`, `not`, `patternProperties`, …). Local `$ref`s in the copy point at the emitted `$defs` / `definitions`. The emitted schema accepts the same documents as the source. Copied keywords keep the source draft's spelling: emit to another draft does not translate them (e.g. tuple `items` vs `prefixItems`).

Bounds (0.7.2): `(n (integer 1 20))` emits `minimum` / `maximum`, and `(integer (0) 5)` `exclusiveMinimum` (a flag beside `minimum` in draft-04). With `:minimum` / `:maximum` on the slot, the tighter bound of the two is written. A ratio becomes a double.

Arrays (0.1.4): a sequence slot's `:min-length` / `:max-length` emit `minItems` / `maxItems` on the array only, as `schema-protocol` 0.2.3 checks them on the container. `items` keeps format and range, not the length.

Known differences from the validator: an `integer` slot refuses `1.0`; `false` given for a class is read as `{}` (NIL is the empty plist); a definition with object keywords and no `type` is a class, so a reference to it refuses other values; a slot's `default` counts as present for `maxProperties` and the like.

## Prior art

| Source | Take | Leave |
|--------|------|-------|
| **schema-protocol** | CLOS classes are the model | JSON Schema as authoring language |
| **JSON Schema 2020-12 … draft-04** | Every keyword, output formats, `$vocabulary` | Hyper-schema |
| **JSON-Schema-Test-Suite** | Compliance gate | — |
| **python-jsonschema / referencing** | `$recursiveRef` dynamic-scope walk | — |
| **ajv, @hyperjump/json-schema** | Reference results (Node cross-check) | Code generation |
| **fisxoj/json-schema** | — | Draft-04-era validator; this package validates now |
| **Pydantic** | `model_json_schema` checklist | Import-as-Python-class DX |

## License

MIT — see [LICENSE](LICENSE). `tests/suite/` is the JSON-Schema-Test-Suite (MIT, `tests/suite/LICENSE`). `metaschemas/` are the official JSON Schema meta-schemas.
