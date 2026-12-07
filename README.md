# schema-protocol-json

JSON Schema for [`schema-protocol`](https://github.com/egao1980/schema-protocol): the **json** format implementor, and a full JSON Schema **validator** for drafts 2020-12, 2019-09, draft-07, draft-06 and draft-04.

| System | Role | OCI |
|--------|------|-----|
| `schema-protocol-json` (`stack-schema-json`) | Validator + emit + load + compile → CLOS schema-class | **0.4.0** |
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
- **Values** are json-protocol trees: objects = `equal` hash-tables, arrays = vectors, `null` = `:null`, `false`/`true` = `nil`/`t`. Plists and alists are converted.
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

Remote documents over HTTP(S) are opt-in: load `schema-protocol-json/http` and pass the resolver. It uses `http-protocol` with your `*http-backend*` (for example `http-backend-async`), caches per resolver, and can be limited to hosts and a size.

```lisp
(asdf:load-system "schema-protocol-json/http")
(stack-schema-json:compile-validator schema
  :resolver (stack-schema-json:make-http-resolver :allowed-hosts '("schemas.example.com")
                                                  :max-bytes (* 1024 1024)))
```

### Untrusted schemas and instances

Errors are conditions with restarts:

| Condition | When | Restarts |
|-----------|------|----------|
| `json-schema-ref-error` | `$ref` / `$schema` target not found | `use-value` (a schema), `register-schema` (a document for the URI, then retry) |
| `json-schema-unknown-dialect` | `$schema` is neither standard nor registered | `use-value` (a draft keyword) |
| `json-schema-unknown-vocabulary` | a meta-schema requires an unknown vocabulary | `continue` |
| `json-schema-invalid-schema` / `json-schema-regex-error` | bad keyword value / pattern | — |
| `json-schema-limit-error` | evaluation nested deeper than `:max-depth` (`*max-evaluation-depth*`, 512) | — |
| `json-schema-ref-cycle` | a `$ref` chain applies the same schema to the same value again | — |

### Regular expressions

Patterns are ECMA-262 (`u` flag). They run on cl-ppcre after a translation step: `\d` `\w` `\s` `\b` use the ECMA sets (`\d` is ASCII only, `\s` includes the Unicode spaces), `.` stops at line terminators, `$` means end of input (no "before a final newline"), `\uXXXX` / `\u{…}` / surrogate pairs become the code point, `\cX` / `\0` / `\v` become control characters, and `\p{…}` / `\P{…}` (General_Category and Script) are answered by `unicode-protocol`. Not covered: ECMA-only syntax cl-ppcre rejects (for example a lone `{`), and Perl-only syntax cl-ppcre accepts where ECMA would refuse.

### format

`format` is an annotation by default (2019-09 and 2020-12 semantics). `:format-assertion t`, or the 2020-12 format-assertion vocabulary in a custom meta-schema, makes it an assertion through `*format-checkers*` (`register-format-checker`). Load `schema-protocol-json/formats` for the built-in checkers; each goes through the stack library that owns the syntax:

| format | Library | Known gaps (issues) |
|--------|---------|---------------------|
| `date-time` `date` `time` | datetime-protocol | impossible dates, leap seconds, offset ranges, non-ASCII digits ([datetime-protocol#19](https://github.com/egao1980/datetime-protocol/issues/19)) |
| `duration` | — | no ISO 8601 duration parser yet: annotation only (datetime-protocol#19) |
| `ipv4` `ipv6` | ip-protocol | non-ASCII digits, IPv4-tail IPv6 ([ip-protocol#5](https://github.com/egao1980/ip-protocol/issues/5)) |
| `hostname` `idn-hostname` | cl-stack-idna | bidi / joiner rules, A-label and length checks ([cl-stack-idna#6](https://github.com/egao1980/cl-stack-idna/issues/6)) |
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
| 2020-12 | **1319 / 1319** | 186 / 206 | 558 / 763 |
| 2019-09 | **1292 / 1292** | 167 / 187 | 554 / 751 |
| draft-07 | **972 / 972** | 128 / 152 | 511 / 683 |
| draft-06 | **878 / 878** | 103 / 112 | 263 / 340 |
| draft-04 | **672 / 672** | 100 / 107 | 194 / 239 |

Skipped: none. Optional gaps:

- `optional/bignum.json` (high-precision decimals): json-protocol decodes decimals as double floats, so `972783798187987123879878123.188781371` and `…369` are the same number.
- `optional/content.json` (draft-07): `contentEncoding` / `contentMediaType` are annotations here.
- format-assertion cases and `optional/format-*.json`: the gaps in the table above.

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

Emit defaults to Draft-07; `:draft` picks the dialect (`:draft-04` … `:2020-12`). Shared classes go to `definitions` up to draft-07 and to `$defs` after. Constant slot defaults emit `default`. Emitted schemas are checked against the official meta-schema of each draft in the tests. Tagged schemas emit OpenAPI `oneOf` + `discriminator`; compile rebuilds `:tag` + subclasses.

Compile (0.4.0):

- local `$ref` (`#/$defs/…`, `#/definitions/…`) become nested classes.
- `pattern` becomes a `:pattern` predicate using the ECMA-262 translation; emit writes the source back.
- Keywords a schema-class cannot express (`oneOf` without a discriminator, `not`, `allOf`, `if`/`then`/`else`, `multipleOf`, `uniqueItems`, `patternProperties`, schema-valued `additionalProperties`, tuple `items`, …) are checked by the validator. `parse` runs it from a `validate-object :after` method on the dumped object and signals `json-schema-validation-error` (a `schema-validation-error`). So `oneOf` means exactly one, even though the slot type is `(or …)`.

Arrays (0.1.4): a sequence slot's `:min-length` / `:max-length` emit `minItems` / `maxItems` on the array only, as `schema-protocol` 0.2.3 checks them on the container. `items` keeps format and range, not the length.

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
