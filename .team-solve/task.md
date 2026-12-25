---
system: a2a-protocol
test-system: a2a-protocol/tests
---

# a2a-protocol#24: one field table per wire type, parts as three classes, one error table, method table

Issue: https://github.com/egao1980/a2a-protocol/issues/24. Contract: `tests/wire-test.lisp` (failing) plus every existing test in `tests/` (green now, must stay green).

## Slice

1. Wire types are declared once with `stack-schema:defschema` (schema-protocol): `a2a-message`, `a2a-artifact`, `a2a-task`, `task-status`, `agent-card`, `agent-skill`, `agent-interface`, and the three part classes. Each slot states its wire name (`:key-style :camel` or an explicit key), its legacy `:aliases`, and whether it is omitted when absent. The 22 hand-written `encode-*` / `decode-*` functions in `src/json.lisp` become thin calls over those schemas (or one generic `encode-wire` / `decode-wire`); the exported `encode-*` / `decode-*` names stay and keep their signatures.
2. Parts are three exported classes, `a2a-text-part`, `a2a-file-part` (`raw` or `url`, plus `filename`), `a2a-data-part`, all subclasses of `a2a-part`. `make-text-part`, `make-file-part`, `make-data-part` keep their keyword API and return them. The existing `a2a-part-*` readers keep working on the class that has the slot.
3. `encode-part` is an exported generic function with one method per part class; `decode-part` is exported and picks the class by which key is present.
4. One error table: one form per A2A error (e.g. an internal `define-a2a-error`) emits the code constant, the condition class and both mappings; `*a2a-error-code-reasons*`, the `case` in `a2a-reason-class` and the nine `defconstant`s are no longer written by hand.
5. Method table: one table from every accepted method spelling to its handler; `%canonical-method` and the `ecase` in `dispatch-a2a-method` go.

## Locked decisions

- Mechanism: `stack-schema:defschema` (schema-protocol 0.3.6+). No local field-table macro: the stack owns serdes. A gap in schema-protocol is fixed in schema-protocol (own issue, PR, release, pin bump), not worked around here.
- The wire stays byte-for-byte compatible: `wire-is-unchanged` holds the 0.7.0 output of a full message, task and card.
- JSON `false` is Lisp `NIL`, JSON `null` is `:null` (json-protocol and schema-protocol agree). A data part's value may be either and round-trips.
- A part has exactly one of `text`, `raw`, `url`, `data` (A2A 1.0 oneof). None, or more than one, is an `a2a-error` with code `rpc-protocol:+invalid-params+` (-32602).
- Legacy inputs keep decoding: `message_id`, `context_id`, `task_id`, `reference_task_ids`, `mimeType`, `"kind":"text"`, role `"user"`.
- `define-a2a-error` and the method table are internal; their behaviour is checked through `a2a-code-reason`, `a2a-reason-code`, `signal-a2a-error` and `dispatch-a2a-method`.
- Out of scope: an `a2a-task-store` class (follow-up), #32 (a2a-error as `rpc-error`), #33 (stream event classes).
- Version: 0.8.0 (new exports). `schema-protocol` becomes a dependency of `a2a-protocol` itself (it is already one of the test system). README: a Changes line. Dependents `a2a-backend-jsonrpc`, `-httpjson`, `-grpc`, `a2a-parity`: check for `a2a-part` slot use and fix them in the same work.

## Checked in the live image (contract author, 2026-12-25)

- Before any change: 34 of 160 tests fail, all in `tests/wire-test.lisp` (part classes, decode class, data `false`, oneof, generic `encode-part`, schema classes). The guards `wire-is-unchanged`, `legacy-aliases-still-decode`, `error-table-maps-code-reason-class`, `every-method-spelling-dispatches` pass on 0.7.0 and must keep passing.
- Reachable with schema-protocol 0.3.6: a `defschema` part with `(:key-style :camel)`, `(:extra :ignore)`, `:aliases ("mimeType")` and `:optional t` parses `{"text":"hi","mimeType":"text/plain","kind":"text"}` and dumps `{"mediaType":"text/plain","text":"hi"}`; a `(data t)` slot round-trips `false` → `NIL` → `false` and `null` → `:null` → `null`.
