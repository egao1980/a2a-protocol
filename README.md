# a2a-protocol

CLOS Agent2Agent protocol for cl-stack (A2A **1.0**).

JSON-RPC methods are **PascalCase** (`SendMessage`, `GetTask`, …). Dispatch also accepts slash aliases (`message/send`, `tasks/get`, …).

```lisp
(asdf:load-system "a2a-protocol")

(let ((agent (a2a-protocol:make-a2a-agent :name "echo")))
  (a2a-protocol:send-message
   agent (a2a-protocol:make-a2a-message :text "hi")))
```

Card well-known path is `/.well-known/agent-card.json` (alias `agent.json`). Bindings live in `a2a-backend-*`.

Callers and tasks (0.3.0):

- A binding passes the authenticated caller: `(dispatch-a2a-method agent method params :principal who)` (or binds `*a2a-principal*`). A local `a2a-agent` shows a task only to the principal that created it; any other caller gets task-not-found (GetTask, ListTasks, CancelTask, SubscribeToTask, SendMessage into the task). `GetExtendedAgentCard` needs a non-NIL principal.
- The task store is locked and capped (`:max-tasks`, default 10 000): when full, the oldest terminal task is dropped; with none, a new task is refused.
- `:task-ttl` (0.4.0; seconds, default NIL = keep): a terminal task is dropped once it has been terminal that long, on the next access or insert. The clock starts when the task's state goes terminal (0.5.1), read or not.
- `serve-a2a` (0.5.0) runs each call as `rpc-protocol:*rpc-principal*`, which the serving transport binds from its own `:authenticate` (rpc-protocol 0.3.0, [#10](https://github.com/egao1980/rpc-protocol/issues/10)); its other options go to `rpc-serve` and the transport. `NIL` = anonymous: an unauthenticated caller sees only anonymous tasks. `*a2a-principal*` bound around an in-process call no longer reaches `serve-a2a`; bind `rpc-protocol:*rpc-principal*` instead.

  ```lisp
  (a2a-protocol:serve-a2a agent
    :transport (rpc-backend-http:make-http-rpc-transport)
    :port 8080
    :authenticate (lambda (env) (my-token-owner env)))   ; env → principal or NIL
  ```
- `returnImmediately` / `:blocking nil` runs the handler in the background (`:executor`, a function of one thunk; default a new thread, at most `:max-running` 32 at once). Poll `GetTask` for the result; a handler error leaves the task failed.
- A handler's error (0.6.0): the task goes failed and its status message carries the condition's text, in blocking, streaming and background mode. A blocking or streaming caller still gets the error; in the background it is reported with `warn`. `use-value` around the handler supplies a result in its place. An `a2a-error` from the handler is its answer to the caller and leaves the task alone (in the background it fails the task too).

Restarts and retry (0.6.0):

- Every operation offers `use-value`. `a2a-protocol:retry` is offered only where `(a2a-backend-retryable-p backend)` is true: a transport adapter, not the in-memory `a2a-agent`, where a second call would run the handler again.
- `with-auto-retry` follows `*a2a-retry-policy*`: three attempts, no delay, transport errors only (`a2a-transport-error`; a backend adds `a2a-retryable-p` methods for its transport's conditions). Then the last error reaches the caller.

  ```lisp
  (let ((a2a-protocol:*a2a-retry-policy*
          (a2a-protocol:make-a2a-retry-policy
           :max-attempts 5
           :delay (lambda (attempt) (* 0.2 (expt 2 (1- attempt))))   ; or a number of seconds
           :retryable-p #'a2a-protocol:a2a-retryable-p)))
    (a2a-protocol:with-auto-retry
      (a2a-protocol:get-task backend id)))
  ```
- The interactive `use-value` reads with `*read-eval*` off.
- Agent cards carry `securitySchemes` / `security` (`:security-schemes`, `:security`).
- Role and task-state strings from the wire are matched by name, never interned.

Own part classes (0.8.0):

- Parts are `stack-schema:defschema` classes. Subclass them with `defschema`: `defclass` signals `INVALID-SUPERCLASS` (a schema class cannot have a `standard-class` subclass).
- The inherited `encode-part` writes the new slots too; add an `encode-part` method for another wire shape. `decode-part` still returns the built-in classes.

  ```lisp
  (stack-schema:defschema my-part (a2a-protocol:a2a-text-part)
    (lang string :optional t :accessor my-part-lang))

  (a2a-protocol:encode-part (make-instance 'my-part :text "hi" :lang "en"))
  ;; => {"text": "hi", "lang": "en"}
  ```

Part of [cl-stack](https://github.com/egao1980/cl-stack) agent-wire ([brief](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/a2a.md)). Tracks [#186](https://github.com/egao1980/cl-stack/issues/186).

CI: canned [`cl-repository`](https://github.com/egao1980/cl-repository) (`test-system.yml` / `setup-client` + `ci`). Deps from `ghcr.io/egao1980/cl-systems`.

## Changes

- 0.8.2 (#39):
  - depends on `schema-protocol` 0.7.0: `dump-field` methods and `(:nil-is-absent t)` replace the list-to-vector pass, the `:dump nil` / `:compute` pairs and the closer-mop hook; the wire is unchanged
  - no `closer-mop` dependency
  - an `agent-card` made without interfaces gets one at its root url (or localhost) at `make-instance`
- 0.8.1:
  - README and `a2a-part` docstring: own part classes are `defschema` subclasses (#41)
  - tests use exports only (#38)
- 0.8.0 (#24):
  - wire types are `stack-schema:defschema` classes; `encode-*` / `decode-*` are `dump` / `parse` over them; the wire is unchanged
  - parts are three classes: `a2a-text-part`, `a2a-file-part`, `a2a-data-part` (all `a2a-part`); `encode-part` is a generic function, `decode-part` is exported
  - a part has exactly one of `text`, `raw`, `url`, `data`, else -32602; a data part's `false` / `null` round-trips
  - a field of the wrong type in a decoded object answers -32602 (the schema error is the `:cause`)
  - one table for A2A errors and one for method spellings
  - depends on `schema-protocol` 0.3.6
- 0.7.0:
  - a handler's message result completes its task in blocking and streaming sends too (#27)
  - a terminal state is final: a cancel during a running handler stays canceled; the handler works on a copy of the task (#29)
  - wrong-typed params (`pageSize`, `historyLength`, `statusTimestampAfter`, `pageToken`, `id`, non-object params) answer -32602 (#30)
  - `GetTask` over the wire calls the `get-task` generic function (#31)
  - status timestamps are RFC 3339 with fractions (datetime-protocol); `ListTasks` orders by status change, `statusTimestampAfter` compares instants (#35)
  - `:task-ttl` no longer scans the whole store on each lookup (#19)
  - a wrong `contextId` is invalid-params whatever the task's state (#25)
- 0.6.0 (#23): no `retry` restart around the local agent (it ran the handler twice); `with-auto-retry` is bounded by `*a2a-retry-policy*` and no longer retries an agent's answer such as task-not-found; a handler's error is kept on the failed task; `*read-eval*` is off in the interactive `use-value`; the eight operations are documented and come from one `define-a2a-operation`. The restart wrapper is now on `a2a-backend`, not on every object: a backend must subclass it to get the restarts.

- 0.5.1: `:task-ttl` counts from the terminal transition, not from the store's first look; a task completed in the background and never read expires on time (#18).
- 0.5.0: `serve-a2a` takes the caller from `rpc-protocol:*rpc-principal*` and passes its options to `rpc-serve` (#15). Needs rpc-protocol 0.3.0.

## License

MIT
