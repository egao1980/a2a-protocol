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
- Agent cards carry `securitySchemes` / `security` (`:security-schemes`, `:security`).
- Role and task-state strings from the wire are matched by name, never interned.

Part of [cl-stack](https://github.com/egao1980/cl-stack) agent-wire ([brief](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/a2a.md)). Tracks [#186](https://github.com/egao1980/cl-stack/issues/186).

CI: canned [`cl-repository`](https://github.com/egao1980/cl-repository) (`test-system.yml` / `setup-client` + `ci`). Deps from `ghcr.io/egao1980/cl-systems`.

## Changes

- 0.5.1: `:task-ttl` counts from the terminal transition, not from the store's first look; a task completed in the background and never read expires on time (#18).
- 0.5.0: `serve-a2a` takes the caller from `rpc-protocol:*rpc-principal*` and passes its options to `rpc-serve` (#15). Needs rpc-protocol 0.3.0.

## License

MIT
