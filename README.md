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
- `:task-ttl` (0.4.0; seconds, default NIL = keep): a terminal task is dropped once it has been terminal that long, on the next access or insert.
- `serve-a2a` passes no principal yet: `rpc-serve` gives the handler no request identity (design: [rpc-protocol#10](https://github.com/egao1980/rpc-protocol/issues/10)). Bindings that know the caller call `dispatch-a2a-method` with `:principal`.
- `returnImmediately` / `:blocking nil` runs the handler in the background (`:executor`, a function of one thunk; default a new thread, at most `:max-running` 32 at once). Poll `GetTask` for the result; a handler error leaves the task failed.
- Agent cards carry `securitySchemes` / `security` (`:security-schemes`, `:security`).
- Role and task-state strings from the wire are matched by name, never interned.

Part of [cl-stack](https://github.com/egao1980/cl-stack) agent-wire ([brief](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/a2a.md)). Tracks [#186](https://github.com/egao1980/cl-stack/issues/186).

CI: canned [`cl-repository`](https://github.com/egao1980/cl-repository) (`test-system.yml` / `setup-client` + `ci`). Deps from `ghcr.io/egao1980/cl-systems`.

## License

MIT
