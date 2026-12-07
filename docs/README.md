# Local chat demo

From the repository root, run the demo with a running, trusted OpenAI-compatible server that supports tool calls:

```sh
nix develop
# Replace the endpoint and model name with those of your local server.
dune exec demo/server.exe -- http://127.0.0.1:8000/v1/chat/completions MODEL_NAME
```

Open <http://127.0.0.1:8088/>. Try integer addition or ask the model to read `PLAN.org`. The browser sends only the message; the server configures the model and grants `adder` and `read_file` access. Only `PLAN.org` in the repository root is on the read allowlist, and its contents are sent to the model if it requests that file. `read_file` requires Linux with `openat2` support.

This is a loopback-only development demo. It accepts Public messages only; each request starts a new conversation even though the browser keeps earlier replies visible. The graph shows a summary after the turn, not a live trace. Do not expose the demo server publicly.

The server creates `Core` once at startup and awaits `Agent.apply` in its HTTP event loop. It does not spawn a worker process. Model/tool failures return HTTP 502; turns have a 60-second timeout. File reads are still synchronous in the current core.

To run the command-line chat smoke example against the same model:

```sh
dune exec examples/chat_smoke.exe -- http://127.0.0.1:8000/v1/chat/completions MODEL_NAME
```

`dune runtest` includes a local HTTP model fixture that checks asynchronous tool execution, conversation history reuse, and error propagation without requiring a real model server.
