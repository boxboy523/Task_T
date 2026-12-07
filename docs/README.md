# Local chat demo

From the repository root, run the demo with a running, trusted OpenAI-compatible server that supports tool calls:

```sh
nix develop
mkdir -p demo-output
# Replace the endpoint and model name with those of your local server.
dune exec demo/server.exe -- http://127.0.0.1:8000/v1/chat/completions MODEL_NAME
```

Open <http://127.0.0.1:8088/>. Try integer addition, ask the model to read `PLAN.org`, or ask it to write a text file such as `demo-output/note.txt`. The browser sends the message and, after the first turn, a session ID. The server grants `adder`, `read_file`, and `write_file`. `PLAN.org` is the only readable file. Writes can create or replace files directly inside `demo-output/` and do not grant read access there. To add a line, ask the model to replace the file with the original text plus the new line. File tools require Linux with `openat2` support.

This is a loopback-only development demo and accepts Public messages only. The server keeps conversation history in memory per session, and the page keeps its session ID only in memory. A new tab, reload, or reset starts a new conversation. The server discards sessions after 30 minutes of inactivity on a subsequent turn request. The graph summarizes the current turn, not a live trace. Do not expose the demo server publicly.

The server creates `Core` once at startup and awaits `Agent.apply` in its HTTP event loop. It does not spawn a worker process. Model/tool failures return HTTP 502; turns have a 60-second timeout. File reads are still synchronous in the current core.

To run the command-line chat smoke example against the same model:

```sh
dune exec examples/chat_smoke.exe -- http://127.0.0.1:8000/v1/chat/completions MODEL_NAME
```

`dune runtest` includes a local HTTP model fixture that checks asynchronous tool execution, conversation history reuse, and error propagation without requiring a real model server.
