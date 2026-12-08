# Task<T>

An OCaml runtime that checks what each agent may read, send to a model, or execute. The browser demo lets you edit an agent graph, apply it, and try it in chat. No separate frontend build is needed.

## Run the demo

On Linux, install Nix with flakes enabled. From the repository root, as a non-root user:

```sh
nix develop
dune exec demo/server.exe
```

1. Open **http://127.0.0.1:8088/**. The editor starts with `main`, `writer`, and `tester` already connected.
2. Enter your **API key value only** in the model node. The default is Gemini's OpenAI-compatible endpoint with `gemini-3.5-flash-lite`. You can replace the URL and model name with a tool-capable OpenAI-compatible model on a public HTTPS endpoint. No API key environment variable is needed.
3. Select `main` as the chat agent and click **적용**. In the chat, send `Use adder to calculate 2 + 3.` and expand the `adder` result.

To try delegation, ask `main` to have `writer` create `files/check.py` with a simple assertion, then have `tester` run it. You can inspect the generated file in **파일 탐색기**. Sandboxed Python requires user namespaces and Bubblewrap on the host.

If port `8088` is already taken, run `TASKT_DEMO_PORT=8089 dune exec demo/server.exe` and open **http://127.0.0.1:8089/**.

## Build and test

Run these commands from the Nix development shell. They don't require an API key or a running model server.

```sh
dune build @all
dune runtest
dune exec test/security_test.exe -- --sandbox
```

The last command runs all 30 [security scenarios](test/SECURITY.md), including actual Bubblewrap isolation. A separate [trusted local-model smoke example](examples/chat_smoke.ml) can be run with `dune exec examples/chat_smoke.exe -- MODEL_ENDPOINT MODEL_NAME`.

## Deploy and understand the limits

- [Demo and Netlify deployment guide](docs/README.md) — static frontend publication, HTTPS proxy, and backend settings. A Netlify-only upload does not run the OCaml API.
- [Design notes](PLAN.org) — the runtime separates tool authorization from data disclosure. Agents have their own tool and file grants, and conflicting grades for the same normalized path are rejected within a Core configuration. These checks are enforced at runtime, not a static proof of whole-workflow security.

The demo is anonymous and binds to loopback by default. Restrict access at the deployment boundary when sharing it; it is not intended as a public multi-tenant service.
