# Presentation demo

From the repository root, start the demo without model arguments:

```sh
nix develop
dune exec demo/server.exe
```

Open <http://127.0.0.1:8088/>. The server starts without a Core. The editor opens with a draft where `main` can use `adder` and delegate to `tester` or `writer`. All three share the starter model node, prefilled with the Gemini OpenAI-compatible endpoint and `gemini-3.5-flash-lite`. Enter your Bearer API key on that node; you can also change the endpoint and model. Edit system prompts directly on the agent nodes.

1. Drag nodes from the catalog to configure the graph. Drag an output dot to an input dot of the same color: sage for models, rose for tools or agents, amber for directory settings. Another agent can be called as a tool, with its own prompt and permissions; delegation is one level deep.
2. Choose the entry agent and click **적용**. The server validates the draft JSON, creates a Core for this session, and opens the chat on the same page. It does not call the model until you send a message.
3. Try integer addition, ask the writer to read `welcome.txt`, or ask `main` to have `writer` create a small Python check at `files/check.py` and then have `tester` run it. The chat shows expandable Public tool results.

After applying, use **파일 탐색기** in the sidebar. Expand `files/` or `scripts/` in the tree, then select a file to preview its UTF-8 text (up to 64 KiB). The file viewer is read-only, uses your session workspace only, and does not send names or contents to the model. Use arrow keys to navigate and Enter to open files; expanded folders refresh after chat turns.

Edits affect the live session only after a successful apply. Reapplying starts a fresh conversation but keeps that session's files. **대화 초기화** resets the conversation without replacing the Core or workspace. There is no login: the session token is held only in page memory. A new tab or reload starts a new session on the next apply. Idle sessions expire after 30 minutes and their temporary directories are cleaned up. The server limits the number of active sessions and turns per session.

## Model endpoints and sharing

The demo uses each session's own model settings. Keys are masked and excluded from the graph JSON preview. They are kept in page and server-session memory, and are sent to the configured provider in the Authorization header, not in prompts. The server only accepts HTTPS endpoints on port 443 with a public IPv4 address. Literal IP addresses, URL credentials and queries, private networks, and redirects are not supported. Models are always classified as Cloud. Only enter a key for a provider you trust.

The HTTP backend binds to loopback. For remote participants, put it behind a trusted HTTPS reverse proxy that forwards the original `Host`, and start with the browser origin, for example:

```sh
TASKT_DEMO_ORIGIN=https://demo.example.org dune exec demo/server.exe
```

Use `TASKT_DEMO_PORT` to change the backend port. Do not expose this anonymous demo to the public Internet. Keep the backend behind outbound network controls appropriate for your environment, including blocking routes to internal services that use public IP ranges. File paths are relative to each session workspace; writes and listings can target only the provisioned `files/` directory. File tools require Linux with `openat2` support.

## Netlify submission

Connect this repository to Netlify with no build command and publish `docs/`, or drop `docs/` into Netlify Drop. `docs/_redirects` forwards `/apply`, `/turn`, `/reset`, `/files`, and `/file` to `https://demo.june0.com`.

On the Linux backend, serve `demo.june0.com` over HTTPS with a reverse proxy to `127.0.0.1:8088`. It must forward `Host: demo.june0.com` to the demo server. Set the frontend origin to your exact Netlify site URL, without a trailing slash:

```sh
nix develop
TASKT_DEMO_ORIGIN=https://demo.june0.com \
TASKT_DEMO_FRONTEND_ORIGIN=https://YOUR-SITE.netlify.app \
  dune exec demo/server.exe
```

The Origin check is not authentication. Limit access to the intended reviewers at the deployment boundary. Netlify proxy rewrites have a 26-second timeout per request; use a short turn for the live demo.

## Sandboxed `python_run`

The default graph separates writing from execution: `writer` can create `files/check.py`, which `tester` can execute. To instead run the starter `scripts/hello.py`, change the tester's execution directory to `scripts`, classify `scripts/hello.py` Public in its directory settings, and apply again.

To run a script created in `files/`, grant `files` for execution. The same agent cannot have overlapping write and execute permissions; you can write the script first, then reapply with the write permission removed and `files` selected for execution. To share its output with a Cloud model or see it in the Public chat, explicitly classify that script Public in `readable_paths`. Unlisted scripts default to Private.

Start the server as a non-root user from `nix develop`. Bubblewrap receives only a read-only snapshot of the requested `.py` file (up to 64 KiB) and the Nix runtime closure. The process has no workspace mount, writable filesystem, or host network access. Up to two sandboxed commands run at a time. If sandbox setup fails, the command does not run outside it. `python_test` is not enabled in the shared demo.
