# Task<T>

> An experimental zero-trust orchestrator for multi-model workflows.

**Status: OCaml/Dune prototype.**

Task<T> treats model outputs as untrusted proposals, not as authority to act. The goal is to put a deterministic core between models and external I/O so it can answer two separate questions:

- **Data access:** May this model receive this data? Permission to read a file does not imply permission to send its contents to a model.
- **Action authorization:** May this agent perform this operation on this resource with these arguments?

The current direction is to enforce these policies at runtime boundaries. OCaml types help represent tasks, state, and classified data; they do not statically prove the security of an entire workflow. See [PLAN.org](PLAN.org) for the design and its limits.

## What's implemented

- **Tasks and agents:** `Task` provides synchronous, lazy computations. Running a task again recomputes its result. `Agent` wraps a stateful computation, and `Task.bind` can connect agents in sequence.
- **Model calls:** `Core` loads model and agent configuration from JSON and sends chat requests to OpenAI-compatible endpoints. On this path, `Public` data can go to any configured model, `Private` data only to models configured as `Local`, and `Secret` data to none. `Local` is a configuration label, not a sandbox.
- **Tool calls:** The core advertises only the tools allowed for the agent and checks model-requested tool names against that allowlist. `Convo` can wait for tool results and match them by call ID before continuing. The built-in `adder` can run on its own, but the core does not yet execute model-requested tools and feed the results back into the conversation.

The prototype does not yet provide general I/O mediation or execution isolation. The browser UI in [`docs/`](docs/) uses a mock API and is not connected to the OCaml core.

## Build and test

Use the Nix development shell defined in [`flake.nix`](flake.nix):

```sh
nix develop
dune build @all
dune runtest
```

The tests cover task evaluation, sequential agent composition and state updates, and the `adder` tool's schema, results, and argument validation. They do not require a model server.

[`examples/chat_smoke.ml`](examples/chat_smoke.ml) is a separate, text-only smoke example. It requires a reachable OpenAI-compatible model server matching the endpoint and model configured in that file. Once configured, run it from the development shell with `dune exec examples/chat_smoke.exe`.
