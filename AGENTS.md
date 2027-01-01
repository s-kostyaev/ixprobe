# AGENTS.md

## Start here

- Read [DESIGN.md](DESIGN.md) before changing CLI commands, daemon protocol,
  session/profile lifecycle, CDP transport, error domains, or probe checks. It
  is the canonical architecture document.
- Read [skills/ixprobe/SKILL.md](skills/ixprobe/SKILL.md) when changing public
  commands, flags, output fields, or the `handoff`/`resume` workflow so the
  bundled skill stays synchronized.

## Build and test

```console
opam install . --deps-only --with-test
dune build @install
dune runtest
```

Run `dune build @install` and `dune runtest` before handing off changes. When a
system Chrome/Chromium binary is installed, also run `make live-test` after
touching CDP transport, probes, or browser lifecycle code.
Run `make lint-ast` to verify AST lint rules and rule tests.

## Git workflow

Commit and push completed stages on a feature branch. Never commit or push
directly to `main`; open a PR after local tests pass.

## Source map

- `lib/core/`: pure OCaml domain types, RFC 6455 WebSocket framing, SHA-1 and
  Base64, A11y tree compression (`e1..eN`), bounded envelopes, and error
  classification. No Async, sockets, or filesystem I/O.
- `lib/protocol/`: versioned JSON request/response protocol (`ixprobe.v1`)
  between the CLI client and per-session daemon.
- `lib/probes/`: browser-side JavaScript probes (`check.js`, `annotate.js`),
  embedded at build time via Dune.
- `lib/cdp/`: Async WebSocket CDP client, system Chrome/Chromium/Brave
  discovery and launch, and ring buffers for console/network events.
- `lib/daemon/`: per-session Unix-socket daemon, exclusive locks, idle
  watchdog, persistent/ephemeral profiles, `eN -> backendDOMNodeId` table, and
  `handoff`/`resume` browser transitions.
- `bin/`: public CLI (`ixprobe`).
- `skills/ixprobe/`: bundled agent skill installed to `share/ixprobe/skills/ixprobe`.
- `test/`: `ppx_expect` unit tests, offline `mock_cdp` WebSocket server, cram
  end-to-end tests (`test/*.t`), and live Chrome smoke harness (`test/live/`).

## Engineering constraints

- Use the Jane Street ecosystem (`Core`, `Core_unix`, `Async`, `Async_unix`,
  `ppx_jane`) plus `Yojson`; do not introduce Node, Python, or Playwright
  runtime dependencies.
- Keep `lib/core/` free of Async, clocks, processes, and filesystem calls.
- Keep every CLI response a bounded JSON envelope (`ok`/`result`/`error`/`next`)
  with explicit failure domains (`contract`, `environment`, `target`, `timeout`,
  `protocol`).
- Never emit raw base64 images to stdout; write screenshots to files and return
  paths, dimensions, and SHA-256 digests.
- Do not edit `ixprobe.opam`; Dune generates it from `dune-project`.
- Update [DESIGN.md](DESIGN.md) when an architectural decision changes.
