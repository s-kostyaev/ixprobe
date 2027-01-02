# ixprobe

`ixprobe` is a native OCaml CLI for frontend development and UI verification by
AI agents. It talks directly to system Chrome, Chromium, or Brave over the
Chrome DevTools Protocol (CDP) — no Node.js, no Python, no Playwright runtime,
and no bloated MCP tool schemas.

## Key features

- **Structure-first inspection:** `snapshot` compresses Chrome's native
  accessibility tree into short refs (`e1`, `e2`, …) mapped to `backendDOMNodeId`.
- **Compound action deltas:** `click`, `fill`, `press`, and `scroll` immediately
  report URL changes, new `console.error`/`pageerror` entries, and new failed
  network requests.
- **Deterministic UI sieve (`check`):** catches console/network failures,
  horizontal overflow, broken images, occluded buttons, and unlabeled controls
  in milliseconds before spending vision tokens.
- **Real DevTools CSS inspection (`inspect`):** returns box geometry, overflow,
  computed styles, and matched CSS rules.
- **File-based screenshots (`screenshot [--annotate]`):** writes PNG files and
  returns `{path, width, height, sha256}` (ready for `ellama`'s `read_file`
  with `mode: "image"`).
- **Persistent auth & user login handoff (`handoff` / `resume`):** persistent
  per-session Chrome profiles by default, `--ephemeral` for clean-slate tests,
  `--cdp` to attach to an existing Chrome, and `ixprobe handoff` to pop up a
  visible browser window so the user can sign in (SSO/2FA/passkeys) without
  sharing credentials with the agent.
- **Fast per-session daemon:** keeps Chrome and CDP event listeners warm over a
  Unix socket with an automatic idle watchdog (default 15 minutes).

## Quick start

```console
ixprobe open http://localhost:5173
ixprobe check
ixprobe snapshot --interactive-only
ixprobe click e12
ixprobe inspect e12
ixprobe screenshot --annotate
ixprobe close
```

When a page requires user login:

```console
ixprobe handoff --reason "Sign in to staging app"
# User logs in inside the opened un-instrumented Chrome window
ixprobe resume
```

## Installation

### Homebrew (macOS & Linux, no OCaml required)

```console
brew install s-kostyaev/tap/ixprobe
```

### Prebuilt binaries (GitHub Releases, no OCaml required)

Download the archive for your platform (`darwin-arm64` or `linux-x86_64`) from
[GitHub Releases](https://github.com/s-kostyaev/ixprobe/releases/latest) — the
binary has zero runtime library dependencies (only system Chrome, Chromium, or
Brave is needed to drive pages):

```console
tar -xzf ixprobe-v0.3.3-darwin-arm64.tar.gz
install -m 755 ixprobe-v0.3.3-darwin-arm64/bin/ixprobe /usr/local/bin/ixprobe
```

The bundled agent skill is included under `share/ixprobe/skills/ixprobe` (or
`$(brew --prefix)/share/ixprobe/skills/ixprobe` when installed via Homebrew).

## Build and test (from source)

```console
opam install . --deps-only --with-test
dune build @install
dune runtest
make live-test   # requires system Chrome, Chromium, or Brave
```

## Agent skill (Ellama / Codex / Antigravity)

The portable skill is installed under `share/ixprobe/skills/ixprobe/SKILL.md`.
See [`DESIGN.md`](DESIGN.md) for the canonical architecture and protocol.
