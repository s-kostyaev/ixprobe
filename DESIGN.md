# ixprobe design

Status: v0.1

## Purpose

`ixprobe` is a native OCaml command-line browser inspection and UI verification
tool for AI agents. It talks directly to a system Chrome, Chromium, or Brave
browser over the Chrome DevTools Protocol (CDP), without requiring Node.js,
Python, Playwright, or bloated multi-tool MCP schemas.

Agents use one compact CLI and a bundled progressive-disclosure skill
(`skills/ixprobe/SKILL.md`) to open pages, inspect accessibility trees, read
computed and matched CSS rules, run deterministic layout/console/network checks,
capture screenshots to files, and hand off authentication to the user in a
visible browser window without ever handling user credentials.

## Goals

- Keep agent context small: one CLI + `SKILL.md` instead of dozens of MCP tool
  definitions; bounded JSON envelopes on stdout; file paths instead of inline
  base64 images.
- Work against both local dev servers and external web sites (no artificial
  localhost-only block).
- Persist authentication naturally across runs via per-session Chrome profiles,
  while supporting clean ephemeral profiles and live Chrome attach.
- Support zero-friction user login handoff (`ixprobe handoff` → user signs in →
  `ixprobe resume`) so passwords, passkeys, SSO, and MFA never enter agent
  context.
- Catch the majority of frontend bugs deterministically (`ixprobe check`) before
  spending vision tokens on screenshots.
- Remain fast across multi-step UI journeys via a per-session Unix-socket daemon
  with an automatic idle watchdog.
- Stay fully testable offline in CI via a pure core and an in-process mock CDP
  WebSocket server.

## Non-goals

- `ixprobe` never invokes an LLM.
- `ixprobe` does not bypass CAPTCHAs, stealth-evade bot protections, or store
  plaintext user passwords.
- `ixprobe` does not require installing a separate browser bundle when system
  Chrome, Chromium, or Brave is present.

## Architecture

```text
ixprobe CLI (bin/main.ml)
  │  JSON line over Unix domain socket
  ▼
ixprobe daemon (lib/daemon/) — per-session, flock-guarded, idle watchdog
  │  RFC 6455 WebSocket (CDP JSON-RPC)
  ▼
System Chrome / Chromium / Brave (headless, headed, or --cdp attached)
```

### Layer separation

- `lib/core/` — pure OCaml, zero Async/filesystem/network I/O:
  - session slug validation (`[a-z0-9]`, hyphens, 1–63 bytes);
  - RFC 6455 WebSocket client handshake (pure SHA-1 + Base64) and frame
    encoding/decoding (masked client frames, fragmented server frames, ping/pong,
    close);
  - CDP JSON-RPC encoding/decoding;
  - accessibility tree compression (`Accessibility.getFullAXTree` → compact
    outline with `e1`, `e2`, … refs and `ref -> backendDOMNodeId` mapping);
  - bounded response envelopes (`ok`, `result`, `error`, `next`) and failure
    domain classification (`contract`, `environment`, `target`, `timeout`,
    `protocol`).
- `lib/protocol/` — versioned `ixprobe.v1` JSON request/response schema between
  CLI and daemon.
- `lib/probes/` — browser-side JavaScript probes (`check.js`, `annotate.js`),
  embedded as OCaml string constants at build time via Dune.
- `lib/cdp/` — Async WebSocket client over `Async.Tcp`, browser binary discovery
  and process launcher, `/json/version` and `/json/list` HTTP discovery for
  `--cdp`, and bounded ring buffers with monotonic `event_seq` for console and
  network events.
- `lib/daemon/` — Unix-socket server (`daemon.sock`), exclusive lifecycle lock,
  idle watchdog (default 900s, `0` disables), persistent/ephemeral profile
  management, active page target and `ref` table, and `handoff`/`resume`
  transitions.

## Sessions, profiles, and authentication handoff

State root resolution order:
1. `IXPROBE_STATE_DIR`
2. `$XDG_STATE_HOME/ixprobe`
3. macOS: `~/Library/Application Support/ixprobe`; Linux: `~/.local/state/ixprobe`

Each named `--session <slug>` (default `default`) owns:

```text
<state-dir>/sessions/<slug>/
├── lifecycle.lock
├── daemon.sock
├── state.json
├── artifacts/
└── downloads/
```

Profile modes are orthogonal and explicit:

1. **Persistent session profile (default):**
   `<state-dir>/profiles/<slug>`. Cookies, `localStorage`, and `IndexedDB`
   survive restarts and headless/headed switches. Modern Chrome (≥ 136) rejects
   `--remote-debugging-port` on the system default `User Data` directory; a
   dedicated per-session profile avoids both that restriction and lock
   contention with the user's personal browser.
2. **Ephemeral clean profile (`--ephemeral`):**
   A fresh temporary directory removed on `close` or idle shutdown, for clean
   `signup`/`empty-state`/CI testing.
3. **Explicit profile directory (`--profile-dir <path>`):**
   Any user-chosen dedicated Chrome profile directory.
4. **Live browser attach (`--cdp <http://host:port | ws://...>`):**
   Attaches directly to an already-running Chrome instance without launching or
   killing it on `close`.

### Agent-driven user login handoff

When an agent encounters authentication (login screen, SSO, MFA, passkey, or a
human check), it invokes:

```console
ixprobe handoff [--session <slug>] [--url <url>] [--reason <text>]
```

`handoff` flushes and stops any CDP browser for that session, launches a
**plain, un-instrumented** visible Chrome window (without
`--remote-debugging-port`) on the exact same persistent profile directory at
the target (or current) URL, and returns immediately with `mode: "handoff"`,
`cdp_attached: false`, `state: "awaiting_user"`, and a `next` instruction to
ask the user to sign in. Because no remote debugging port is open during login,
OAuth/SSO providers (such as Google Sign-In) accept the browser and no agent
can eavesdrop on credentials. While awaiting the user, browser-driving commands
fail closed with `SESSION_AWAITING_USER`.

Once the user confirms sign-in, the agent runs:

```console
ixprobe resume [--session <slug>] [--headed]
```

By default `resume` cleanly stops the plain login window (flushing cookies and
storage to disk if still open; a no-op if the user already closed it),
relaunches **headless** Chrome under CDP on the same profile at the handoff
URL, and returns the live page summary. Pass `--headed` to keep a visible
CDP-controlled window (useful when an external site returns 403 to headless
Chrome even with valid cookies). No credentials ever pass through the agent.

## Commands (v0.1)

Every command prints one bounded JSON envelope:

```json
{"ok":true,"result":{...}}
```

or on failure (exit code 1):

```json
{"ok":false,"error":{"domain":"target","code":"ELEMENT_NOT_FOUND","message":"..."},"next":"ixprobe snapshot --session default"}
```

Commands:

- `ixprobe about` — name and version.
- `ixprobe open <url> [--session S] [--headed | --headless] [--ephemeral] [--profile-dir P] [--cdp URL] [--browser-bin P] [--viewport WxH] [--idle-timeout SEC]`
- `ixprobe reload [--session S]`
- `ixprobe resize <WxH> [--session S]`
- `ixprobe handoff [--session S] [--url URL] [--reason TEXT]`
- `ixprobe resume [--session S] [--headed]`
- `ixprobe snapshot [--session S] [--interactive-only] [--max-nodes N] [--out PATH]`
- `ixprobe inspect <ref|css> [--session S]`
- `ixprobe click <ref|css> [--session S]`
- `ixprobe hover <ref|css> [--session S]` — moves the pointer to the element's center (triggering `:hover` styles and tooltips) and returns the standard compound action delta.
- `ixprobe fill <ref|css> <value> [--session S]` — sets input/textarea values, matches `<select>` by option `value` or visible label, and toggles checkbox/radio controls (`true`/`false`), firing `input` and `change`.
- `ixprobe upload <ref|css> <file>... [--session S]` — attaches one or more local files to an `<input type="file">` via CDP `DOM.setFileInputFiles` (validating file existence and `multiple` support) and returns the standard compound action delta.
- `ixprobe press <key> [--target <ref|css>] [--session S]`
- `ixprobe scroll [--x N] [--y N] [--target <ref|css>] [--session S]` — scrolls the window or target container, settles network activity, and returns post-settle `position` including `scroll_height`, `scroll_height_before`, `grew`, `at_top`, and `at_bottom`.
- `ixprobe wait [--selector CSS] [--text STR] [--gone CSS] [--url-contains STR] [--timeout-ms MS] [--session S]` — polls without spending agent turns until all specified DOM/URL conditions hold or fails with `WAIT_TIMEOUT`.
- `ixprobe dialog <accept|dismiss> [--prompt-text TEXT] [--session S]` — handles an open JavaScript `alert`/`confirm`/`prompt`/`beforeunload` dialog via CDP `Page.handleJavaScriptDialog`. Triggering actions race against `Page.javascriptDialogOpening` so dialogs never deadlock the CLI, and subsequent page commands fail fast with `DIALOG_OPEN`.
- `ixprobe tabs [--session S]` / `ixprobe tab <tN | new [URL] | close [tN]> [--session S]` — discovers, lists, switches, opens, and closes browser tabs using short session IDs (`t1`, `t2`, …). When an action opens a popup or `target="_blank"` tab, `delta.new_tabs` / `delta.tab_previews` report it immediately.
- `ixprobe frames [--session S]` / `ixprobe frame <fN | main> [--session S]` — lists frames (`main`, `f1`, `f2`, …) and scopes `snapshot`, `eval`, `wait`, `click`, `hover`, `fill`, and `inspect` to an `iframe` (automatically offsetting click/hover viewport coordinates via `DOM.getFrameOwner`).
- `ixprobe emulate [--color-scheme dark|light|auto] [--reduced-motion reduce|no-preference|auto] [--session S]` — emulates CSS media features via `Emulation.setEmulatedMedia`.
- `ixprobe eval <js> [--session S]`
- `ixprobe check [--session S]`
- `ixprobe console [--session S] [--level error|warn|all] [--since-last] [--limit N]`
- `ixprobe network [--session S] [--id nN] [--failed] [--since-last] [--limit N] [--out PATH] [--js EXPR]` — lists captured requests with short IDs (`n1`, `n2`, …) or inspects a specific request's headers (redacting `Authorization`/`Cookie`/`Set-Cookie`), request `post_data`, and full response body via CDP `Network.getResponseBody` (bounded 8 KiB preview inline, auto-saved to `<session>/artifacts/network-<id>-response.<ext>` when truncated or written to `--out PATH`, and queryable in-process via `--js EXPR` with `body`, `json`, `requestBody`, `status`, `mimeType`).
- `ixprobe downloads [--session S] [--id ID] [--cancel ID] [--since-last] [--wait] [--count N] [--timeout-ms MS] [--limit N] [--out PATH]` — manages files downloaded into `<session>/downloads/` by short session ID (`d1`, `d2`, …) or Chrome `guid`: lists downloads, waits for a specific download or at least `--count N` downloads to complete, copies a specific download (or all completed downloads when `--out` is a directory), or cancels an in-progress download via CDP `Browser.cancelDownload`.
- `ixprobe screenshot [--session S] [--out PATH] [--full-page] [--selector <ref|css>] [--annotate]`
- `ixprobe render <url> --rendered-dom PATH --metadata PATH [--raw-response PATH] [--session S] [--headed] [--public-only] [--block-media] [--max-requests N]` — atomic page renderer for pipelines such as `sandwalk` / `swq`: renders in an isolated ephemeral `BrowserContext` (or a temporary tab inside `--session S` when reusing persistent auth cookies), activates the created target (`Target.activateTarget`) so `document.visibilityState === "visible"` and timers/rAF are unthrottled, applies an OS-appropriate frozen Chromium User-Agent plus matching `userAgentMetadata` Client Hints on headless renders (never leaking `HeadlessChrome`), limits deterministic `en-US`/`UTC` locale/timezone overrides to ephemeral headless renders (inheriting native locale/timezone on `--headed` or `--session` renders and recording `"en-US"`/`"UTC"` vs `"inherited"` in metadata), optionally enforces public-IP SSRF checks and blocks `Image`/`Font`/`Media` via CDP `Fetch.enable`, classifies pages (detecting `"login-wall"` from HTTP `401`, body text needles, or redirects from non-login URLs to login/auth routes such as `/login`, `/signin`, `/oauth/authorize`, `/sso/login` combined with password inputs without false-positiving explicit `/login` requests), and writes rendered DOM HTML, raw response HTML, and structured metadata JSON.
- `ixprobe status [--session S]`
- `ixprobe close [--session S] [--shutdown]`
- `ixprobe serve [--status | --stop | --foreground] [--idle-timeout SEC] [--render-idle-timeout SEC]` —
  starts a shared multi-session host daemon listening on
  `<state-dir>/sessions/host.sock`. Whenever `host.sock` is live, all CLI
  commands route to it automatically for any `--session <slug>` (keeping
  profiles, browsers, and refs isolated per session), so sandboxed agents
  (e.g. inside `srt` / macOS Seatbelt) never spawn a local daemon inside the
  sandbox. For ephemeral headless `ixprobe render` calls, the host daemon
  lazily keeps one warm headless Chrome (shut down automatically after
  `--render-idle-timeout`, default `180` seconds, returning to 0 MiB Chrome RAM
  when idle) and isolates each render in its own `Target.createBrowserContext`.
  `ixprobe close --session <slug>` closes that session's browser while
  keeping `host.sock` alive; `ixprobe serve --stop` stops all browsers and the
  host daemon cleanly.

### Compound action deltas

`open`, `reload`, `click`, `fill`, `press`, and `scroll` record the daemon's
monotonic `event_seq` before acting, perform a bounded settle wait, and return
the action delta directly in `result`:

- `url`, `previous_url`, `url_changed`
- `new_console_errors`, `new_page_errors`, `new_failed_requests`
- bounded previews of any new error messages / failed URLs

This prevents agents from spending extra turns polling `console` and `network`
after every interaction.

### Deterministic UI sieve (`check`)

`ixprobe check` runs a deterministic in-page probe combined with daemon console
and network buffers to report concrete findings without invoking a vision model:

- `console_errors` and uncaught `page_errors`;
- `failed_requests` (HTTP `>= 400` or network load failures);
- `horizontal_overflow` (`documentElement.scrollWidth > clientWidth`);
- `broken_images` (`img.complete && img.naturalWidth === 0`);
- `occluded_interactives` (visible clickable controls whose center hits an
  unrelated element via `document.elementsFromPoint`);
- `zero_size_interactives` and `missing_labels` (buttons/inputs lacking an
  accessible name).

### Screenshots and annotation

`ixprobe screenshot` calls CDP `Page.captureScreenshot`, writes raw PNG bytes
to `--out` (or `<session>/artifacts/screenshot-<timestamp>.png`), computes
SHA-256, and returns `{path, bytes, sha256, width, height, annotated}`. When
`--annotate` is passed, `annotate.js` draws temporary numbered badges (`e1`,
`e2`, …) over the current snapshot refs before capture and removes them in a
`finally` block. Agents inspect the saved PNG with their image reader (such as
`ellama`'s `read_file` with `mode: "image"`).

## Testing strategy

1. **Level 1 (Static):** `dune build @install` and `harness_audit.py --strict`.
2. **Level 2 (Offline CI invariants, no browser):**
   - `ppx_expect` unit tests covering SHA-1, Base64, RFC 6455 framing, A11y
     tree compression, slug validation, and error envelopes;
   - in-process `mock_cdp` WebSocket server + cram tests exercising CLI →
     Unix-socket daemon → CDP WebSocket → `open`/`snapshot`/`click` (with
     console/network deltas)/`inspect`/`check`/`screenshot`/`handoff`/`resume`/
     `close`.
3. **Level 3 (Live Chrome smoke test, `make live-test`):**
   - local fixture HTTP server with deliberate layout, occlusion, broken-image,
     console, network, and cookie-auth pages verified against real system
     Chrome.
