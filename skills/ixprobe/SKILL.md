---
name: ixprobe
description: Inspect and verify live web UIs and frontend dev servers with the `ixprobe` CDP CLI (accessibility snapshots, real DOM input, computed/matched CSS inspection, deterministic layout/console/network checks, annotated screenshots, and interactive user login handoff). Use when building, debugging, or verifying frontend pages, layout, styles, interactions, or console/network errors without loading bloated browser MCP schemas.
---

# ixprobe

Use `ixprobe` to drive and inspect a real system Chrome/Chromium/Brave browser
via compact JSON commands. `ixprobe` keeps a warm per-session daemon with
continuous console and network capture, writes screenshots to files rather than
base64 stdout, and preserves auth state in persistent per-session profiles.

## Canonical frontend verification loop

1. **Open the page** (local dev server or any HTTP/HTTPS URL):
   ```console
   ixprobe open "<url>" [--session <name>] [--viewport 1280x800] [--headed | --headless]
   ```
   Pass `--ephemeral` when you intentionally want a clean profile (for example
   testing `signup` or `empty-state`). Pass `--cdp http://127.0.0.1:9222` to
   attach to an already-running browser. You can switch a running managed
   session between headless and headed mode at any time with `--headed` or
   `--headless` while keeping its profile.

2. **Run the deterministic sieve first (`check`)** before taking screenshots:
   ```console
   ixprobe check [--session <name>]
   ```
   Fix `console_errors`, `page_errors`, `failed_requests`,
   `horizontal_overflow`, `broken_images`, `occluded_interactives`, and
   `missing_labels` before spending vision tokens.

3. **Discover interactive controls with `snapshot`**:
   ```console
   ixprobe snapshot --interactive-only [--session <name>]
   ```
   Use the returned short refs (`e1`, `e2`, …) for actions and inspection. If
   the DOM changes after navigation or clicks, take a fresh `snapshot`.

4. **Interact and read the built-in delta**:
   ```console
   ixprobe click e12 [--session <name>]
   ixprobe hover e12 [--session <name>]
   ixprobe fill e14 "value" [--session <name>]   # also matches <select> labels & checkbox true/false
   ixprobe upload e15 ./report.pdf [--session <name>]
   ixprobe press Enter --target e14 [--session <name>]
   ixprobe scroll --y 600 [--session <name>]
   ixprobe wait --selector ".toast" --text "Saved" --gone ".spinner" [--session <name>]
   ```
   Every action returns `url_changed`, `new_console_errors`, `new_page_errors`,
   and `new_failed_requests` (plus `new_downloads` and `download_previews` with
   local file paths when an action triggers a file download). Inspect details
   only when counts are non-zero:
   ```console
   ixprobe console --level error --since-last [--session <name>]
   ixprobe network --failed --since-last [--session <name>]
   ixprobe network --id n3 [--js 'json.errors'] [--out ./resp.json] [--session <name>]
   ixprobe downloads [--id d1] [--wait] [--count N] [--since-last] [--out ./file.csv] [--session <name>]
   ixprobe downloads --cancel d2 [--session <name>]
   ixprobe dialog <accept|dismiss> [--prompt-text "text"] [--session <name>]
   ixprobe tabs [--session <name>]
   ixprobe tab <t2 | new [url] | close [t2]> [--session <name>]
   ixprobe frames [--session <name>]
   ixprobe frame <f1 | main> [--session <name>]
   ixprobe emulate --color-scheme dark --reduced-motion reduce [--session <name>]
   ```
   When a click opens a `target="_blank"` link or popup, `delta.new_tabs` and
   `delta.tab_previews` report the new tab ID (`t2`, …); switch to it with
   `ixprobe tab t2` or close it with `ixprobe tab close`.
   Failed network previews include short IDs (`n1`, `n2`, …). Use
   `ixprobe network --id n3` to inspect headers (auth/cookie headers redacted),
   request payload, and an 8 KiB response preview; responses larger than 8 KiB
   are automatically written in full to `response.body_path` (or `--out`), and
   `--js <expr>` runs JS over the **full** body (`body`, `json`, `requestBody`,
   `status`, `mimeType`) without bloating context.
   If an action opens a JavaScript `alert`/`confirm`/`prompt`/`beforeunload`
   dialog, `ixprobe` returns immediately with `dialog_open` (never deadlocking);
   handle it with `ixprobe dialog accept|dismiss` before running further page
   commands.
   Each download gets a short session ID (`d1`, `d2`, … alongside Chrome's `guid`)
   and is saved under `<state-dir>/sessions/<name>/downloads/` with a sanitized
   filename. Pass `--id d1` to inspect, wait for, or copy a specific download,
   `--out ./dir/` (a directory) to copy all completed downloads from the query,
   or `--cancel d2` to abort an in-progress download via CDP.

5. **Inspect exact layout and CSS cascade when styling looks wrong**:
   ```console
   ixprobe inspect e12 [--session <name>]
   ixprobe inspect ".header .cta" [--session <name>]
   ```

6. **Verify visually with screenshots**:
   ```console
   ixprobe screenshot [--annotate] [--full-page] [--selector e12] [--session <name>]
   ```
   Read the returned `path` using your image reader (in `ellama`: `read_file`
   with `mode: "image"`). Use `--full-page` for short-to-medium pages; on very
   long or lazy-loaded pages, step through screens with `ixprobe scroll --y 700`
   (checking `position.scroll_height` and `position.at_bottom`) or capture a
   specific section with `--selector` so text stays sharp. Test responsive
   breakpoints with `ixprobe resize 375x812` followed by `ixprobe check` and
   `ixprobe screenshot`.

7. **Clean up when finished** (or let the 15-minute idle watchdog close it):
   ```console
   ixprobe close [--session <name>]
   ```

## Authentication handoff (never ask for passwords)

When you hit a login screen, SSO redirect, MFA prompt, passkey, or human check:

1. Run:
   ```console
   ixprobe handoff [--session <name>] [--url "<login-url>"] --reason "Sign in required"
   ```
   For managed sessions, this closes any CDP browser and launches a **plain,
   un-instrumented** visible Chrome window (with no `--remote-debugging-port`
   attached) on the exact same persistent session profile so OAuth/SSO providers
   (such as Google Sign-In) accept the browser and credentials stay completely
   out of CDP. While in `awaiting_user` state, do not run `open`/`snapshot`
   until after `resume`.
2. Ask the user to sign in inside the opened browser window and tell you when
   done. Never ask the user to paste passwords or tokens into chat.
3. Once the user confirms, run:
   ```console
   ixprobe resume [--session <name>]
   ```
   By default `resume` cleanly closes the plain login window (flushing cookies
   and storage to disk if still open) and relaunches the same profile in
   **headless** mode under CDP. Pass `--headed` if you want to keep a visible
   browser window. Cookies and storage persist on that session profile for
   future runs.

## Tips for external SPAs and bot-sensitive sites

- **Headless 403 / JS challenge fallback:** some external sites (e.g. Reddit)
  return HTTP `403` or a JS challenge to headless Chrome even with valid login
  cookies. If `open` or `resume` hits a `403`, blank page, or challenge in
  headless mode, switch to a visible window on the same persistent profile with
  `ixprobe open "<url>" --headed --session <name>` (or `ixprobe resume --headed --session <name>`).
- **Infinite & virtualized feeds:** `ixprobe scroll` measures `position`
  **after** network settle and reports `scroll_height`, `scroll_height_before`,
  `grew`, and `at_bottom`. On infinite feeds, never loop unconditionally until
  `at_bottom == true` — always cap iterations (e.g., max N scrolls or K
  collected items) and avoid `--full-page` screenshots. For virtualized lists
  (X, Discord, Slack) that recycle off-screen DOM nodes, collect items at each
  scroll step; if `window` scroll immediately reports `y: 0, at_bottom: true`,
  pass `--target "<scroll-container>"` to scroll the inner container.
- **Shadow DOM / Web Components / structured extraction:** on heavy SPAs where
  `snapshot --interactive-only` repeats card links or hides Shadow DOM data,
  use `ixprobe eval '<js>' --session <name>` to extract concise structured JSON
  directly from the page.
- **One-shot DOM render (`render`):** for research/fetch pipelines (like
  `sandwalk` / `swq`), `ixprobe render "<url>" --rendered-dom dom.html --raw-response raw.html --metadata meta.json [--public-only] [--block-media] [--session <name>] [--headed]`
  captures rendered DOM, raw HTML, and classification metadata in one atomic
  call without disturbing open tabs.
- **Sandboxed shells (e.g. `srt` / macOS Seatbelt):** Chrome cannot launch
  directly inside a Seatbelt sandbox. If `ixprobe` returns
  `BROWSER_LAUNCH_FAILED` (permission/sandbox error), `STATE_DIR_UNWRITABLE`,
  or `DAEMON_START_TIMEOUT`, **do not try to run `ixprobe serve` inside the
  sandbox** — stop and ask the user to start the shared multi-session host
  daemon once outside the sandbox with `ixprobe serve`. Once `ixprobe serve` is
  running on the host, every `--session <name>` automatically routes through
  `sessions/host.sock` (with isolated profiles per session), and `open`,
  `handoff`, `resume`, `snapshot`, `check`, `screenshot`, and `close` all work
  transparently. The user can check or stop the host daemon with
  `ixprobe serve --status` / `ixprobe serve --stop`.

## Error handling

Every failure returns `{"ok":false,"error":{"domain":"...","code":"...","message":"..."},"next":"..."}`
with exit code `1`:

- `environment`: system Chrome/Chromium/Brave missing (`--browser-bin` or
  `IXPROBE_BROWSER_BIN`), sandbox/permission issue, or unreachable `--cdp` endpoint.
- `contract`: invalid URL, viewport, session name, or unknown ref — follow the
  returned `next` command (usually `ixprobe snapshot`).
- `target`: navigation failure, element not found/detached, or JS eval exception.
- `timeout`: page settle or CDP call timed out; check whether the dev server is
  listening before retrying.
- `protocol`: unexpected CDP/daemon frame; retry after `ixprobe close`.
