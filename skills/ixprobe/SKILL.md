---
name: ixprobe
description: Drive, inspect, and verify live web pages and frontend apps with the `ixprobe` CDP CLI (accessibility snapshots, real DOM input, file upload/download, tabs, JS dialogs, screenshots, and user login handoff). Use when interacting with web sites, debugging frontend dev servers, or capturing visual/DOM state without bloated browser MCP schemas.
---

# ixprobe

`ixprobe` drives a real system Chrome/Chromium/Brave browser via compact JSON
commands over a warm daemon, writes screenshots/downloads to files rather than
base64 stdout, and persists auth state in per-session profiles.

> **Frontend development & debugging:** when building, styling, or debugging
> frontend apps, dev servers, Storybook/`iframe`s, responsive/dark-mode layouts,
> or API response bodies (`check`, `inspect`, `console`, `network --id --js`,
> `frames`, `emulate`), read [references/frontend-debugging.md](references/frontend-debugging.md) first.

## Core browser workflow

1. **Open a page** (attach to existing Chrome with `--cdp URL`; toggle visibility
   any time with `--headed` / `--headless`; use `--ephemeral` for a clean profile):
   ```console
   ixprobe open "<url>" [--session <name>] [--viewport 1280x800] [--headed | --headless]
   ```

2. **Discover interactive controls** (short refs `e1`, `e2`, …; re-run after DOM changes):
   ```console
   ixprobe snapshot --interactive-only [--session <name>]
   ```

3. **Interact and read the built-in action delta**:
   ```console
   ixprobe click e12 [--session <name>]
   ixprobe hover e12 [--session <name>]
   ixprobe fill e14 "value" [--session <name>]   # matches <select> labels & checkbox true/false
   ixprobe upload e15 ./file.pdf [--session <name>]
   ixprobe press Enter --target e14 [--session <name>]
   ixprobe scroll --y 600 [--target "<css>"] [--session <name>]
   ixprobe wait --selector ".toast" --text "Saved" --gone ".spinner" [--session <name>]
   ```
   Every action returns `url_changed`, error counts, and previews for new
   downloads (`d1`, …), popup tabs (`t2`, …), or an open JS dialog.

4. **Handle dialogs, tabs, and downloads by short ID**:
   ```console
   ixprobe dialog <accept|dismiss> [--prompt-text "text"] [--session <name>]
   ixprobe tabs [--session <name>]
   ixprobe tab <t2 | new [url] | close [t2]> [--session <name>]
   ixprobe downloads [--id d1] [--wait] [--count N] [--since-last] [--out ./file.csv] [--session <name>]
   ixprobe downloads --cancel d2 [--session <name>]
   ```
   - **Dialogs:** actions never deadlock on `alert`/`confirm`/`prompt`; they
     return `dialog_open` immediately and subsequent page commands fail fast
     with `DIALOG_OPEN` until `ixprobe dialog` handles it.
   - **Downloads:** saved under `<state-dir>/sessions/<name>/downloads/` with
     sanitized filenames; pass `--out ./dir/` (a directory) to copy all
     completed files from the query.

5. **Capture screenshots or extract structured data**:
   ```console
   ixprobe screenshot [--annotate] [--full-page] [--selector e12] [--session <name>]
   ixprobe eval '<js>' [--session <name>]
   ```
   Inspect returned PNG `path` with your image reader (in `ellama`: `read_file`
   with `mode: "image"`).

6. **Close when done** (or let the 15-minute idle watchdog close it):
   ```console
   ixprobe close [--session <name>]
   ```

## Authentication handoff (never ask for passwords)

When you hit a login screen, SSO/OAuth redirect, MFA prompt, passkey, or human check:

1. Run `ixprobe handoff [--session <name>] [--url "<login-url>"] --reason "Sign in required"`.
   This closes any CDP browser and opens a **plain, un-instrumented** visible
   Chrome window on the same persistent profile so OAuth/Google Sign-In accepts
   it and credentials stay out of CDP. Do not run page commands while in
   `awaiting_user` state.
2. Ask the user to sign in inside the opened window and confirm when done.
3. Run `ixprobe resume [--session <name>]` (relaunches **headless** by default;
   pass `--headed` if the site requires a visible window). Cookies persist.

## Operational tips

- **Headless 403 / JS challenge:** switch the same profile to a visible window
  with `ixprobe open "<url>" --headed --session <name>` (or `resume --headed`).
- **Infinite & virtualized feeds:** `scroll` measures `position` **after**
  network settle (`scroll_height`, `scroll_height_before`, `grew`, `at_bottom`).
  Always cap scroll iterations instead of looping until `at_bottom == true`,
  avoid `--full-page` on very long feeds, collect items per step on virtualized
  lists, and pass `--target "<container>"` if `window` scroll immediately
  reports `y: 0, at_bottom: true`.
- **One-shot DOM render (`render`):** for fetch pipelines (`sandwalk` / `swq`),
  `ixprobe render "<url>" --rendered-dom dom.html --metadata meta.json [--raw-response raw.html] [--public-only] [--block-media] [--session <name>] [--headed]`.
- **Sandboxed shells (`srt` / macOS Seatbelt):** Chrome cannot launch inside a
  Seatbelt sandbox. On `BROWSER_LAUNCH_FAILED` (permission/sandbox),
  `STATE_DIR_UNWRITABLE`, or `DAEMON_START_TIMEOUT`, **do not run `ixprobe serve`
  inside the sandbox** — ask the user to start `ixprobe serve` once on the host.
  All `--session` commands then route transparently through `sessions/host.sock`.

## Error domains

Failures exit `1` with `{"ok":false,"error":{"domain":"...","code":"...","message":"..."},"next":"..."}`:
`environment` (missing Chrome/sandbox), `contract` (invalid args/unknown ref/open dialog — follow `next`), `target` (element/nav/eval error), `timeout` (settle/wait timeout), `protocol` (retry after `close`).
