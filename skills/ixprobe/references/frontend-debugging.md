# Frontend Development & Debugging with `ixprobe`

Load this reference when building, styling, testing, or debugging frontend apps,
local dev servers, Storybook stories, responsive layouts, or browser-to-API
errors.

## Deterministic verification loop (before spending vision tokens)

1. **Open the dev server or preview URL** (use `--ephemeral` for clean
   `signup`/`empty-state` flows):
   ```console
   ixprobe open "http://localhost:5173" [--session <name>] [--viewport 1280x800] [--ephemeral]
   ```

2. **Run the deterministic UI sieve (`check`) first**:
   ```console
   ixprobe check [--session <name>]
   ```
   Fix all deterministic findings before taking screenshots:
   `console_errors`, `page_errors`, `failed_requests`, `horizontal_overflow`,
   `broken_images`, `occluded_interactives`, `zero_size_interactives`, and
   `missing_labels`.

3. **Inspect console and API request/response bodies when errors occur**:
   ```console
   ixprobe console --level error --since-last [--session <name>]
   ixprobe network --failed --since-last [--session <name>]
   ixprobe network --id n3 [--js 'json.errors'] [--out ./resp.json] [--session <name>]
   ```
   - Every captured request gets a short ID (`n1`, `n2`, …) surfaced in both
     `network` and `delta.failed_request_previews`.
   - `ixprobe network --id n3` returns request/response headers (redacting
     `Authorization`, `Proxy-Authorization`, `Cookie`, and `Set-Cookie`),
     request `post_data`, and an 8 KiB response preview.
   - Responses larger than 8 KiB are automatically written in full to
     `response.body_path` under `<session>/artifacts/` (or explicitly to
     `--out PATH`) so you can inspect them with `jq`, `rg`, or `read_file`.
   - `--js <expr>` runs JavaScript in Chrome V8 over the **full** untruncated
     response body (`body`, auto-parsed `json`, `requestBody`, `status`,
     `mimeType`), bypassing page CSP and returning compact bounded JSON.

4. **Inspect exact layout and CSS cascade when styling looks wrong**:
   ```console
   ixprobe inspect e12 [--session <name>]
   ixprobe inspect ".header .cta" [--session <name>]
   ```
   Use `ixprobe hover e12` right before `inspect` or `screenshot` to test
   `:hover` styles, tooltips, and hover menus.

5. **Work inside `iframe`s (Storybook, embedded editors, widgets)**:
   ```console
   ixprobe frames [--session <name>]
   ixprobe frame f1 [--session <name>]     # scope snapshot, eval, wait, click, hover, fill, inspect
   ixprobe frame main [--session <name>]   # return to top-level document
   ```
   Click and hover coordinates inside an active `iframe` are automatically
   offset by the frame's viewport bounding box.

6. **Test responsive breakpoints, dark mode, and reduced motion**:
   ```console
   ixprobe resize 375x812 [--session <name>]
   ixprobe emulate --color-scheme dark --reduced-motion reduce [--session <name>]
   ixprobe check [--session <name>]
   ixprobe screenshot --annotate [--selector ".hero"] [--session <name>]
   ```
   Reset emulation with `--color-scheme auto --reduced-motion auto`.

7. **Visual verification**:
   - Use `--annotate` to overlay numbered snapshot ref badges (`e1`, `e2`, …)
     on the PNG so you can correlate visual elements with refs.
   - Use `--selector <ref|css>` to capture a specific component cleanly at full
     resolution; use `--full-page` only for short-to-medium pages.
