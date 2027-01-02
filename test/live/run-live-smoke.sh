#!/bin/sh
set -eu

ROOT=$(CDPATH='' cd "$(dirname "$0")/../.." && pwd)
BIN="$ROOT/_build/install/default/bin/ixprobe"
[ -x "$BIN" ] || {
  echo "Build ixprobe first: dune build @install" >&2
  exit 1
}

TMP=$(mktemp -d)
export IXPROBE_STATE_DIR="$TMP/state"

cleanup() {
  "$BIN" close --session live-bug >/dev/null 2>&1 || true
  "$BIN" close --session live-auth >/dev/null 2>&1 || true
  "$BIN" close --session live-ephem >/dev/null 2>&1 || true
  "$BIN" close --session live-files >/dev/null 2>&1 || true
  "$BIN" close --session live-ax >/dev/null 2>&1 || true
  "$BIN" close --session live-render-sess >/dev/null 2>&1 || true
  "$BIN" serve --stop >/dev/null 2>&1 || true
  [ -n "${SRV_PID:-}" ] && kill "$SRV_PID" 2>/dev/null || true
  rm -rf "$TMP"
}
trap cleanup EXIT

python3 - "$TMP/port" <<'PY' &
import http.server, sys, time

PORT_FILE = sys.argv[1]

BUGGY_HTML = """<!doctype html>
<html>
<head>
  <title>Live Buggy Fixture</title>
  <style>
    body { margin: 0; font-family: sans-serif; }
    .wide { width: 2200px; height: 20px; background: #eee; }
    .cta { position: relative; padding: 10px 20px; background: #2563eb; color: #fff; border: none; }
    .blocker { position: fixed; left: 0; top: 0; width: 300px; height: 120px; background: rgba(0,0,0,0.2); z-index: 99; }
  </style>
</head>
<body>
  <div class="blocker"></div>
  <h1>Fixture App</h1>
  <div><button id="blocked-btn" class="cta">Blocked CTA</button></div>
  <div style="margin-top: 150px;"><button id="unlabeled-btn" style="width: 40px; height: 30px;"></button></div>
  <img src="/missing.png" alt="Broken pic">
  <div class="wide">Overflow strip</div>
  <button id="good-btn" style="margin-top: 20px;">Trigger Error</button>
  <script>
    document.getElementById("good-btn").addEventListener("click", () => {
      console.error("intentional-click-error");
      fetch("/api/fail");
    });
  </script>
</body>
</html>"""

AUTH_HTML = """<!doctype html>
<html>
<head><title>Auth Fixture</title></head>
<body>
  <h1 id="status">__STATUS__</h1>
  <button id="login-btn">Log In</button>
  <script>
    document.getElementById("login-btn").addEventListener("click", () => {
      document.cookie = "ixsession=authenticated; path=/; Max-Age=3600";
      document.getElementById("status").textContent = "COOKIE_SET";
    });
  </script>
</body>
</html>"""

FILES_HTML = """<!doctype html>
<html>
<head><title>Files Fixture</title></head>
<body>
  <input id="single-file" type="file" />
  <input id="multi-file" type="file" multiple />
  <div id="upload-result">NONE</div>
  <a id="dl-link" href="/download/hello.txt" download="hello.txt">Download report</a>
  <a id="slow-dl-link" href="/download/slow.bin" download="slow.bin">Download huge</a>
  <a id="blank-link" href="/auth" target="_blank" rel="noopener">Open Auth Tab</a>
  <button id="confirm-btn">Confirm Action</button>
  <button id="prompt-btn">Prompt Name</button>
  <div id="dialog-result">NONE</div>
  <div style="height: 2200px;">Tall spacer</div>
  <div id="feed"></div>
  <div id="bottom-marker">BOTTOM</div>
  <script>
    async function showFiles(input) {
      const parts = [];
      for (const f of input.files) {
        parts.push(f.name + ":" + (await f.text()).trim());
      }
      document.getElementById("upload-result").textContent = parts.join("|");
    }
    document.getElementById("single-file").addEventListener("change", (e) => showFiles(e.target));
    document.getElementById("multi-file").addEventListener("change", (e) => showFiles(e.target));
    document.getElementById("confirm-btn").addEventListener("click", () => {
      const ok = window.confirm("Proceed with action?");
      document.getElementById("dialog-result").textContent = "CONFIRM:" + ok;
    });
    document.getElementById("prompt-btn").addEventListener("click", () => {
      const val = window.prompt("Your name?", "guest");
      document.getElementById("dialog-result").textContent = "PROMPT:" + val;
    });
    let feedLoaded = false;
    window.addEventListener("scroll", () => {
      const doc = document.scrollingElement || document.documentElement;
      if (!feedLoaded && window.scrollY + window.innerHeight >= doc.scrollHeight - 20) {
        feedLoaded = true;
        fetch("/feed/more").then(r => r.text()).then(txt => {
          const el = document.createElement("div");
          el.style.height = "1500px";
          el.textContent = txt;
          document.getElementById("feed").appendChild(el);
        });
      }
    });
  </script>
</body>
</html>"""

class H(http.server.BaseHTTPRequestHandler):
    def log_message(self, *a): pass
    def do_GET(self):
        if self.path == "/buggy":
            b = BUGGY_HTML.encode()
            self.send_response(200)
            self.send_header("Content-Type", "text/html; charset=utf-8")
            self.send_header("Content-Length", str(len(b)))
            self.end_headers()
            self.wfile.write(b)
        elif self.path == "/auth":
            cookie = self.headers.get("Cookie", "")
            status = "AUTHENTICATED" if "ixsession=authenticated" in cookie else "ANONYMOUS"
            b = AUTH_HTML.replace("__STATUS__", status).encode()
            self.send_response(200)
            self.send_header("Content-Type", "text/html; charset=utf-8")
            self.send_header("Content-Length", str(len(b)))
            self.end_headers()
            self.wfile.write(b)
        elif self.path == "/files":
            b = FILES_HTML.encode()
            self.send_response(200)
            self.send_header("Content-Type", "text/html; charset=utf-8")
            self.send_header("Content-Length", str(len(b)))
            self.end_headers()
            self.wfile.write(b)
        elif self.path == "/download/hello.txt":
            b = b"ixprobe-downloaded-content\n"
            self.send_response(200)
            self.send_header("Content-Type", "application/octet-stream")
            self.send_header("Content-Disposition", 'attachment; filename="hello.txt"')
            self.send_header("Content-Length", str(len(b)))
            self.end_headers()
            self.wfile.write(b)
        elif self.path == "/feed/more":
            time.sleep(0.15)
            b = b"MORE_FEED_ITEMS\n"
            self.send_response(200)
            self.send_header("Content-Type", "text/plain; charset=utf-8")
            self.send_header("Content-Length", str(len(b)))
            self.end_headers()
            self.wfile.write(b)
        elif self.path == "/download/slow.bin":
            total = 20 * 1024 * 1024
            chunk = b"x" * 16384
            self.send_response(200)
            self.send_header("Content-Type", "application/octet-stream")
            self.send_header("Content-Disposition", 'attachment; filename="slow.bin"')
            self.send_header("Content-Length", str(total))
            self.end_headers()
            sent = 0
            try:
                while sent < total:
                    self.wfile.write(chunk)
                    self.wfile.flush()
                    sent += len(chunk)
                    time.sleep(0.2)
            except (BrokenPipeError, ConnectionResetError):
                pass
        elif self.path == "/ax":
            b = b"""<!doctype html>
<html>
<head><title>AX Fixture</title></head>
<body style="margin: 20px;">
  <button id="hover-btn">Hover Me</button>
  <div id="hover-state">IDLE</div>
  <select id="country">
    <option value="DE">Germany</option>
    <option value="US">United States</option>
  </select>
  <input id="agree" type="checkbox" />
  <button id="start-async">Start Async</button>
  <div id="spinner">Loading...</div>
  <div id="toast-host"></div>
  <div style="margin-top: 40px;">
    <iframe id="child-frame" name="demo-frame" src="/frame" width="320" height="120" style="border: 4px solid #333;"></iframe>
  </div>
  <script>
    document.getElementById("hover-btn").addEventListener("mouseenter", () => {
      document.getElementById("hover-state").textContent = "HOVERED";
    });
    document.getElementById("start-async").addEventListener("click", () => {
      setTimeout(() => {
        document.getElementById("spinner").style.display = "none";
        const t = document.createElement("div");
        t.id = "ready-toast";
        t.textContent = "ASYNC_READY";
        document.getElementById("toast-host").appendChild(t);
      }, 250);
    });
  </script>
</body>
</html>"""
            self.send_response(200)
            self.send_header("Content-Type", "text/html; charset=utf-8")
            self.send_header("Content-Length", str(len(b)))
            self.end_headers()
            self.wfile.write(b)
        elif self.path == "/frame":
            b = b"""<!doctype html>
<html>
<body style="margin: 10px;">
  <button id="frame-btn">Click Inside Frame</button>
  <div id="frame-out">WAITING</div>
  <script>
    document.getElementById("frame-btn").addEventListener("click", () => {
      document.getElementById("frame-out").textContent = "FRAME_CLICKED";
    });
  </script>
</body>
</html>"""
            self.send_response(200)
            self.send_header("Content-Type", "text/html; charset=utf-8")
            self.send_header("Content-Length", str(len(b)))
            self.end_headers()
            self.wfile.write(b)
        elif self.path == "/render-probe":
            ua = self.headers.get("User-Agent", "")
            ch_ua = self.headers.get("Sec-CH-UA", "")
            accept_lang = self.headers.get("Accept-Language", "")
            b = f"""<!doctype html>
<html>
<head><title>Render Probe</title></head>
<body>
  <pre id="probe"></pre>
  <script>
    const brands = (navigator.userAgentData && navigator.userAgentData.brands)
      ? navigator.userAgentData.brands.map(x => x.brand).join(",")
      : "";
    const out = {{
      visibility: document.visibilityState,
      ua: navigator.userAgent,
      req_ua: {ua!r},
      req_ch_ua: {ch_ua!r},
      req_accept_lang: {accept_lang!r},
      lang: navigator.language,
      langs: Array.from(navigator.languages || []),
      brands: brands,
      tz: Intl.DateTimeFormat().resolvedOptions().timeZone
    }};
    document.getElementById("probe").textContent = JSON.stringify(out);
  </script>
  <p>{" ".join(["content"] * 60)}</p>
</body>
</html>""".encode()
            self.send_response(200)
            self.send_header("Content-Type", "text/html; charset=utf-8")
            self.send_header("Content-Length", str(len(b)))
            self.end_headers()
            self.wfile.write(b)
        elif self.path == "/gated":
            self.send_response(302)
            self.send_header("Location", "/login/?reason=lor2&dest=%2Fgated")
            self.end_headers()
        elif self.path.startswith("/login"):
            b = b"""<!doctype html>
<html>
<head><title>Log In</title></head>
<body>
  <h1>Account Access</h1>
  <form>
    <input name="user" type="text" />
    <input name="pass" type="password" />
    <button type="submit">Continue</button>
  </form>
  <p>""" + (b"login form boilerplate " * 20) + b"""</p>
</body>
</html>"""
            self.send_response(200)
            self.send_header("Content-Type", "text/html; charset=utf-8")
            self.send_header("Content-Length", str(len(b)))
            self.end_headers()
            self.wfile.write(b)
        elif self.path == "/api/fail":
            b = b'{"error":"invalid_input","fields":["email","password"],"pad":"' + (b'x' * 9000) + b'"}'
            self.send_response(422)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(b)))
            self.end_headers()
            self.wfile.write(b)
        else:
            self.send_response(404)
            self.end_headers()

srv = http.server.ThreadingHTTPServer(("127.0.0.1", 0), H)
with open(PORT_FILE, "w") as fh:
    fh.write(str(srv.server_port))
srv.serve_forever()
PY
SRV_PID=$!

i=0
while [ ! -s "$TMP/port" ] && [ "$i" -lt 50 ]; do sleep 0.1; i=$((i + 1)); done
PORT=$(cat "$TMP/port")
BASE="http://127.0.0.1:$PORT"

echo "1. Open buggy fixture and run deterministic check sieve..."
"$BIN" open "$BASE/buggy" --session live-bug >/dev/null
check_json=$("$BIN" check --session live-bug)
printf '%s\n' "$check_json" | jq -e '
  .ok == true
  and .result.passed == false
  and .result.summary.horizontal_overflow == true
  and .result.summary.broken_images >= 1
  and .result.summary.occluded_interactives >= 1
  and .result.summary.missing_labels >= 1
  and .result.summary.failed_requests >= 1
' >/dev/null
echo "   check sieve caught overflow, broken image, occlusion, missing label, and 404!"

echo "2. Snapshot, click #good-btn, verify compound error delta and network --id full body / --js..."
"$BIN" snapshot --session live-bug >/dev/null
click_json=$("$BIN" click "#good-btn" --session live-bug)
printf '%s\n' "$click_json" | jq -e '
  .ok == true
  and .result.delta.new_console_errors >= 1
  and .result.delta.new_failed_requests >= 1
' >/dev/null
fail_id=$(printf '%s\n' "$click_json" | jq -r '.result.delta.failed_request_previews[0].id')
net_detail=$("$BIN" network --id "$fail_id" --js '({err: json.error, n: json.fields.length, pad_len: json.pad.length})' --session live-bug)
printf '%s\n' "$net_detail" | jq -e '
  .ok == true
  and .result.status == 422
  and .result.response.body_truncated == true
  and (.result.response.body_path | type == "string")
  and .result.js_value.err == "invalid_input"
  and .result.js_value.n == 2
  and .result.js_value.pad_len == 9000
' >/dev/null
body_path=$(printf '%s\n' "$net_detail" | jq -r '.result.response.body_path')
[ -s "$body_path" ] && [ "$(jq -r '.error' "$body_path")" = "invalid_input" ]
echo "   compound delta + network --id full body artifact + --js query passed!"

echo "3. Inspect CSS & take annotated screenshot..."
inspect_json=$("$BIN" inspect "#blocked-btn" --session live-bug)
printf '%s\n' "$inspect_json" | jq -e '.ok == true and .result.element.tag == "button" and (.result.matched_rules | length) > 0' >/dev/null
shot_json=$("$BIN" screenshot --session live-bug --annotate --out "$TMP/live.png")
printf '%s\n' "$shot_json" | jq -e '.ok == true and .result.bytes > 1000 and .result.annotated == true' >/dev/null
echo "   inspect + annotated PNG screenshot ok!"

echo "4. Verify persistent profile preserves auth cookie across close/reopen..."
"$BIN" open "$BASE/auth" --session live-auth >/dev/null
"$BIN" click "#login-btn" --session live-auth >/dev/null
"$BIN" close --session live-auth >/dev/null
"$BIN" open "$BASE/auth" --session live-auth >/dev/null
status_text=$("$BIN" eval 'document.getElementById("status").textContent' --session live-auth | jq -r '.result.value')
[ "$status_text" = "AUTHENTICATED" ] || { echo "Expected AUTHENTICATED, got $status_text" >&2; exit 1; }
echo "   persistent profile preserved login cookie across restart!"

echo "5. Verify --ephemeral profile starts clean..."
"$BIN" open "$BASE/auth" --session live-ephem --ephemeral >/dev/null
ephem_text=$("$BIN" eval 'document.getElementById("status").textContent' --session live-ephem | jq -r '.result.value')
[ "$ephem_text" = "ANONYMOUS" ] || { echo "Expected ANONYMOUS, got $ephem_text" >&2; exit 1; }
echo "   ephemeral profile is clean!"

echo "6. Verify un-instrumented handoff, awaiting_user guard, headless-by-default resume, and open mode switch..."
handoff_json=$("$BIN" handoff --session live-auth --url "$BASE/auth" --reason "Smoke test")
printf '%s\n' "$handoff_json" | jq -e '
  .ok == true
  and .result.mode == "handoff"
  and .result.cdp_attached == false
  and .result.state == "awaiting_user"
  and .result.url == "'"$BASE"'/auth"
' >/dev/null
guard_json=$("$BIN" snapshot --session live-auth || true)
printf '%s\n' "$guard_json" | jq -e '
  .ok == false
  and .error.domain == "contract"
  and .error.code == "SESSION_AWAITING_USER"
  and (.next | contains("ixprobe resume --session live-auth"))
' >/dev/null
resume_json=$("$BIN" resume --session live-auth)
printf '%s\n' "$resume_json" | jq -e '
  .ok == true
  and .result.mode == "headless"
  and .result.state == "ready"
  and .result.url == "'"$BASE"'/auth"
' >/dev/null
headed_json=$("$BIN" open "$BASE/auth" --session live-auth --headed)
printf '%s\n' "$headed_json" | jq -e '.ok == true and .result.mode == "headed"' >/dev/null
back_headless_json=$("$BIN" open "$BASE/auth" --session live-auth --headless)
printf '%s\n' "$back_headless_json" | jq -e '.ok == true and .result.mode == "headless"' >/dev/null
echo "   handoff/guard/headless-resume/mode-switch all passed!"

echo "7. Verify live file upload (single & multi), file download, and rapid serve --stop && serve restart..."
printf 'alpha-body\n' > "$TMP/alpha.txt"
printf 'beta-body\n' > "$TMP/beta.txt"
"$BIN" open "$BASE/files" --session live-files >/dev/null
up_single=$("$BIN" upload "#single-file" "$TMP/alpha.txt" --session live-files)
printf '%s\n' "$up_single" | jq -e '.ok == true and .result.action == "upload" and .result.count == 1' >/dev/null
up_text=$("$BIN" eval 'document.getElementById("upload-result").textContent' --session live-files | jq -r '.result.value')
[ "$up_text" = "alpha.txt:alpha-body" ] || { echo "Expected alpha.txt:alpha-body, got $up_text" >&2; exit 1; }

up_multi=$("$BIN" upload "#multi-file" "$TMP/alpha.txt" "$TMP/beta.txt" --session live-files)
printf '%s\n' "$up_multi" | jq -e '.ok == true and .result.count == 2' >/dev/null
up_multi_text=$("$BIN" eval 'document.getElementById("upload-result").textContent' --session live-files | jq -r '.result.value')
[ "$up_multi_text" = "alpha.txt:alpha-body|beta.txt:beta-body" ] || { echo "Expected multi upload text, got $up_multi_text" >&2; exit 1; }

dl_click=$("$BIN" click "#dl-link" --session live-files)
printf '%s\n' "$dl_click" | jq -e '.ok == true' >/dev/null
dl_id=$(printf '%s\n' "$dl_click" | jq -r '.result.delta.download_previews[0].id // "d1"')
dl_json=$("$BIN" downloads --session live-files --id "$dl_id" --wait --out "$TMP/copied-hello.txt")
printf '%s\n' "$dl_json" | jq -e '
  .ok == true
  and .result.returned == 1
  and .result.entries[0].id == "'"$dl_id"'"
  and .result.entries[0].state == "completed"
  and .result.entries[0].filename == "hello.txt"
  and (.result.saved_to | endswith("copied-hello.txt"))
' >/dev/null
dl_body=$(cat "$TMP/copied-hello.txt")
[ "$dl_body" = "ixprobe-downloaded-content" ] || { echo "Unexpected download body: $dl_body" >&2; exit 1; }

slow_click=$("$BIN" click "#slow-dl-link" --session live-files)
slow_id=$(printf '%s\n' "$slow_click" | jq -r '.result.delta.download_previews[-1].id')
[ -n "$slow_id" ] && [ "$slow_id" != "null" ] || { echo "Expected slow download id in delta: $slow_click" >&2; exit 1; }
cancel_json=$("$BIN" downloads --session live-files --cancel "$slow_id")
printf '%s\n' "$cancel_json" | jq -e '
  .ok == true
  and .result.id == "'"$slow_id"'"
  and .result.canceled == true
  and .result.state == "canceled"
' >/dev/null

sc_mid=$("$BIN" scroll --y 600 --session live-files)
printf '%s\n' "$sc_mid" | jq -e '
  .ok == true
  and .result.position.y >= 500
  and .result.position.scroll_height > 2000
  and .result.position.grew == false
  and .result.position.at_top == false
  and .result.position.at_bottom == false
' >/dev/null
sc_grow=$("$BIN" scroll --y 5000 --session live-files)
printf '%s\n' "$sc_grow" | jq -e '
  .ok == true
  and .result.position.grew == true
  and .result.position.at_bottom == false
  and .result.position.scroll_height > .result.position.scroll_height_before
' >/dev/null
sc_end=$("$BIN" scroll --y 5000 --session live-files)
printf '%s\n' "$sc_end" | jq -e '
  .ok == true
  and .result.position.grew == false
  and .result.position.at_bottom == true
  and .result.position.y > 2000
' >/dev/null

dlg_c=$("$BIN" click "#confirm-btn" --session live-files)
printf '%s\n' "$dlg_c" | jq -e '
  .ok == true
  and .result.dialog_open.type == "confirm"
  and .result.dialog_open.message == "Proceed with action?"
' >/dev/null
dlg_guard=$("$BIN" snapshot --session live-files || true)
printf '%s\n' "$dlg_guard" | jq -e '.ok == false and .error.code == "DIALOG_OPEN"' >/dev/null
"$BIN" dialog accept --session live-files | jq -e '.ok == true and .result.accepted == true' >/dev/null
dlg_res=$("$BIN" eval 'document.getElementById("dialog-result").textContent' --session live-files | jq -r '.result.value')
[ "$dlg_res" = "CONFIRM:true" ] || { echo "Expected CONFIRM:true, got $dlg_res" >&2; exit 1; }

dlg_p=$("$BIN" click "#prompt-btn" --session live-files)
printf '%s\n' "$dlg_p" | jq -e '.ok == true and .result.dialog_open.type == "prompt"' >/dev/null
"$BIN" dialog accept --prompt-text "Ada" --session live-files | jq -e '.ok == true and .result.accepted == true' >/dev/null
dlg_pres=$("$BIN" eval 'document.getElementById("dialog-result").textContent' --session live-files | jq -r '.result.value')
[ "$dlg_pres" = "PROMPT:Ada" ] || { echo "Expected PROMPT:Ada, got $dlg_pres" >&2; exit 1; }

tab_click=$("$BIN" click "#blank-link" --session live-files)
printf '%s\n' "$tab_click" | jq -e '.ok == true and .result.delta.new_tabs >= 1' >/dev/null
new_tab_id=$(printf '%s\n' "$tab_click" | jq -r '.result.delta.tab_previews[-1].id')
"$BIN" tabs --session live-files | jq -e '.ok == true and .result.count == 2' >/dev/null
"$BIN" tab "$new_tab_id" --session live-files | jq -e '.ok == true and .result.tab.id == "'"$new_tab_id"'" and (.result.url | contains("/auth"))' >/dev/null
"$BIN" tab close --session live-files | jq -e '.ok == true and .result.closed_tab == "'"$new_tab_id"'" and .result.remaining_tabs == 1' >/dev/null

"$BIN" serve >/dev/null
"$BIN" render "$BASE/render-probe" --rendered-dom "$TMP/r-probe.html" --metadata "$TMP/m-probe.json" >/dev/null
jq -e '.classification == "content" and .headed == false and .session == null and .locale == "en-US" and .timezone == "UTC"' "$TMP/m-probe.json" >/dev/null
python3 - "$TMP/r-probe.html" <<'PY'
import html, json, re, sys
doc = open(sys.argv[1]).read()
m = re.search(r'<pre id="probe">(.*?)</pre>', doc, re.S)
assert m, f"missing probe output in {doc[:400]}"
data = json.loads(html.unescape(m.group(1)))
assert data["visibility"] == "visible", f"expected visible, got {data}"
assert "chrome/" in data["ua"].lower() and "headless" not in data["ua"].lower(), f"bad UA: {data}"
assert "chrome/" in data["req_ua"].lower() and "headless" not in data["req_ua"].lower(), f"bad req UA: {data}"
assert "chromium" in data["req_ch_ua"].lower() and "headless" not in data["req_ch_ua"].lower(), f"bad Sec-CH-UA: {data}"
assert "chromium" in data["brands"].lower() and "headless" not in data["brands"].lower(), f"bad userAgentData.brands: {data}"
assert data["tz"] == "UTC", f"expected UTC on ephemeral headless render, got {data}"
assert data["lang"] == "en-US", f"expected navigator.language=en-US on ephemeral headless render, got {data}"
assert data["req_accept_lang"].lower().startswith("en-us"), f"expected Accept-Language en-US, got {data}"
PY
"$BIN" open "$BASE/auth" --session live-render-sess >/dev/null
"$BIN" render "$BASE/render-probe" --session live-render-sess --rendered-dom "$TMP/r-sess-probe.html" --metadata "$TMP/m-sess-probe.json" >/dev/null
jq -e '.classification == "content" and .headed == false and .session == "live-render-sess" and .locale == "inherited" and .timezone == "inherited"' "$TMP/m-sess-probe.json" >/dev/null
python3 - "$TMP/r-sess-probe.html" <<'PY'
import html, json, re, sys
doc = open(sys.argv[1]).read()
m = re.search(r'<pre id="probe">(.*?)</pre>', doc, re.S)
assert m, f"missing probe output in {doc[:400]}"
data = json.loads(html.unescape(m.group(1)))
assert data["visibility"] == "visible", f"expected visible, got {data}"
assert "chrome/" in data["ua"].lower() and "headless" not in data["ua"].lower(), f"bad UA: {data}"
assert "chrome/" in data["req_ua"].lower() and "headless" not in data["req_ua"].lower(), f"bad req UA: {data}"
assert "chromium" in data["req_ch_ua"].lower() and "headless" not in data["req_ch_ua"].lower(), f"bad Sec-CH-UA: {data}"
assert "chromium" in data["brands"].lower() and "headless" not in data["brands"].lower(), f"bad userAgentData.brands: {data}"
PY
restored_vis=$("$BIN" eval 'document.visibilityState' --session live-render-sess | jq -r '.result.value')
[ "$restored_vis" = "visible" ] || { echo "Expected restored session tab visible, got $restored_vis" >&2; exit 1; }
"$BIN" close --session live-render-sess >/dev/null
gated_res=$("$BIN" render "$BASE/gated" --rendered-dom "$TMP/r-gated.html" --metadata "$TMP/m-gated.json")
printf '%s\n' "$gated_res" | jq -e '.ok == true and .result.classification == "login-wall" and (.next | contains("ixprobe handoff"))' >/dev/null
direct_login_res=$("$BIN" render "$BASE/login" --rendered-dom "$TMP/r-login.html" --metadata "$TMP/m-login.json")
printf '%s\n' "$direct_login_res" | jq -e '.ok == true and .result.classification == "content"' >/dev/null
"$BIN" serve --stop >/dev/null
"$BIN" serve >/dev/null
"$BIN" serve --status | jq -e '.ok == true and .result.host == true' >/dev/null
"$BIN" serve --stop >/dev/null
echo "   upload, download, and rapid serve --stop && serve restart all passed!"

echo "8. Verify hover, smart fill (<select> label & checkbox), wait, iframe switching/clicking, and media emulation..."
"$BIN" open "$BASE/ax" --session live-ax >/dev/null
"$BIN" hover "#hover-btn" --session live-ax | jq -e '.ok == true and .result.action == "hover"' >/dev/null
h_state=$("$BIN" eval 'document.getElementById("hover-state").textContent' --session live-ax | jq -r '.result.value')
[ "$h_state" = "HOVERED" ] || { echo "Expected HOVERED, got $h_state" >&2; exit 1; }

"$BIN" fill "#country" "United States" --session live-ax | jq -e '.ok == true' >/dev/null
sel_val=$("$BIN" eval 'document.getElementById("country").value' --session live-ax | jq -r '.result.value')
[ "$sel_val" = "US" ] || { echo "Expected US, got $sel_val" >&2; exit 1; }

"$BIN" fill "#agree" "true" --session live-ax | jq -e '.ok == true' >/dev/null
cb_val=$("$BIN" eval 'document.getElementById("agree").checked' --session live-ax | jq -r '.result.value')
[ "$cb_val" = "true" ] || { echo "Expected checkbox true, got $cb_val" >&2; exit 1; }

"$BIN" click "#start-async" --session live-ax >/dev/null
"$BIN" wait --selector "#ready-toast" --text "ASYNC_READY" --gone "#spinner" --timeout-ms 5000 --session live-ax | jq -e '.ok == true and .result.matched == true' >/dev/null

"$BIN" frames --session live-ax | jq -e '.ok == true and .result.count == 2 and .result.frames[1].id == "f1"' >/dev/null
"$BIN" frame f1 --session live-ax | jq -e '.ok == true and .result.active_frame == "f1"' >/dev/null
"$BIN" click "#frame-btn" --session live-ax | jq -e '.ok == true' >/dev/null
fr_out=$("$BIN" eval 'document.getElementById("frame-out").textContent' --session live-ax | jq -r '.result.value')
[ "$fr_out" = "FRAME_CLICKED" ] || { echo "Expected FRAME_CLICKED, got $fr_out" >&2; exit 1; }
"$BIN" frame main --session live-ax | jq -e '.ok == true and .result.active_frame == "main"' >/dev/null

"$BIN" emulate --color-scheme dark --reduced-motion reduce --session live-ax | jq -e '.ok == true and .result.color_scheme == "dark" and .result.reduced_motion == "reduce"' >/dev/null
em_ok=$("$BIN" eval 'window.matchMedia("(prefers-color-scheme: dark)").matches && window.matchMedia("(prefers-reduced-motion: reduce)").matches' --session live-ax | jq -r '.result.value')
[ "$em_ok" = "true" ] || { echo "Expected dark + reduced-motion matchMedia true, got $em_ok" >&2; exit 1; }
echo "   hover, smart fill, wait, iframe click, and dark/reduced-motion emulation all passed!"

echo "ALL LIVE CHROME SMOKE TESTS PASSED!"
