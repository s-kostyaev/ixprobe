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
  [ -n "${SRV_PID:-}" ] && kill "$SRV_PID" 2>/dev/null || true
  rm -rf "$TMP"
}
trap cleanup EXIT

python3 - "$TMP/port" <<'PY' &
import http.server, sys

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

echo "2. Snapshot, click #good-btn, verify compound error delta..."
"$BIN" snapshot --session live-bug >/dev/null
click_json=$("$BIN" click "#good-btn" --session live-bug)
printf '%s\n' "$click_json" | jq -e '
  .ok == true
  and .result.delta.new_console_errors >= 1
  and .result.delta.new_failed_requests >= 1
' >/dev/null
echo "   compound delta captured console.error and 404 fetch!"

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

echo "ALL LIVE CHROME SMOKE TESTS PASSED!"
