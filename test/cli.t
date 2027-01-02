Offline end-to-end tests for ixprobe CLI, per-session daemon, RFC 6455 CDP
WebSocket client, accessibility refs, compound action deltas, CSS inspection,
deterministic checks, annotated screenshots, and handoff/resume.

  $ ixprobe about
  {"ok":true,"result":{"name":"ixprobe","version":"0.3.3"}}

Missing session returns a typed contract error with a next command:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe status --session missing
  {"ok":false,"error":{"domain":"contract","code":"SESSION_NOT_RUNNING","message":"Session \"missing\" is not running."},"next":"ixprobe open <url> --session missing"}
  [1]

Invalid session slugs and conflicting profile flags fail closed:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe open http://localhost:5173 --session Bad_Name
  {"ok":false,"error":{"domain":"contract","code":"INVALID_SESSION","message":"Session name must start and end with [a-z0-9]."}}
  [1]

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe open http://localhost:5173 --ephemeral --profile-dir /tmp/x
  {"ok":false,"error":{"domain":"contract","code":"CONFLICTING_PROFILE_FLAGS","message":"Specify at most one of --ephemeral and --profile-dir."}}
  [1]

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe open http://localhost:5173 --headed --headless
  {"ok":false,"error":{"domain":"contract","code":"CONFLICTING_MODE_FLAGS","message":"Specify at most one of --headed and --headless."}}
  [1]

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe resume --headed --headless
  {"ok":false,"error":{"domain":"contract","code":"CONFLICTING_MODE_FLAGS","message":"Specify at most one of --headed and --headless."}}
  [1]

Unwritable state directory returns a typed environment error (no stack trace):

  $ mkdir -p ro_state && chmod 0555 ro_state
  $ IXPROBE_STATE_DIR="$PWD/ro_state" ixprobe open http://localhost:5173 --session ro-test | jq -c '{ok, domain: .error.domain, code: .error.code, has_next: (.next | contains("ixprobe serve"))}'
  {"ok":false,"domain":"environment","code":"STATE_DIR_UNWRITABLE","has_next":true}
  $ chmod 0755 ro_state && rmdir ro_state

Start the offline mock CDP server:

  $ MOCK_CDP_LOG="$PWD/cdp.log" ./mock_cdp.exe mock.port &
  $ MOCK_PID=$!
  $ trap 'IXPROBE_STATE_DIR="$PWD/state" ixprobe close --session demo >/dev/null 2>&1 || true; kill "$MOCK_PID" 2>/dev/null || true' EXIT
  $ i=0; while [ ! -s mock.port ] && [ "$i" -lt 50 ]; do sleep 0.1; i=$((i + 1)); done
  $ PORT=$(cat mock.port)

Open a page via --cdp, capture a snapshot, click e2 and verify compound console
and network error deltas:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe open http://localhost:5173/app --session demo --cdp "http://127.0.0.1:$PORT" | jq -c '{ok, action: .result.action, url: .result.url, mode: .result.mode}'
  {"ok":true,"action":"open","url":"http://localhost:5173/app","mode":"attached"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe snapshot --session demo | jq -r '.result.snapshot'
  URL: http://localhost:5173/app
  Title: Mock Page
  Errors: console=0 page=0 network_failed=0
  
  - heading "Demo Dashboard" [ref=e1] [level=1]
  - button "Save" [ref=e2]
  

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe click e2 --session demo | jq -c '{ok, action: .result.action, target: .result.target, errs: .result.delta.new_console_errors, failed_reqs: .result.delta.new_failed_requests}'
  {"ok":true,"action":"click","target":"e2","errs":1,"failed_reqs":1}

Hover, wait, frames/frame, and emulate work cleanly:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe hover e2 --session demo | jq -c '{ok, action: .result.action, target: .result.target}'
  {"ok":true,"action":"hover","target":"e2"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe wait --selector ".toast" --text "Saved" --session demo | jq -c '{ok, action: .result.action, matched: .result.matched}'
  {"ok":true,"action":"wait","matched":true}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe wait --session demo | jq -c '{ok, domain: .error.domain, code: .error.code}'
  {"ok":false,"domain":"contract","code":"MISSING_WAIT_CONDITION"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe frames --session demo | jq -c '{ok, count: .result.count, active: .result.active_frame, ids: [.result.frames[].id]}'
  {"ok":true,"count":2,"active":"main","ids":["main","f1"]}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe frame f1 --session demo | jq -c '{ok, active: .result.active_frame, name: .result.name}'
  {"ok":true,"active":"f1","name":"storybook-preview"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe frame main --session demo | jq -c '{ok, active: .result.active_frame, is_main: .result.is_main}'
  {"ok":true,"active":"main","is_main":true}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe emulate --color-scheme dark --reduced-motion reduce --session demo | jq -c '{ok, cs: .result.color_scheme, rm: .result.reduced_motion}'
  {"ok":true,"cs":"dark","rm":"reduce"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe emulate --color-scheme neon --session demo | jq -c '{ok, domain: .error.domain, code: .error.code}'
  {"ok":false,"domain":"contract","code":"INVALID_COLOR_SCHEME"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe snapshot --session demo >/dev/null

Scroll reports post-settle scroll position, growth, and boundary flags:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe scroll --y 600 --session demo | jq -c '{ok, action: .result.action, y: .result.position.y, sh: .result.position.scroll_height, before: .result.position.scroll_height_before, grew: .result.position.grew, at_top: .result.position.at_top, at_bottom: .result.position.at_bottom}'
  {"ok":true,"action":"scroll","y":600,"sh":3200,"before":2400,"grew":true,"at_top":false,"at_bottom":false}

JavaScript dialogs do not deadlock actions; subsequent commands fail fast with DIALOG_OPEN until `ixprobe dialog` handles them:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe click "#confirm-btn" --session demo | jq -c '{ok, action: .result.action, dlg_type: .result.dialog_open.type, dlg_msg: .result.dialog_open.message, has_next: (.next | contains("ixprobe dialog accept"))}'
  {"ok":true,"action":"click","dlg_type":"confirm","dlg_msg":"Delete item?","has_next":true}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe snapshot --session demo | jq -c '{ok, domain: .error.domain, code: .error.code, has_next: (.next | contains("ixprobe dialog accept"))}'
  {"ok":false,"domain":"contract","code":"DIALOG_OPEN","has_next":true}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe dialog accept --session demo | jq -c '{ok, action: .result.action, accepted: .result.accepted, dlg_type: .result.dialog_type, msg: .result.message}'
  {"ok":true,"action":"dialog","accepted":true,"dlg_type":"confirm","msg":"Delete item?"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe dialog accept --session demo | jq -c '{ok, domain: .error.domain, code: .error.code}'
  {"ok":false,"domain":"contract","code":"NO_DIALOG_OPEN"}

Unknown refs return a contract error pointing back to snapshot:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe click e99 --session demo | jq -c '{ok, domain: .error.domain, code: .error.code, next}'
  {"ok":false,"domain":"contract","code":"UNKNOWN_REF","next":"ixprobe snapshot --session demo"}

Inspect returns element geometry, computed styles, and matched CSS rules:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe inspect e2 --session demo | jq -c '{ok, tag: .result.element.tag, rule: .result.matched_rules[0].selector}'
  {"ok":true,"tag":"button","rule":".btn-primary"}

Check surfaces console errors and failed network requests deterministically:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe check --session demo | jq -c '{ok, passed: .result.passed, summary: .result.summary}'
  {"ok":true,"passed":false,"summary":{"console_errors":1,"page_errors":0,"failed_requests":1,"horizontal_overflow":false,"broken_images":0,"occluded_interactives":0,"zero_size_interactives":0,"missing_labels":0}}

Console and network support --since-last incremental inspection:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe console --level error --since-last --session demo | jq -c '{ok, returned: .result.returned, first: .result.entries[0].text}'
  {"ok":true,"returned":1,"first":"Save handler threw TypeError"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe console --level error --since-last --session demo | jq -c '{ok, returned: .result.returned}'
  {"ok":true,"returned":0}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe network --failed --since-last --session demo | jq -c '{ok, returned: .result.returned, id: .result.entries[0].id, status: .result.entries[0].status}'
  {"ok":true,"returned":1,"id":"n2","status":500}

Network --id inspects headers (redacting secrets), request payload, full response body (--out), and --js extraction:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe network --id n2 --out "$PWD/net-body.json" --js 'json.fields' --session demo | jq -c '{ok, id: .result.id, auth: .result.request.headers.Authorization, post: .result.request.post_data, js: .result.js_value, saved_ok: (.result.response.body_path | endswith("net-body.json"))}'
  {"ok":true,"id":"n2","auth":"[redacted]","post":"{\"email\":\"bad\"}","js":["email","name"],"saved_ok":true}

  $ cat "$PWD/net-body.json"
  {"error":"validation_failed","fields":["email","name"],"count":2}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe network --id n99 --session demo | jq -c '{ok, domain: .error.domain, code: .error.code}'
  {"ok":false,"domain":"contract","code":"UNKNOWN_NETWORK_ID"}

Screenshot writes a PNG file with SHA-256 and supports --annotate:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe screenshot --session demo --annotate --out "$PWD/shot.png" | jq -c '{ok, bytes_ok: (.result.bytes > 0), sha_ok: (.result.sha256 | test("^[0-9a-f]{64}$")), annotated: .result.annotated, refs: .result.annotated_refs}'
  {"ok":true,"bytes_ok":true,"sha_ok":true,"annotated":true,"refs":2}

  $ test -s "$PWD/shot.png"

Upload attaches local files to <input type="file"> and rejects invalid targets/paths:

  $ printf 'hello upload\n' > "$PWD/sample.txt"
  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe upload "#file-input" "$PWD/missing.txt" --session demo | jq -c '{ok, domain: .error.domain, code: .error.code}'
  {"ok":false,"domain":"contract","code":"FILE_NOT_FOUND"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe upload e2 "$PWD/sample.txt" --session demo | jq -c '{ok, domain: .error.domain, code: .error.code}'
  {"ok":false,"domain":"contract","code":"NOT_A_FILE_INPUT"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe upload "#file-input" "$PWD/sample.txt" --session demo | jq -c '{ok, action: .result.action, target: .result.target, count: .result.count}'
  {"ok":true,"action":"upload","target":"#file-input","count":1}

Downloads appear in action deltas with short IDs, support multi-file directory export, --id lookup, and --cancel:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe click "#download-btn" --session demo | jq -c '{ok, new_dls: .result.delta.new_downloads, id: .result.delta.download_previews[0].id, name: .result.delta.download_previews[0].filename, state: .result.delta.download_previews[0].state}'
  {"ok":true,"new_dls":1,"id":"d1","name":"report.csv","state":"completed"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe downloads --session demo --id d1 --out "$PWD/exported.csv" | jq -c '{ok, id: .result.entries[0].id, name: .result.entries[0].filename, saved_ok: (.result.saved_to | endswith("exported.csv"))}'
  {"ok":true,"id":"d1","name":"report.csv","saved_ok":true}

  $ cat "$PWD/exported.csv"
  col1,col2
  1,2

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe downloads --session demo --since-last | jq -c '{ok, returned: .result.returned}'
  {"ok":true,"returned":1}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe downloads --session demo --since-last | jq -c '{ok, returned: .result.returned}'
  {"ok":true,"returned":0}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe click "#multi-download-btn" --session demo | jq -c '{ok, new_dls: .result.delta.new_downloads, ids: [.result.delta.download_previews[].id]}'
  {"ok":true,"new_dls":2,"ids":["d2","d3"]}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe downloads --session demo --since-last --wait --count 2 --out "$PWD/multi_out/" | jq -c '{ok, returned: .result.returned, saved_count: (.result.saved_files | length)}'
  {"ok":true,"returned":2,"saved_count":2}

  $ test -s "$PWD/multi_out/part1.csv" && test -s "$PWD/multi_out/part2.csv"

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe click "#slow-download-btn" --session demo | jq -c '{ok, id: .result.delta.download_previews[0].id, state: .result.delta.download_previews[0].state}'
  {"ok":true,"id":"d4","state":"inProgress"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe downloads --session demo --cancel d4 | jq -c '{ok, id: .result.id, state: .result.state, canceled: .result.canceled}'
  {"ok":true,"id":"d4","state":"canceled","canceled":true}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe downloads --session demo --id d99 | jq -c '{ok, domain: .error.domain, code: .error.code}'
  {"ok":false,"domain":"contract","code":"UNKNOWN_DOWNLOAD_ID"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe downloads --session demo --cancel d4 --out "$PWD/x" | jq -c '{ok, domain: .error.domain, code: .error.code}'
  {"ok":false,"domain":"contract","code":"CONFLICTING_DOWNLOAD_FLAGS"}

Popup tabs appear in action deltas and can be listed, switched, created, and closed:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe click "#blank-link" --session demo | jq -c '{ok, new_tabs: .result.delta.new_tabs, tab_id: .result.delta.tab_previews[0].id, tab_url: .result.delta.tab_previews[0].url}'
  {"ok":true,"new_tabs":1,"tab_id":"t2","tab_url":"http://localhost:5173/popup"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe tabs --session demo | jq -c '{ok, count: .result.count, active: .result.active_tab, ids: [.result.tabs[].id]}'
  {"ok":true,"count":2,"active":"t1","ids":["t1","t2"]}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe tab t2 --session demo | jq -c '{ok, action: .result.action, id: .result.tab.id, active: .result.tab.active}'
  {"ok":true,"action":"tab_switch","id":"t2","active":true}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe tab close --session demo | jq -c '{ok, closed: .result.closed_tab, rem: .result.remaining_tabs, back_to: .result.active_tab.id}'
  {"ok":true,"closed":"t2","rem":1,"back_to":"t1"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe tab close --session demo | jq -c '{ok, domain: .error.domain, code: .error.code}'
  {"ok":false,"domain":"contract","code":"LAST_TAB"}

Handoff and resume transition session state cleanly:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe handoff --session demo --url http://localhost:5173/login --reason "Sign in required" | jq -c '{ok, state: .result.state, url: .result.url, has_next: (.next | contains("ixprobe resume --session demo"))}'
  {"ok":true,"state":"awaiting_user","url":"http://localhost:5173/login","has_next":true}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe resume --session demo | jq -c '{ok, state: .result.state, url: .result.url}'
  {"ok":true,"state":"ready","url":"http://localhost:5173/login"}

Close stops the session daemon cleanly:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe close --session demo
  {"ok":true,"result":{"session":"demo","closed":true}}

Multi-session host daemon (`ixprobe serve`) multiplexes arbitrary --session names:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe serve --cdp "http://127.0.0.1:$PORT" | jq -c '{ok, host: .result.host, stay_alive: .result.stay_alive}'
  {"ok":true,"host":true,"stay_alive":true}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe open http://localhost:5173/app --session alpha | jq -c '{ok, action: .result.action, session: .result.session}'
  {"ok":true,"action":"open","session":"alpha"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe open http://localhost:5173/app --session beta | jq -c '{ok, action: .result.action, session: .result.session}'
  {"ok":true,"action":"open","session":"beta"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe serve --status | jq -c '{ok, active: .result.active_sessions, names: [.result.sessions[].session]}'
  {"ok":true,"active":2,"names":["alpha","beta"]}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe close --session alpha | jq -c '{ok, closed: .result.closed, kept: .result.daemon_kept_alive}'
  {"ok":true,"closed":true,"kept":true}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe status --session alpha | jq -c '{ok, code: .error.code}'
  {"ok":false,"code":"SESSION_NOT_RUNNING"}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe status --session beta | jq -c '{ok, session: .result.session, mode: .result.mode}'
  {"ok":true,"session":"beta","mode":"attached"}

Render works ephemerally, with --session, and enforces --public-only SSRF guard:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe render http://127.0.0.1:8080 --rendered-dom "$PWD/r1.html" --metadata "$PWD/m1.json" --public-only | jq -c '{ok, domain: .error.domain, code: .error.code}'
  {"ok":false,"domain":"contract","code":"INVALID_URL"}

  $ : > "$PWD/cdp.log"
  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe render http://localhost:5173/article --rendered-dom "$PWD/r-ephem.html" --raw-response "$PWD/raw-ephem.html" --metadata "$PWD/m-ephem.json" --block-media | jq -c '{ok, status: .result.status, cls: .result.classification, session: .result.session, raw_ok: (.result.raw_response != null)}'
  {"ok":true,"status":200,"cls":"content","session":null,"raw_ok":true}

  $ jq -c '{status, classification, chromium_version, headed, session, locale, timezone}' "$PWD/m-ephem.json"
  {"status":200,"classification":"content","chromium_version":"Chrome/136.0.0.0","headed":false,"session":null,"locale":"en-US","timezone":"UTC"}

  $ jq -s -c '{activated: any(.method == "Target.activateTarget"), ua_meta_ok: any(.method == "Emulation.setUserAgentOverride" and .params.acceptLanguage == "en-US,en" and (.params.userAgentMetadata.brands | length) == 3 and (.params.userAgentMetadata.fullVersionList | length) == 3 and .params.userAgentMetadata.mobile == false and .params.userAgentMetadata.wow64 == false and ((.params | tostring | ascii_downcase | contains("headless")) | not)), locale_set: any(.method == "Emulation.setLocaleOverride" and .params.locale == "en-US"), tz_set: any(.method == "Emulation.setTimezoneOverride" and .params.timezoneId == "UTC")}' "$PWD/cdp.log"
  {"activated":true,"ua_meta_ok":true,"locale_set":true,"tz_set":true}

  $ : > "$PWD/cdp.log"
  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe render http://localhost:5173/article --session beta --rendered-dom "$PWD/r-sess.html" --metadata "$PWD/m-sess.json" | jq -c '{ok, status: .result.status, cls: .result.classification, session: .result.session}'
  {"ok":true,"status":200,"cls":"content","session":"beta"}

  $ jq -c '{headed, session, locale, timezone}' "$PWD/m-sess.json"
  {"headed":true,"session":"beta","locale":"inherited","timezone":"inherited"}

  $ jq -s -c '{activated_temp: any(.method == "Target.activateTarget" and .params.targetId != "target-1"), restored_active: any(.method == "Target.activateTarget" and .params.targetId == "target-1"), locale_set: any(.method == "Emulation.setLocaleOverride"), tz_set: any(.method == "Emulation.setTimezoneOverride")}' "$PWD/cdp.log"
  {"activated_temp":true,"restored_active":true,"locale_set":false,"tz_set":false}

  $ : > "$PWD/cdp.log"
  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe render http://localhost:5173/article --headed --rendered-dom "$PWD/r-headed.html" --metadata "$PWD/m-headed.json" | jq -c '{ok, status: .result.status, cls: .result.classification, headed: .result.headed, session: .result.session}'
  {"ok":true,"status":200,"cls":"content","headed":true,"session":null}

  $ jq -c '{headed, session, locale, timezone}' "$PWD/m-headed.json"
  {"headed":true,"session":null,"locale":"inherited","timezone":"inherited"}

  $ jq -s -c '{activated: any(.method == "Target.activateTarget"), ua_set: any(.method == "Emulation.setUserAgentOverride"), locale_set: any(.method == "Emulation.setLocaleOverride"), tz_set: any(.method == "Emulation.setTimezoneOverride")}' "$PWD/cdp.log"
  {"activated":true,"ua_set":false,"locale_set":false,"tz_set":false}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe render http://localhost:5173/private-redirect --rendered-dom "$PWD/r-login.html" --metadata "$PWD/m-login.json" | jq -c '{ok, cls: .result.classification, final_url: .result.final_url, has_handoff: (.next | contains("ixprobe handoff"))}'
  {"ok":true,"cls":"login-wall","final_url":"http://localhost:5173/login/?reason=lor2&dest=%2Fprivate-redirect","has_handoff":true}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe serve --stop | jq -c '{ok, host: .result.host, stopped: .result.stopped}'
  {"ok":true,"host":true,"stopped":true}

Immediate restart after `serve --stop` succeeds without a lock race:

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe serve --cdp "http://127.0.0.1:$PORT" | jq -c '{ok, host: .result.host, stay_alive: .result.stay_alive}'
  {"ok":true,"host":true,"stay_alive":true}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe serve --stop | jq -c '{ok, host: .result.host, stopped: .result.stopped}'
  {"ok":true,"host":true,"stopped":true}

  $ IXPROBE_STATE_DIR="$PWD/state" ixprobe serve --status | jq -c '{ok, code: .error.code}'
  {"ok":false,"code":"HOST_NOT_RUNNING"}

  $ kill "$MOCK_PID" 2>/dev/null || true
