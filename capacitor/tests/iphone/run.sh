#!/bin/bash
# The iPhone test: Ultimate Morpion built for the simulator, installed, then SmokeTests.swift plays on it with real
# touches against the production server (the guest is kept across launches, an online game against a real opponent).
#
#   capacitor/tests/iphone/run.sh [SIM_UDID]     default: an available "iPhone 17" simulator (booted if needed)
#
# On a Mac with Xcode, or GitHub's macOS runner (.github/workflows/iphone-test.yml). Needs xcodegen
# (brew install xcodegen). Result bundle with screenshots: /tmp/morpion-iphone-test.xcresult. Exit code 0 = passed.
set -euo pipefail
HERE="$(cd "$(dirname "$0")" && pwd)"
CAP="$(cd "$HERE/../.." && pwd)"
DD=/tmp/morpion-iphone-dd
UDID="${1:-}"
if [ -z "$UDID" ]; then
  UDID=$(xcrun simctl list devices available -j | python3 -c '
import json, sys
devs = [d for rt, ds in json.load(sys.stdin)["devices"].items() if "iOS" in rt for d in ds]
pick = [d for d in devs if d["name"] == "iPhone 17"] or [d for d in devs if d["name"].startswith("iPhone")]
print(pick[-1]["udid"])')
fi
echo "[iphone] simulator $UDID: $(xcrun simctl list devices -j | python3 -c "import json,sys; print(next(rt.split('.')[-1] + ' ' + d['name'] for rt, ds in json.load(sys.stdin)['devices'].items() for d in ds if d['udid'] == '$UDID'))")"
xcrun simctl boot "$UDID" 2>/dev/null || true
xcrun simctl bootstatus "$UDID" -b > /dev/null

(cd "$CAP" && node embed.mjs && npx cap sync ios > /dev/null)
# This build talks: Capacitor's log and the page's console (silent in the builds people get)
python3 - "$CAP/ios/App/App/capacitor.config.json" <<'PY'
import json, sys
c = json.load(open(sys.argv[1])); c["loggingBehavior"] = "production"; json.dump(c, open(sys.argv[1], "w"), indent=2)
PY
# Built as the newest build there is (9999): an older number gets the game's "New update" window over the whole
# screen (src/AppVersions.elm), and the tests can't reach Play (16/12: test2 failed so, once the App Store had build 2)
xcodebuild -project "$CAP/ios/App/App.xcodeproj" -scheme App -configuration Release -sdk iphonesimulator \
  -destination "id=$UDID" -derivedDataPath "$DD" CODE_SIGNING_ALLOWED=NO CURRENT_PROJECT_VERSION=9999 -quiet build
xcrun simctl terminate "$UDID" app.charlon.morpion 2>/dev/null || true
xcrun simctl install "$UDID" "$DD/Build/Products/Release-iphonesimulator/App.app"
echo "[iphone] app installed"

# The app opened with its console in LOG, and left open; `heard LOG PATTERN SECONDS` waits for a line of it
open_app() {  # LOG [the app's arguments]
  local log=$1; shift; : > "$log"
  xcrun simctl launch --console-pty --terminate-running-process "$UDID" app.charlon.morpion "$@" > "$log" 2>&1 < /dev/null &
  CONSOLE=$!
}
heard() { for i in $(seq "$3"); do grep -q -E "$2" "$1" && return 0; sleep 1; done; return 1; }
told() { tr -d '\r\000' < "$1" | grep -a -E "Loading app|WebView|OfflineGame|\[copy\]|\] connected|rror" | cut -c1-220 | uniq | head -25 | sed "s/^/[iphone] $2: /" || true; }
# The same, counting only what the app's own copy says once it shows
copy_heard() { for i in $(seq "$3"); do sed -n '/\[OfflineGame\]/,$p' "$1" | grep -q -E "$2" && return 0; sleep 1; done; return 1; }
status=0

# With internet, the site's own page and never the app's copy
ONLINE=/tmp/morpion-iphone-online.log
open_app $ONLINE
heard $ONLINE "\] connected" 90 || { echo "[iphone] FAIL: opened with internet, the page never connected"; status=1; }
told $ONLINE "opened with internet"
if grep -q OfflineGame $ONLINE; then echo "[iphone] FAIL: the app showed its own copy although the site answers"; status=1; fi
xcrun simctl terminate "$UDID" app.charlon.morpion 2>/dev/null || true
# The copy itself, with the network on: it must find the server
OWN=/tmp/morpion-iphone-own.log
open_app $OWN -MorpionOwnCopy 10
if copy_heard $OWN "\] connected" 60; then echo "[iphone] the copy, network on: connected"
else echo "[iphone] FAIL: the copy does not connect, although the network never went away"; status=1; fi
told $OWN "the copy, network on"
xcrun simctl terminate "$UDID" app.charlon.morpion 2>/dev/null || true
# Shown while the site's page is still on its way (a slow network): that page's interruption is no reason for
# « No connection » to take the copy's place (it did on GitHub on 26/12/2026). The moment depends on the machine and the
# network, so several are tried until one interrupts the page.
CAUGHT=
for moment in 0.2 0.4 0.1 0.6 0.3 0.8 0.5 1.1 0.7 1.5; do
  # A log for each try: the app just closed still writes the end of its own over a shared one
  EARLY=/tmp/morpion-iphone-early-$moment.log
  xcrun simctl terminate "$UDID" app.charlon.morpion 2>/dev/null || true
  sleep 1
  open_app $EARLY -MorpionOwnCopy $moment
  heard $EARLY "OfflineGame" 40 || true
  sleep 2
  if grep -q -E "error -999" $EARLY; then CAUGHT=$moment; break; fi
done
if [ -z "$CAUGHT" ]; then echo "[iphone] note: the copy never interrupted the site's page, that case is not tested this time"
elif copy_heard $EARLY "\] connected" 60; then echo "[iphone] the copy, interrupting the site's page ($CAUGHT s after the opening): stays and connects"
else echo "[iphone] FAIL: the copy, interrupting the site's page ($CAUGHT s after the opening), does not connect"; status=1; fi
told $EARLY "the copy, interrupting the site"
xcrun simctl terminate "$UDID" app.charlon.morpion 2>/dev/null || true

P=/tmp/morpion-iphone-proj
rm -rf "$P" /tmp/morpion-iphone-test.xcresult && mkdir -p "$P"
cp "$HERE/project.yml" "$HERE/SmokeTests.swift" "$P/"
(cd "$P" && xcodegen generate --spec project.yml --project . > /dev/null)
: "${COPY_ONLY:=false}"  # true: only the app's own copy (a short run, while working on it)
[ "$COPY_ONLY" = true ] || xcodebuild test -project "$P/MorpionSmoke.xcodeproj" -scheme MorpionSmoke -destination "id=$UDID" \
  -derivedDataPath "$DD-tests" -resultBundlePath /tmp/morpion-iphone-test.xcresult CODE_SIGNING_ALLOWED=NO \
  -skip-testing:MorpionSmoke/SmokeTests/testOfflineGameOpens \
  -skip-testing:MorpionSmoke/SmokeTests/testServerIsBack 2>&1 |
  grep -E "Test Case|error:|XCTAssert|failed|passed|\*\* TEST" || true

# Without internet, as in airplane mode: the runner's way out is taken away for the time of the tests (only on GitHub's
# runner, CI; given back whatever happens, and after 5 minutes at the latest: GitHub gives up on a silent runner).
offline_test() {  # NAME TEST: its result goes to /tmp/morpion-iphone-NAME.xcresult
  rm -rf "/tmp/morpion-iphone-$1.xcresult"
  xcodebuild test-without-building -project "$P/MorpionSmoke.xcodeproj" -scheme MorpionSmoke -destination "id=$UDID" \
    -derivedDataPath "$DD-tests" -resultBundlePath "/tmp/morpion-iphone-$1.xcresult" CODE_SIGNING_ALLOWED=NO \
    -only-testing:"MorpionSmoke/SmokeTests/$2" > "/tmp/morpion-iphone-$1.log" 2>&1 || true
  grep -E "Test Case|error:|XCTAssert|failed|passed|\*\* TEST" "/tmp/morpion-iphone-$1.log" || true
}
fresh_app() {
  xcrun simctl terminate "$UDID" app.charlon.morpion 2>/dev/null || true
  xcrun simctl uninstall "$UDID" app.charlon.morpion
  xcrun simctl install "$UDID" "$DD/Build/Products/Release-iphonesimulator/App.app"
}
RESULTS=test; [ "$COPY_ONLY" = true ] && RESULTS=
if [ "${CI:-}" = true ]; then
  # The network service is switched off as in the Mac's settings, so that iOS is told, as in airplane mode
  CARD=$(route -n get default | awk '/interface:/ {print $2}')
  SERVICE=$(networksetup -listnetworkserviceorder | awk -v d="Device: $CARD)" 'index($0, d) {print before} {before = $0}' | sed 's/^([0-9*]*) //')
  [ -n "$SERVICE" ] || { echo "[iphone] no network service for « $CARD »"; networksetup -listnetworkserviceorder; exit 1; }
  network_back() { sudo networksetup -setnetworkserviceenabled "$SERVICE" on > /dev/null 2>&1 || true; }
  trap network_back EXIT
  (sleep 300; network_back) > /dev/null 2>&1 &
  sudo networksetup -setnetworkserviceenabled "$SERVICE" off
  sleep 3
  curl -s -o /dev/null --max-time 5 https://morpion.lamdera.app/ && { echo "[iphone] the site still answers: nothing to test offline"; exit 1; }
  echo "[iphone] network cut ($SERVICE, $CARD)"
  if [ "$COPY_ONLY" != true ]; then
    RESULTS="$RESULTS offline first back"
    offline_test offline testOfflineGameOpens
    fresh_app
    offline_test first testOfflineGameOpens
  fi
  fresh_app
  # Never opened before, without internet; the network comes back while it is open
  BACK=/tmp/morpion-iphone-reopen.log
  open_app $BACK
  heard $BACK "OfflineGame" 40 || { echo "[iphone] FAIL: without internet, the app did not turn to its own copy"; status=1; }
  sleep 10
  network_back
  until curl -s -o /dev/null --max-time 5 https://morpion.lamdera.app/; do sleep 1; done
  echo "[iphone] network back"
  t=$SECONDS
  if copy_heard $BACK "\] connected" 60; then echo "[iphone] the copy found the server again after $((SECONDS - t)) s"
  else echo "[iphone] FAIL: the network is back, the copy did not connect"; status=1; fi
  told $BACK "network cut then back"
  if [ "$COPY_ONLY" != true ]; then
    offline_test back testServerIsBack
    kill -0 $CONSOLE 2>/dev/null || { echo "[iphone] FAIL: the app was closed meanwhile, its return proves nothing"; status=1; }
  fi
  # The same app closed and opened again: the site's page. If that fails too, iOS itself has not seen the network return
  AGAIN=/tmp/morpion-iphone-again.log
  open_app $AGAIN
  heard $AGAIN "\] connected" 60 || { echo "[iphone] FAIL: opened again with the network back, the page never connected"; status=1; }
  told $AGAIN "opened again"
  xcrun simctl terminate "$UDID" app.charlon.morpion 2>/dev/null || true
fi
rm -rf /tmp/morpion-iphone-shots && mkdir -p /tmp/morpion-iphone-shots
for result in $RESULTS; do
  R=/tmp/morpion-iphone-$result.xcresult
  D=/tmp/morpion-iphone-shots/$result; mkdir -p "$D"
  [ -e "$R" ] || { echo "[iphone] $result: no result"; status=1; continue; }
  xcrun xcresulttool export attachments --path "$R" --output-path "$D" > /dev/null 2>&1 || true
  xcrun xcresulttool get test-results summary --path "$R" 2>/dev/null |
    python3 -c 'import json,sys; r=json.load(sys.stdin); print("[iphone]", sys.argv[1], r["result"], r.get("passedTests"), "passed,", r.get("failedTests"), "failed"); sys.exit(0 if r["result"]=="Passed" and r.get("passedTests") else 1)' $result || status=1
done
exit $status
