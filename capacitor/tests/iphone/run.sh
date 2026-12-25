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

(cd "$CAP" && npx cap sync ios > /dev/null)
# Built as the newest build there is (9999): an older number gets the game's "New update" window over the whole
# screen (src/AppVersions.elm), and the tests can't reach Play (16/12: test2 failed so, once the App Store had build 2)
xcodebuild -project "$CAP/ios/App/App.xcodeproj" -scheme App -configuration Release -sdk iphonesimulator \
  -destination "id=$UDID" -derivedDataPath "$DD" CODE_SIGNING_ALLOWED=NO CURRENT_PROJECT_VERSION=9999 -quiet build
xcrun simctl terminate "$UDID" app.charlon.morpion 2>/dev/null || true
xcrun simctl install "$UDID" "$DD/Build/Products/Release-iphonesimulator/App.app"
echo "[iphone] app installed"

P=/tmp/morpion-iphone-proj
rm -rf "$P" /tmp/morpion-iphone-test.xcresult && mkdir -p "$P"
cp "$HERE/project.yml" "$HERE/SmokeTests.swift" "$P/"
(cd "$P" && xcodegen generate --spec project.yml --project . > /dev/null)
xcodebuild test -project "$P/MorpionSmoke.xcodeproj" -scheme MorpionSmoke -destination "id=$UDID" \
  -derivedDataPath "$DD-tests" -resultBundlePath /tmp/morpion-iphone-test.xcresult CODE_SIGNING_ALLOWED=NO \
  -skip-testing:MorpionSmoke/SmokeTests/testOfflineGameOpens 2>&1 |
  grep -E "Test Case|error:|XCTAssert|failed|passed|\*\* TEST" || true

# Without the site: its name leads to this machine, where nothing answers. Only on GitHub's runner (CI), whose
# /etc/hosts may be changed; the first tests have opened the app, so its service worker has kept the game.
if [ "${CI:-}" = true ]; then
  echo "127.0.0.1 morpion.lamdera.app" | sudo tee -a /etc/hosts > /dev/null
  echo "::1 morpion.lamdera.app" | sudo tee -a /etc/hosts > /dev/null
  sudo dscacheutil -flushcache; sudo killall -HUP mDNSResponder || true
  curl -s -o /dev/null --max-time 5 https://morpion.lamdera.app/ && { echo "[iphone] the site still answers: nothing to test offline"; exit 1; }
  rm -rf /tmp/morpion-iphone-offline.xcresult
  xcodebuild test -project "$P/MorpionSmoke.xcodeproj" -scheme MorpionSmoke -destination "id=$UDID" \
    -derivedDataPath "$DD-tests" -resultBundlePath /tmp/morpion-iphone-offline.xcresult CODE_SIGNING_ALLOWED=NO \
    -only-testing:MorpionSmoke/SmokeTests/testOfflineGameOpens 2>&1 |
    grep -E "Test Case|error:|XCTAssert|failed|passed|\*\* TEST" || true
  sudo sed -i '' '/morpion.lamdera.app/d' /etc/hosts; sudo dscacheutil -flushcache; sudo killall -HUP mDNSResponder || true
fi
rm -rf /tmp/morpion-iphone-shots && mkdir -p /tmp/morpion-iphone-shots/offline
status=0
for result in test offline; do
  R=/tmp/morpion-iphone-$result.xcresult
  [ -e "$R" ] || continue
  D=/tmp/morpion-iphone-shots; [ $result = offline ] && D=$D/offline
  xcrun xcresulttool export attachments --path "$R" --output-path "$D" > /dev/null 2>&1 || true
  xcrun xcresulttool get test-results summary --path "$R" 2>/dev/null |
    python3 -c 'import json,sys; r=json.load(sys.stdin); print("[iphone]", sys.argv[1], r["result"], r.get("passedTests"), "passed,", r.get("failedTests"), "failed"); sys.exit(0 if r["result"]=="Passed" else 1)' $result || status=1
done
exit $status
