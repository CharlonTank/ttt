#!/usr/bin/env python3
"""The Android test: Ultimate Morpion installed on an emulator (or a phone on adb), then played with real taps
against the production server, read through the accessibility tree (uiautomator), like a player would:

  0. just installed and opened in airplane mode, the game plays (its own copy, www/game.html), and the server answers
     once airplane mode is off, without the app being closed;
  1. the app opens on the home screen with a guest profile, and keeps it after a restart;
  2. an online game: a move each way, then forfeit before the 4th move, which aborts the game;
  3. a notification: the player challenges a friend and leaves the app, Android kills it in the background, the
     friend accepts in a browser (scripts/sentinelle/accept-challenge.mjs): "Challenge accepted!" arrives through
     the relay and Firebase, and tapping it opens the app on the game. Needs app/google-services.json in the build.

    python3 capacitor/tests/android/smoke.py APP.apk OUT_DIR

Screenshots and the last screen's tree go to OUT_DIR. Exit code 0 = passed.
GitHub: .github/workflows/android-test.yml.
"""
import os, re, subprocess, sys, time
import xml.etree.ElementTree as ET

APK, OUT = sys.argv[1], sys.argv[2]
PKG = "app.charlon.morpion"
ACCEPT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "../../../scripts/sentinelle/accept-challenge.mjs")
os.makedirs(OUT, exist_ok=True)
last_xml = ""
unread = []  # what uiautomator said instead of the screen


def adb(*args, check=True):
    done = subprocess.run(["adb", *args], capture_output=True, text=True)
    if check and done.returncode:
        raise SystemExit(f"[android] FAIL: adb {' '.join(args)}: {(done.stderr + done.stdout).strip()[-400:]!r}")
    return done.stdout


def shot(name):
    with open(f"{OUT}/{name}.png", "wb") as f:
        f.write(subprocess.run(["adb", "exec-out", "screencap", "-p"], capture_output=True).stdout)


def nodes():
    global last_xml
    raw = adb("exec-out", "uiautomator", "dump", "/dev/tty", check=False)
    start, end = raw.find("<?xml"), raw.rfind("</hierarchy>")
    if start < 0 or end < 0:
        unread.append(raw.strip()[:120])
        return []
    last_xml = raw[start:end + len("</hierarchy>")]
    found = list(ET.fromstring(last_xml).iter("node"))
    # « Pixel Launcher isn't responding »: the emulator's own window, over the whole screen (26/12/2026)
    stuck = [n for n in found if n.get("resource-id") == "android:id/aerr_wait"]
    if stuck:
        title = " ".join(label(n) for n in found if n.get("resource-id") == "android:id/alertTitle")
        if "Morpion" in title:
            shot("failure")
            raise SystemExit(f"[android] FAIL: {title}")
        print(f"[android] {title!r}: waited on", flush=True)
        tap(stuck[0])
        time.sleep(1)
        return []
    return found


def label(n):
    return " ".join(x for x in (n.get("text", ""), n.get("content-desc", "")) if x).strip()


def matches(n, pattern):
    return any(re.search(pattern, n.get(a, "")) for a in ("text", "content-desc", "resource-id"))


def wait(pattern, timeout=60, what=None):
    end = time.time() + timeout
    while time.time() < end:
        found = [n for n in nodes() if matches(n, pattern)]
        if found:
            return found[0]
        time.sleep(1)
    with open(f"{OUT}/last-screen.xml", "w") as f:
        f.write(last_xml)
    shot("failure")
    raise SystemExit(f"[android] FAIL: no {what or pattern} after {timeout}s (see last-screen.xml; {len(unread)} unread screens, the last: {unread[-1:]})")


def tap(n):
    x1, y1, x2, y2 = map(int, re.findall(r"\d+", n.get("bounds")))
    adb("shell", "input", "tap", str((x1 + x2) // 2), str((y1 + y2) // 2))


def launch():
    """Opens the app and waits until the home screen can be touched: for its first second it is under the opening
    screen, already in the accessibility tree but out of a finger's reach."""
    adb("shell", "am", "start", "-W", "-n", f"{PKG}/.MainActivity")
    wait(PLAY, 120, "home screen")
    time.sleep(3)


def google():
    """The phone's connection to Google's push service, as Play services tell it."""
    gcm = adb("shell", "dumpsys", "activity", "service", "com.google.android.gms/.gcm.GcmService", check=False)
    with open(f"{OUT}/gcm.txt", "w") as f:
        f.write(gcm)
    return next((l.strip() for l in gcm.splitlines() if re.match(r"\s*(connected=|Not connected)", l)), "nothing said")


def signed_up():
    """How many times the app got its token, and how many times it was refused (the debug build's log)."""
    log = adb("logcat", "-d", "-v", "time", check=False)
    with open(f"{OUT}/logcat.txt", "w") as f:
        f.write(re.sub(r"[A-Za-z0-9_-]{16,}:APA91[A-Za-z0-9_-]+", "TOKEN", log))  # the run's files are public
    return [len(re.findall(rf"Notifying listeners for event {event}\s*$", log, re.M)) for event in ("registration", "registrationError")]


def push_state(when):
    yes, no = signed_up()
    print(f"[android] push, {when}: signed up {yes} times, refused {no} times, Google: {google()}", flush=True)


PLAY = r"^(Play|Jouer)$"
CHIP = r"\b\d{3,4}\??$"  # the profile chip ends with the rating: "🌱 irina 1500?"

adb("logcat", "-G", "16M", check=False)
adb("install", "-r", APK)
adb("shell", "pm", "clear", PKG)
# the system's "Allow notifications?" answered yes, as a player would after the game's own explanation
adb("shell", "pm", "grant", PKG, "android.permission.POST_NOTIFICATIONS")
# A phone that has never been on the network is unknown to Google, which then refuses every sign-up for notifications
# (AUTHENTICATION_FAILED, 26/12/2026): this one was cut off as soon as it had started. A player's phone is known.
end = time.time() + 180
while time.time() < end and not google().startswith("connected="):
    time.sleep(3)
print(f"[android] app installed, Google: {google()}", flush=True)

# 0. Never opened before, in airplane mode: two people on one phone, then the network comes back
OFFLINE = r"^(Play offline with a friend|Jouer hors ligne avec un ami)$"


def airplane(on):
    adb("shell", "cmd", "connectivity", "airplane-mode", "enable" if on else "disable")
    seen = ""
    for _ in range(60):
        found = re.search(r"Active default network: *(\w+)", adb("shell", "dumpsys", "connectivity", check=False))
        seen = found.group(1) if found else "?"
        if seen != "?" and (seen == "none") == on:
            print(f"[android] airplane mode {'on' if on else 'off'}, network in use: {seen}", flush=True)
            return
        time.sleep(1)
    shot("failure")
    raise SystemExit(f"[android] FAIL: airplane mode {'on' if on else 'off'}, but the network in use is {seen}")


if os.environ.get("MORPION_ONLY") != "challenge":  # the short run (input "only") goes straight to step 3
    airplane(True)
    launch()
    wait(OFFLINE, 60, "home screen in airplane mode")
    if [n for n in nodes() if matches(n, CHIP)]:
        raise SystemExit("[android] FAIL: a name and a rating in airplane mode: the network was not cut")
    shot("0-airplane-home")
    tap(wait(OFFLINE, 10))
    first = wait(r"^cell \d-\d$", 20, "a board in airplane mode")
    before = len([n for n in nodes() if matches(n, r"^cell \d-\d$")])
    tap(first)
    time.sleep(1.5)
    after = len([n for n in nodes() if matches(n, r"^cell \d-\d$")])
    if not 0 < after < before:
        raise SystemExit(f"[android] FAIL: the move was not taken in airplane mode ({before} -> {after} playable cells)")
    shot("0-airplane-game")
    adb("shell", "am", "force-stop", PKG)
    launch()
    wait(OFFLINE, 60, "home screen in airplane mode, second opening")
    airplane(False)
    wait(CHIP, 90, "profile chip once airplane mode is off")
    end = time.time() + 75
    while time.time() < end and signed_up()[0] == 0:
        time.sleep(3)
    push_state("network back, the app not reopened")
    if signed_up()[0] == 0:
        raise SystemExit("[android] FAIL: opened without the network, the app did not sign up for notifications once it was back")
    print("[android] ok airplane mode: the first opening plays, the server is back with the network")
    adb("shell", "am", "force-stop", PKG)

    # 1. A guest, kept across launches
    launch()
    wait(PLAY, 120, "home screen")
    chip = label(wait(CHIP, 30, "profile chip"))
    shot("1-home")
    # like a player: leave the app, then Android kills it
    adb("shell", "input", "keyevent", "KEYCODE_HOME")
    time.sleep(3)
    adb("shell", "am", "force-stop", PKG)
    time.sleep(1)
    launch()
    wait(PLAY, 90, "home screen after restart")
    again = label(wait(CHIP, 30, "profile chip after restart"))
    if again != chip:
        raise SystemExit(f"[android] FAIL: guest changed across launches: {chip!r} -> {again!r}")
    print(f"[android] ok guest kept across launches: {chip}")

    # 2. Online: a move each way, then an early forfeit aborts the game
    tap(wait(PLAY, 10))
    cell = wait(r"^cell \d-\d$", 90, "a playable cell (game started, my turn)")
    shot("2-game")
    tap(cell)
    time.sleep(1.5)
    wait(r"^cell \d-\d$", 45, "a playable cell after the opponent's answer")
    shot("3-answered")
    tap(wait(r"^(Forfeit|Abandonner)$", 10, "forfeit button"))
    tap(wait(r"^(Confirm forfeit|Confirmer l'abandon)$", 10, "forfeit confirmation"))
    wait(r"Game aborted|Partie annulée", 20, "the aborted game result")
    shot("4-aborted")
    print("[android] ok online game: a move each way, then aborted")


def page_text():
    """What the page itself says (the debug build's web view answers Chrome's DevTools)."""
    ask = """const pages = await (await fetch('http://127.0.0.1:9333/json')).json();
      const ws = new WebSocket(pages.find((p) => p.type === 'page').webSocketDebuggerUrl);
      await new Promise((r) => (ws.onopen = r));
      ws.send(JSON.stringify({ id: 1, method: 'Runtime.evaluate', params: { expression: 'document.body.innerText' } }));
      ws.onmessage = (m) => { console.log(JSON.parse(m.data).result.result.value); process.exit(0); };
      setTimeout(() => process.exit(1), 8000);"""
    why = "the web view has no DevTools socket"
    for _ in range(3):
        for socket in reversed(re.findall(r"@(webview_devtools_remote_\d+)", adb("shell", "cat", "/proc/net/unix", check=False))):
            adb("forward", "tcp:9333", f"localabstract:{socket}")
            read = subprocess.run(["node", "--input-type=module", "-e", ask], capture_output=True, text=True)
            if read.stdout.strip():
                return read.stdout
            why = f"{socket}: exit {read.returncode}, {read.stderr.strip()[-400:]!r}"
        time.sleep(2)
    print(f"[android] the page can't be read: {why}")
    return ""


def challenge_code():
    """The code of the challenge on screen. The emulator's accessibility tree kept the home screen under this window
    (26/12/2026; the window is in the page's own tree in Chrome), so the page is asked as well."""
    link = r"/d/([A-Z0-9]{6})"
    end = time.time() + 40
    while time.time() < end:
        for text in (*map(label, nodes()), page_text()):
            if re.search(link, text):
                return re.search(link, text).group(1)
        time.sleep(1)
    wait(link, 1, "challenge link, neither in the accessibility tree nor in the page")


def open_shade():
    """Pulls the notification shade down: by the system's command, else with a finger."""
    for _ in range(5):
        done = subprocess.run(["adb", "shell", "cmd", "statusbar", "expand-notifications"], capture_output=True, text=True)
        if done.returncode == 0:
            return
        time.sleep(3)
    print(f"[android] the shade is pulled with a finger, the command says {(done.stderr + done.stdout).strip()[-200:]!r}")
    adb("shell", "input", "swipe", "540", "5", "540", "1600", "400")


# 3. A friend accepts a challenge while the app is gone: the notification, then the game when it is tapped
adb("shell", "am", "force-stop", PKG)
launch()
tap(wait(r"^(Challenge a friend|Défier un ami)$", 90, "challenge button"))
code = challenge_code()
shot("5-challenge")
push_state("before leaving the app")
adb("shell", "input", "keyevent", "KEYCODE_HOME")
time.sleep(3)
adb("shell", "am", "kill", PKG)  # what Android does to an app left in the background, unlike force-stop
time.sleep(8)
friend = subprocess.Popen(["node", ACCEPT, code, "150"], stdout=subprocess.PIPE, text=True)
outcome = friend.stdout.readline().strip()
if outcome != "waiting":
    shot("failure")
    raise SystemExit(f"[android] FAIL: the friend's browser says {outcome!r}, expected the challenger away (waiting)")
asked = time.time()
end = asked + 90
while time.time() < end:
    out = adb("shell", "dumpsys", "notification", "--noredact", check=False)
    if re.search(r"pkg=app\.charlon\.morpion", out) and re.search(r"Challenge accepted|Défi accepté", out):
        break
    time.sleep(2)
else:
    with open(f"{OUT}/notifications.txt", "w") as f:
        f.write(adb("shell", "dumpsys", "notification", "--noredact", check=False))
    shot("failure")
    push_state("no notification after 90 s")
    raise SystemExit("[android] FAIL: no \"Challenge accepted\" notification after 90s (see notifications.txt, logcat.txt)")
print(f"[android] ok notification received while the app was killed, {time.time() - asked:.0f} s after the friend accepted")
open_shade()
note = wait(r"Challenge accepted|Défi accepté", 15, "the notification in the shade")
time.sleep(1)
shot("6-notification")
tap(note)
wait(r"^(Forfeit|Abandonner)$", 90, "the challenge game, opened from the notification")
shot("7-challenge-game")
tap(wait(r"^(Forfeit|Abandonner)$", 10, "forfeit button"))
tap(wait(r"^(Confirm forfeit|Confirmer l'abandon)$", 10, "forfeit confirmation"))
wait(r"Game aborted|Partie annulée", 20, "the aborted challenge game")
friend.kill()
print("[android] ok tapping it opens the app on the game with the friend")

# 4. For information, no failure: the app only in the background (not killed). Does the server still see the
# player as connected? Then a friend's acceptance starts the game at once, and no notification is sent.
if os.environ.get("MORPION_AWAY_PROBE"):
    adb("shell", "am", "force-stop", PKG)
    launch()
    tap(wait(r"^(Challenge a friend|Défier un ami)$", 90, "challenge button"))
    code = challenge_code()
    adb("shell", "input", "keyevent", "KEYCODE_HOME")
    wait_s = int(os.environ["MORPION_AWAY_PROBE"])
    time.sleep(wait_s)
    friend = subprocess.Popen(["node", ACCEPT, code, "5"], stdout=subprocess.PIPE, text=True)
    outcome = friend.stdout.readline().strip()
    friend.wait()
    print(f"[android] info: app in the background for {wait_s}s, the friend's acceptance gives {outcome!r}"
          + (" (seen as connected: no notification)" if outcome == "started" else ""))
print("[android] PASSED")
