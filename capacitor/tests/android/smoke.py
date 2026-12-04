#!/usr/bin/env python3
"""The Android test: Ultimate Morpion installed on an emulator (or a phone on adb), then played with real taps
against the production server, read through the accessibility tree (uiautomator), like a player would:

  1. the app opens on the home screen with a guest profile, and keeps it after a restart;
  2. an online game: a move each way, then forfeit before the 4th move, which aborts the game.

    python3 capacitor/tests/android/smoke.py APP.apk OUT_DIR

Screenshots and the last screen's tree go to OUT_DIR. Exit code 0 = passed.
GitHub: .github/workflows/android-test.yml.
"""
import os, re, subprocess, sys, time
import xml.etree.ElementTree as ET

APK, OUT = sys.argv[1], sys.argv[2]
PKG = "app.charlon.morpion"
os.makedirs(OUT, exist_ok=True)
last_xml = ""


def adb(*args, check=True):
    return subprocess.run(["adb", *args], capture_output=True, text=True, check=check).stdout


def shot(name):
    with open(f"{OUT}/{name}.png", "wb") as f:
        f.write(subprocess.run(["adb", "exec-out", "screencap", "-p"], capture_output=True).stdout)


def nodes():
    global last_xml
    raw = adb("exec-out", "uiautomator", "dump", "/dev/tty", check=False)
    start, end = raw.find("<?xml"), raw.rfind("</hierarchy>")
    if start < 0 or end < 0:
        return []
    last_xml = raw[start:end + len("</hierarchy>")]
    return list(ET.fromstring(last_xml).iter("node"))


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
    raise SystemExit(f"[android] FAIL: no {what or pattern} after {timeout}s (see last-screen.xml)")


def tap(n):
    x1, y1, x2, y2 = map(int, re.findall(r"\d+", n.get("bounds")))
    adb("shell", "input", "tap", str((x1 + x2) // 2), str((y1 + y2) // 2))


def launch():
    adb("shell", "am", "start", "-W", "-n", f"{PKG}/.MainActivity")


PLAY = r"^(Play|Jouer)$"
CHIP = r"\b\d{3,4}\??$"  # the profile chip ends with the rating: "🌱 irina 1500?"

adb("install", "-r", APK)
adb("shell", "pm", "clear", PKG)
print("[android] app installed")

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
print("[android] PASSED")
