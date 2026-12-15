#!/usr/bin/env python3
"""L'appli iPhone d'Ultimate Morpion pour les proches, sans l'App Store (ad hoc), comme Memzy (retiens).

Demande de Charles du 15/12/2026, pour toutes ses applis en test : « il faut que l'app soit téléchargeable via un
lien sur internet », donnée seulement à des gens qu'il connaît. Le lien qu'il donne : la page /iphone/<clé> du relais
(push/, clé secrète IPHONE_KEY, dans le trousseau du PC : security find-generic-password -a morpion -s
morpion-iphone-key -w). L'ami y donne l'identifiant de son iPhone (profil « Profile Service »), le relais le garde.

    python3 scripts/adhoc.py appareils     chaque 5 min (morpion-adhoc.timer) : les iPhone nouvellement inscrits sont
                                           enregistrés chez Apple (au plus 5 par jour : chacun prend une des 100
                                           places de l'année), puis l'appli est refaite pour eux, au même numéro de
                                           build (rien ne change pour ceux qui l'ont déjà) ; Charles est prévenu.
    python3 scripts/adhoc.py build N       une nouvelle appli (changement natif) : build N, puis monter
                                           AppVersions.latest.iosAdhoc à N et déployer, pour la fenêtre « Mettre à
                                           jour » des iPhone qui ont l'ancienne.
    python3 scripts/adhoc.py etat          ce qu'il y a sur la page d'installation, les iPhone en attente

Le profil ad hoc contient tous les iPhone activés de l'équipe (ceux inscrits pour Memzy, Meetify… aussi) : un ami
déjà inscrit pour une autre appli installe le morpion sans rien refaire. Le build se fait sur les runners macOS de
GitHub (ios-testflight.yml, adhoc=true) ; l'IPA va sur le relais (POST /ipa), servie par /install.

Codes de sortie : 0 fait ou rien à faire ; 1 échec (réessayé au passage suivant) ; 2 réglage.
"""

import base64
import calendar
import fcntl
import json
import os
import subprocess
import sys
import tempfile
import time
import urllib.error
import urllib.request
from pathlib import Path

import jwt  # ~/.local/share/makhos-venv/bin/python

REPO = Path(__file__).resolve().parent.parent
GH_REPO = "CharlonTank/ttt"
RELAY = "https://morpion-push.charlontank.workers.dev"
BUNDLE, CERT = "4GQGZ97UP9", "F5L9U9Y376"  # app.charlon.morpion, Apple Distribution de l'équipe ARMKV2N3T8
PER_DAY = 5
STATE = Path.home() / ".local" / "state" / "morpion-adhoc.json"
LOCK = Path.home() / ".local" / "state" / "morpion-adhoc.lock"
SYNC_TELEGRAM = Path.home() / "projects" / "sync-telegram"


def log(*a):
    print(time.strftime("%H:%M:%S"), *a, flush=True)


def keychain(service):
    r = subprocess.run(["security", "find-generic-password", "-a", "morpion", "-s", service, "-w"],
                       capture_output=True, text=True, timeout=20)
    if r.returncode != 0 or not r.stdout.strip():
        raise SystemExit(f"adhoc : {service} absent du trousseau")
    return r.stdout.strip()


ASC_ENV = {}
for line in open(os.path.expanduser("~/.config/ios-signing/asc/asc.env")):
    if "=" in line:
        k, v = line.strip().split("=", 1)
        ASC_ENV[k] = os.path.expandvars(v.strip('"'))
KID, ISS = ASC_ENV["APP_STORE_CONNECT_API_KEY_ID"], ASC_ENV["APP_STORE_CONNECT_API_ISSUER_ID"]
P8 = open(os.path.expanduser(f"~/.config/ios-signing/asc/AuthKey_{KID}.p8")).read()


def asc(method, path, body=None):
    tok = jwt.encode({"iss": ISS, "iat": int(time.time()), "exp": int(time.time()) + 1100, "aud": "appstoreconnect-v1"},
                     P8, algorithm="ES256", headers={"kid": KID, "typ": "JWT"})
    req = urllib.request.Request("https://api.appstoreconnect.apple.com" + path, method=method,
                                 data=json.dumps(body).encode() if body else None,
                                 headers={"Authorization": f"Bearer {tok}", "Content-Type": "application/json"})
    for attempt in range(4):
        try:
            with urllib.request.urlopen(req, timeout=60) as r:
                out = r.read().decode()
                return r.status, (json.loads(out) if out else None)
        except urllib.error.HTTPError as e:
            if e.code in (401, 500, 502, 503) and attempt < 3:
                time.sleep(5)
                continue
            return e.code, e.read().decode()
        except (TimeoutError, urllib.error.URLError):
            if attempt < 3:
                time.sleep(5)
                continue
            raise


def relay(path, body=None, raw=None, headers=None):
    secret = keychain("morpion-push-secret")
    data = raw if raw is not None else json.dumps(body or {}).encode()
    req = urllib.request.Request(RELAY + path, data=data, method="POST",
                                 headers={"Authorization": f"Bearer {secret}", "User-Agent": "morpion-adhoc/1",
                                          "Content-Type": "application/octet-stream" if raw is not None else "application/json",
                                          **(headers or {})})
    with urllib.request.urlopen(req, timeout=120) as r:
        return json.loads(r.read().decode())


def sh(*cmd, **kw):
    log("$", " ".join(cmd)[:160])
    return subprocess.run(cmd, check=True, text=True, capture_output=True, **kw).stdout


def tell(text):
    sys.path.insert(0, str(SYNC_TELEGRAM))
    from sync_telegram import bot  # noqa: E402

    bot.send(text, "morpion", private=True)


def state():
    try:
        return json.loads(STATE.read_text())
    except (FileNotFoundError, ValueError):
        return {"build": 0, "version": "1.0", "registered": []}


def save(s):
    STATE.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp = tempfile.mkstemp(dir=str(STATE.parent))
    with os.fdopen(fd, "w") as f:
        json.dump(s, f, indent=1)
    os.replace(tmp, STATE)


def device_id(udid, product):
    st, res = asc("GET", f"/v1/devices?filter[udid]={udid}")
    if st == 200 and res["data"]:
        d = res["data"][0]
        if d["attributes"]["status"] != "ENABLED":
            asc("PATCH", f"/v1/devices/{d['id']}", {"data": {"type": "devices", "id": d["id"], "attributes": {"status": "ENABLED"}}})
        return d["id"], False
    name = f"Morpion {product or 'iPhone'} {udid[-4:]}"
    st, res = asc("POST", "/v1/devices", {"data": {"type": "devices", "attributes": {"name": name, "udid": udid, "platform": "IOS"}}})
    if st != 201:
        raise RuntimeError(f"enregistrement {udid} : {st} {res}")
    log("iPhone enregistré", name, res["data"]["id"])
    return res["data"]["id"], True


def iphones():
    st, res = asc("GET", "/v1/devices?filter[platform]=IOS&filter[status]=ENABLED&limit=200")
    if st != 200:
        raise RuntimeError(f"appareils : {st} {res}")
    return sorted(d["id"] for d in res["data"] if d["attributes"].get("deviceClass") in ("IPHONE", "IPAD", "IPOD"))


def build(number, version):
    """Profil ad hoc avec tous les iPhone, build sur GitHub, IPA sur le relais."""
    ids = iphones()
    name = "Morpion Ad Hoc " + time.strftime("%Y%m%d-%H%M")
    st, res = asc("POST", "/v1/profiles", {"data": {"type": "profiles", "attributes": {"name": name, "profileType": "IOS_APP_ADHOC"},
        "relationships": {"bundleId": {"data": {"type": "bundleIds", "id": BUNDLE}},
                          "certificates": {"data": [{"type": "certificates", "id": CERT}]},
                          "devices": {"data": [{"type": "devices", "id": i} for i in ids]}}}})
    if st != 201:
        raise RuntimeError(f"profil : {st} {res}")
    content = res["data"]["attributes"]["profileContent"]
    uuid = res["data"]["attributes"]["uuid"]
    Path(os.path.expanduser(f"~/.config/ios-signing/profiles/{uuid}.mobileprovision")).write_bytes(base64.b64decode(content))
    log("profil", name, uuid, len(ids), "iPhone")
    subprocess.run(["gh", "secret", "set", "IOS_PROFILE_ADHOC", "-R", GH_REPO], input=content, text=True, check=True)
    before = time.time()
    sh("gh", "workflow", "run", "ios-testflight.yml", "-R", GH_REPO, "-f", f"build={number}", "-f", f"version={version}", "-f", "adhoc=true")
    run = None
    for _ in range(30):
        time.sleep(5)
        runs = json.loads(sh("gh", "run", "list", "-R", GH_REPO, "-w", "ios-testflight.yml", "-L", "3",
                             "--json", "databaseId,createdAt,event"))
        new = [r for r in runs if r["event"] == "workflow_dispatch"
               and calendar.timegm(time.strptime(r["createdAt"], "%Y-%m-%dT%H:%M:%SZ")) >= before - 30]
        if new:
            run = new[0]["databaseId"]
            break
    if not run:
        raise RuntimeError("build introuvable sur GitHub")
    log("build GitHub", run)
    subprocess.run(["gh", "run", "watch", str(run), "-R", GH_REPO, "--exit-status"], check=True,
                   stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, timeout=3600)
    with tempfile.TemporaryDirectory() as dest:
        sh("gh", "run", "download", str(run), "-R", GH_REPO, "-n", f"ipa-{number}", "-D", dest)
        ipa = next(Path(dest).glob("*.ipa"))
        out = relay("/ipa", raw=ipa.read_bytes(), headers={"x-version": version, "x-build": str(number)})
    log("IPA sur la page d'installation", out)
    return run


def appareils():
    s = state()
    waiting = relay("/devices").get("devices", [])
    if not waiting:
        return 0
    today = time.strftime("%Y-%m-%d")
    done_today = [r for r in s["registered"] if r.get("day") == today]
    if len(done_today) >= PER_DAY:
        log(f"déjà {PER_DAY} iPhone aujourd'hui : les {len(waiting)} autres attendront demain")
        return 0
    if not s["build"]:
        log("pas encore de build ad hoc (adhoc.py build N d'abord) :", len(waiting), "iPhone en attente")
        return 0
    taken, fresh = [], []
    for d in waiting[: PER_DAY - len(done_today)]:
        device, new = device_id(d["udid"], d.get("product"))
        taken.append(d)
        if new:
            fresh.append(d)
        s["registered"].append({"udid": d["udid"], "product": d.get("product"), "day": today, "id": device})
    build(s["build"], s["version"])
    relay("/devices/done", {"udids": [d["udid"] for d in taken]})
    save(s)
    names = ", ".join(f"{d.get('product') or 'iPhone'} (iOS {d.get('version') or '?'})" for d in taken)
    tell(f"Nouvel iPhone inscrit pour le morpion : {names}. L'appli est prête pour lui sur {RELAY}/install")
    return 0


def main():
    if len(sys.argv) < 2 or sys.argv[1] not in ("appareils", "build", "etat"):
        print(__doc__)
        return 2
    LOCK.parent.mkdir(parents=True, exist_ok=True)
    lock = open(LOCK, "w")
    try:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except BlockingIOError:
        log("un autre passage tourne")
        return 0
    try:
        if sys.argv[1] == "etat":
            print(json.dumps({"état": state(), "en attente": relay("/devices").get("devices", [])}, indent=1, ensure_ascii=False))
            return 0
        if sys.argv[1] == "build":
            number = int(sys.argv[2])
            version = sys.argv[3] if len(sys.argv) > 3 else "1.0"
            build(number, version)
            s = state()
            s["build"], s["version"] = number, version
            save(s)
            return 0
        return appareils()
    except (RuntimeError, subprocess.CalledProcessError, urllib.error.URLError, OSError) as e:
        log("ÉCHEC", repr(e)[:800])
        return 1


if __name__ == "__main__":
    sys.exit(main())
