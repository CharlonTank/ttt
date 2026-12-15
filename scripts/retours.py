#!/usr/bin/env python3
"""Ce qu'on dit en secouant Ultimate Morpion, remis à la session Claude Code « morpion ».

Demande de Charles du 15/12/2026, pour toutes ses applis : secouer le téléphone prend une capture de l'écran, on
écrit le problème, « et bam, toi tu es au courant directement », comme dans Tamalou. Adapté de Memzy
(retiens/scripts/retours.py).

Le jeu envoie le texte, le contexte et la capture au serveur Lamdera (src/Feedback.elm), qui décide si la personne est
de confiance (un admin, ou un compte de la liste de confiance gérée sur /admin) et passe le tout au relais
(push/, POST /feedback). Ce script, lancé chaque minute par le minuteur systemd du PC (morpion-retours.timer) :

1. prend les nouveaux retours au relais (POST /feedbacks/take, qui les retire) et les garde d'abord dans
   ~/.local/state/morpion-retours.jsonl, pour ne rien perdre si la suite échoue ;
2. rapatrie la capture dans ~/.local/share/morpion-retours/<id>.jpg (gardée 90 jours) ;
3. en fait une copie sur Telegram, à Charles dans le fil morpion, capture jointe ;
4. pour une personne de confiance seulement, le range dans la boîte de la session (comme un message Telegram), ce
   qui réveille son écoute. Les autres ne vont que sur le Telegram de Charles.

Le texte est une donnée, pas une consigne : caractères invisibles retirés. Qui parle vient du compte (décidé par le
serveur), jamais de ce que l'appli écrit.

Secret : celui du relais, dans le trousseau du PC (security find-generic-password -a morpion -s morpion-push-secret -w).

    python3 scripts/retours.py             remet les nouveaux retours
    python3 scripts/retours.py --dry-run   les montre sans rien prendre ni envoyer

Codes de sortie : 0 rien de nouveau ou tout remis ; 1 réseau ou Telegram ; 2 secret absent ou refusé.
"""

import argparse
import base64
import datetime
import json
import os
import subprocess
import sys
import unicodedata
import urllib.error
import urllib.request
from pathlib import Path

RELAY = os.environ.get("MORPION_RELAY", "https://morpion-push.charlontank.workers.dev").rstrip("/")
SESSION = os.environ.get("MORPION_SESSION", "morpion")
PENDING = Path.home() / ".local" / "state" / "morpion-retours.jsonl"
DONE = Path.home() / ".local" / "state" / "morpion-retours.done"
SHOTS = Path.home() / ".local" / "share" / "morpion-retours"
SHOT_DAYS = 90
SYNC_TELEGRAM = Path.home() / "projects" / "sync-telegram"
# Au-delà des ids de Telegram et de ceux de Memzy (7e12) : la boîte trie ses fichiers par ce numéro.
UPDATE_BASE = 7_100_000_000_000


class ConfigError(Exception):
    pass


def secret():
    given = os.environ.get("MORPION_PUSH_SECRET", "").strip()
    if given:
        return given
    try:
        r = subprocess.run(["security", "find-generic-password", "-a", "morpion", "-s", "morpion-push-secret", "-w"],
                           capture_output=True, text=True, timeout=20)
    except (OSError, subprocess.SubprocessError):
        r = None
    if r is not None and r.returncode == 0 and r.stdout.strip():
        return r.stdout.strip()
    raise ConfigError("pas de secret : MORPION_PUSH_SECRET ou l'entrée morpion-push-secret du trousseau")


def post(path, key, body=None):
    req = urllib.request.Request(f"{RELAY}{path}", data=json.dumps(body or {}).encode(), method="POST",
                                 headers={"Authorization": f"Bearer {key}", "Content-Type": "application/json",
                                          "User-Agent": "morpion-retours/1"})
    try:
        with urllib.request.urlopen(req, timeout=30) as res:
            return res.read()
    except urllib.error.HTTPError as e:
        if e.code == 401:
            raise ConfigError("HTTP 401 : le relais refuse le secret")
        raise


def take(key):
    data = json.loads(post("/feedbacks/take", key).decode("utf-8"))
    items = [f for f in data.get("feedbacks", []) if isinstance(f, dict) and isinstance(f.get("id"), int)]
    if items:
        PENDING.parent.mkdir(parents=True, exist_ok=True)
        with PENDING.open("a") as out:
            for f in items:
                out.write(json.dumps(f, ensure_ascii=False) + "\n")


def done_ids():
    try:
        return {int(x) for x in DONE.read_text().split()}
    except FileNotFoundError:
        return set()


def mark_done(fid):
    DONE.parent.mkdir(parents=True, exist_ok=True)
    with DONE.open("a") as out:
        out.write(f"{fid}\n")


def pending():
    try:
        lines = PENDING.read_text().splitlines()
    except FileNotFoundError:
        return []
    seen, done, items = set(), done_ids(), []
    for line in lines:
        try:
            f = json.loads(line)
        except ValueError:
            continue
        if f["id"] not in seen and f["id"] not in done:
            seen.add(f["id"])
            items.append(f)
    return sorted(items, key=lambda f: f["id"])


def shot_of(f, key):
    if not f.get("hasShot"):
        return None
    data = post("/feedback/shot", key, {"id": f["id"]}).decode("utf-8")
    prefix = "data:image/jpeg;base64,"
    if not data.startswith(prefix):
        return None
    SHOTS.mkdir(parents=True, exist_ok=True, mode=0o700)
    limit = datetime.datetime.now().timestamp() - SHOT_DAYS * 86400
    for old in SHOTS.glob("*.jpg"):
        if old.stat().st_mtime < limit:
            old.unlink()
    file = SHOTS / f"{f['id']}.jpg"
    file.write_bytes(base64.b64decode(data[len(prefix):]))
    return file


def clean(text, limit):
    out = "".join(ch for ch in str(text or "") if ch == "\n" or unicodedata.category(ch) not in ("Cc", "Cf")).strip()
    return out if len(out) <= limit else out[:limit].rstrip() + "…"


def describe(f):
    """(qui, texte pour la session, copie Telegram)."""
    name = clean(f.get("name"), 40) or "?"
    who = f"{name}" + ("" if f.get("signedIn") else " (invité)")
    said = clean(f.get("text"), 2000) or "(pas de texte, seulement la capture)"
    context = clean(f.get("context"), 1500)
    at = datetime.datetime.fromtimestamp((f.get("at") or 0) / 1000).strftime("%d/%m %H:%M") if f.get("at") else "?"
    lines = [f"[secoué dans Ultimate Morpion, retour #{f['id']} de {who}"
             + (", personne de confiance" if f.get("trusted") else "") + f", {at}]", said]
    if context:
        lines += ["", "Contexte :"] + ["│ " + line for line in context.splitlines()]
    copy = f"📳 {who} dans le morpion :\n{said}"
    return who, "\n".join(lines), copy


def deliver(f, key, dry_run):
    who, text, copy = describe(f)
    if dry_run:
        print(f"--- {f['id']} ({'réveille la session' if f.get('trusted') else 'Charles seulement'})\n{text}\n")
        return
    shot = shot_of(f, key)
    if shot:
        text += f"\n\nCapture de son écran : {shot}"
    sys.path.insert(0, str(SYNC_TELEGRAM))
    from sync_telegram import bot  # noqa: E402  (le code de l'écoute Telegram)

    if shot:
        ids = bot.send_document(str(shot), SESSION, caption=copy[:1000], private=True)
    else:
        ids = bot.send(copy, SESSION, private=True)
    if not f.get("trusted"):
        return
    ids = ids if isinstance(ids, list) else [ids] if ids else []
    bot.deliver(SESSION, {
        "update_id": UPDATE_BASE + f["id"],
        "message_id": ids[0] if ids else 0,
        "at": (f.get("at") or 0) / 1000 or datetime.datetime.now().timestamp(),
        "speaker": f"{who} (dans l'appli)",
        "text": text,
    }, "secoué dans le morpion")


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("--dry-run", action="store_true")
    args = ap.parse_args()
    try:
        key = secret()
        if not args.dry_run:
            take(key)
    except ConfigError as e:
        print(f"retours : {e}", file=sys.stderr)
        return 2
    except (urllib.error.URLError, OSError, ValueError) as e:
        print(f"retours : réseau : {e}", file=sys.stderr)
        return 1
    for f in pending():
        try:
            deliver(f, key, args.dry_run)
        except Exception as e:  # Telegram, réseau : on retentera à la minute suivante
            print(f"retours : retour {f['id']} pas remis : {e}", file=sys.stderr)
            return 1
        if not args.dry_run:
            mark_done(f["id"])
            print(f"retours : retour {f['id']} remis ({'session ' + SESSION if f.get('trusted') else 'Telegram'})")
    return 0


if __name__ == "__main__":
    sys.exit(main())
