#!/home/charlon/.local/share/makhos-venv/bin/python
"""Puts the Game Center achievements of capacitor/store/achievements/achievements.json on App Store Connect.

    scripts/game_center.py            says what it would do, writes nothing
    scripts/game_center.py --write    turns Game Center on for the app, creates or corrects each achievement, its
                                      French and English texts and its image (draw.py). Run again: only what differs.

Nothing goes live by this: Apple shows them once a version of the app that carries them is approved. An achievement
that is live is not touched (its texts need a new version on App Store Connect): the script says so.
The API key: ~/.local/share/morpion-stores/asc.py, outside this public repo.
"""
import hashlib
import json
import sys
import urllib.request
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

sys.path.insert(0, str(Path.home() / ".local/share/morpion-stores"))
from asc import APP, call  # noqa: E402

HERE = Path(__file__).resolve().parent.parent / "capacitor/store/achievements"
WRITE = "--write" in sys.argv
EDITABLE = {"PREPARE_FOR_SUBMISSION", "READY_FOR_REVIEW", "DEVELOPER_REJECTED", "REJECTED", ""}


def ask(method, path, body=None):
    status, answer = call(method, path, body)
    if status >= 300:
        errors = "; ".join(f"{e.get('title')}: {e.get('detail')}" for e in answer.get("errors", []))
        raise RuntimeError(f"{method} {path} -> {status} {errors}")
    return answer


def data(kind, id=None, attributes=None, **relationships):
    d = {"type": kind}
    if id:
        d["id"] = id
    if attributes:
        d["attributes"] = attributes
    if relationships:
        d["relationships"] = {name: {"data": value} for name, value in relationships.items()}
    return {"data": d}


def link(kind, id):
    return {"type": kind, "id": id}


def upload(localization, image):
    raw = (HERE / image).read_bytes()
    made = ask("POST", "/v2/gameCenterAchievementImages",
               data("gameCenterAchievementImages", attributes={"fileName": uploaded_name(image), "fileSize": len(raw)},
                    localization=link("gameCenterAchievementLocalizations", localization)))["data"]
    for op in made["attributes"]["uploadOperations"]:
        part = raw[op["offset"]:op["offset"] + op["length"]]
        request = urllib.request.Request(op["url"], data=part, method=op["method"],
                                         headers={h["name"]: h["value"] for h in op["requestHeaders"]})
        urllib.request.urlopen(request, timeout=60).close()
    ask("PATCH", f"/v2/gameCenterAchievementImages/{made['id']}",
        data("gameCenterAchievementImages", made["id"], {"uploaded": True}))


def uploaded_name(image):
    """The file's own hash is in the name: a redrawn image is seen as another one."""
    return f"{image[:-4]}-{hashlib.sha256((HERE / image).read_bytes()).hexdigest()[:12]}.png"


def put(entry, detail, record, versions):
    """One achievement; returns the lines of what was (or would be) done."""
    name, said = entry["id"], []
    wanted = {"referenceName": name, "points": entry["points"], "showBeforeEarned": True, "repeatable": False}
    if record is None:
        said.append(f"{name}: create, {entry['points']} points, {len(entry['texts'])} languages, image")
        if not WRITE:
            return said
        body = data("gameCenterAchievements", attributes={**wanted, "vendorIdentifier": name},
                    gameCenterDetail=link("gameCenterDetails", detail),
                    versions=[link("gameCenterAchievementVersions", "${first}")])
        body["included"] = [link("gameCenterAchievementVersions", "${first}")]
        made = ask("POST", "/v2/gameCenterAchievements", body)
        versions = [v for v in made.get("included", []) if v["type"] == "gameCenterAchievementVersions"]
        record = made["data"]
    elif any(record["attributes"].get(k) != v for k, v in wanted.items()):
        said.append(f"{name}: correct its points or name")
        if WRITE:
            ask("PATCH", f"/v2/gameCenterAchievements/{record['id']}", data("gameCenterAchievements", record["id"], wanted))
    versions = versions or ask("GET", f"/v2/gameCenterAchievements/{record['id']}/versions")["data"]
    version = max(versions, key=lambda v: int(v.get("attributes", {}).get("version") or 0))
    there = ask("GET", f"/v2/gameCenterAchievementVersions/{version['id']}/localizations?include=image")
    images = {i["id"]: i["attributes"] for i in there.get("included", [])}
    current = {l["attributes"]["locale"]: l for l in there["data"]}
    state = version.get("attributes", {}).get("state") or ""
    for locale, texts in entry["texts"].items():
        attributes = {"name": texts["title"], "beforeEarnedDescription": texts["before"], "afterEarnedDescription": texts["after"]}
        old = current.get(locale)
        picture = ((old or {}).get("relationships", {}).get("image", {}).get("data") or {}).get("id")
        same_text = old and all(old["attributes"].get(k) == v for k, v in attributes.items())
        same_image = picture and images.get(picture, {}).get("fileName") == uploaded_name(entry["image"]) \
            and (images[picture].get("assetDeliveryState") or {}).get("state") != "FAILED"
        if same_text and same_image:
            continue
        if state not in EDITABLE:
            said.append(f"{name} {locale}: differs, but its version is {state}: change it on App Store Connect")
            continue
        said.append(f"{name} {locale}: " + " and ".join(w for w, same in (("texts", same_text), ("image", same_image)) if not same))
        if not WRITE:
            continue
        if old is None:
            old = ask("POST", "/v2/gameCenterAchievementLocalizations",
                      data("gameCenterAchievementLocalizations", attributes={**attributes, "locale": locale},
                           version=link("gameCenterAchievementVersions", version["id"])))["data"]
        elif not same_text:
            ask("PATCH", f"/v2/gameCenterAchievementLocalizations/{old['id']}",
                data("gameCenterAchievementLocalizations", old["id"], attributes))
        if not same_image:
            if picture:
                ask("DELETE", f"/v2/gameCenterAchievementImages/{picture}")
            upload(old["id"], entry["image"])
    return said


def main():
    entries = json.loads((HERE / "achievements.json").read_text())["achievements"]
    found = ask("GET", f"/v1/apps/{APP}/gameCenterDetail").get("data")
    if found is None:
        print("Game Center: turn it on for the app")
        if WRITE:
            found = ask("POST", "/v1/gameCenterDetails", data("gameCenterDetails", app=link("apps", APP)))["data"]
    records, versions = {}, {}
    if found:
        page = ask("GET", f"/v1/gameCenterDetails/{found['id']}/gameCenterAchievementsV2?include=versions&limit=200")
        known = {v["id"]: v for v in page.get("included", [])}
        for r in page["data"]:
            key = r["attributes"]["vendorIdentifier"]
            records[key] = r
            versions[key] = [known[v["id"]] for v in r["relationships"].get("versions", {}).get("data") or [] if v["id"] in known]
    failed = 0
    with ThreadPoolExecutor(4) as pool:
        jobs = [(e["id"], pool.submit(put, e, found and found["id"], records.get(e["id"]), versions.get(e["id"]))) for e in entries]
        for name, job in jobs:
            try:
                for line in job.result():
                    print(line)
            except Exception as error:  # the others go on; a second run does what is missing
                failed += 1
                print(f"{name}: FAILED: {error}")
    for extra in sorted(set(records) - {e["id"] for e in entries}):
        print(f"{extra}: at Apple but not in the file, left as it is")
    if WRITE and not failed:
        print("total:", ask("GET", f"/v1/gameCenterDetails/{found['id']}/gameCenterAchievementsV2?limit=200")["meta"]["paging"]["total"], "achievements at Apple")
    print("written" if WRITE else "nothing written (--write to do it)", f"- {failed} failed" if failed else "")
    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    main()
