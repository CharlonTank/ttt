"""The Game Center images of achievements.json, in the style of the app's icon (capacitor/assets/icon.py).

    python3 capacitor/store/achievements/draw.py      writes one 1024 x 1024 RGB PNG per achievement next to this file

Game Center shows them in a circle: everything stays within it.
"""
import math
import sys
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent.parent / "assets"))
from icon import RED, WHITE, cross, grid, ring  # noqa: E402

S = 2048
C = S / 2
GOLD = (255, 205, 64)
BLUE = ((64, 164, 232), (31, 111, 178))
TIERS = {
    "tier_gold": ((250, 196, 60), (196, 128, 20), 1),
    "tier_platinum": ((120, 208, 204), (44, 128, 134), 2),
    "tier_diamond": ((126, 162, 250), (62, 78, 190), 3),
    "tier_master": ((178, 108, 232), (92, 36, 150), 4),
}


def background(top, bottom):
    img = Image.new("RGB", (S, S))
    d = ImageDraw.Draw(img)
    for y in range(S):
        t = y / (S - 1)
        d.line([(0, y), (S, y)], fill=tuple(round(a + (b - a) * t) for a, b in zip(top, bottom)))
    return img, d


def board(d, marks, line=None, size=S * 0.56):
    """A 3 x 3 board, `marks` its nine cells ("x", "o", "."), `line` the winning cells (first and last)."""
    x0 = C - size / 2
    third = size / 3
    centre = lambda i: (x0 + third * (i % 3 + 0.5), x0 + third * (i // 3 + 0.5))
    grid(d, x0, x0, size, S * 0.03, WHITE)
    for i, mark in enumerate(marks):
        if mark == "x":
            cross(d, *centre(i), third * 0.25, third * 0.15, RED)
        elif mark == "o":
            ring(d, *centre(i), third * 0.31, third * 0.12, WHITE)
    if line:
        (ax, ay), (bx, by) = centre(line[0]), centre(line[1])
        w = S * 0.03
        d.line([(ax, ay), (bx, by)], fill=GOLD, width=round(w))
        for px, py in ((ax, ay), (bx, by)):
            d.ellipse([px - w / 2, py - w / 2, px + w / 2, py + w / 2], fill=GOLD)


def star(d, cx, cy, r, color):
    points = []
    for i in range(10):
        a = -math.pi / 2 + i * math.pi / 5
        k = r if i % 2 == 0 else r * 0.45
        points.append((cx + k * math.cos(a), cy + k * math.sin(a)))
    d.polygon(points, fill=color)


def number(d, text):
    font = ImageFont.truetype("DejaVuSans-Bold.ttf", round(S * (0.36 if len(text) < 3 else 0.27)))
    d.text((C, C - S * 0.05), text, font=font, fill=WHITE, anchor="mm")
    for k in (-1, 0, 1):
        cross(d, C + k * S * 0.13, C + S * 0.21, S * 0.032, S * 0.022, RED)


def robot(d, crown):
    w, h, y = S * 0.44, S * 0.34, C + S * 0.05
    if crown:
        top, base = y - h / 2 - S * 0.19, y - h / 2 - S * 0.03
        d.polygon([(C - S * 0.15, base), (C - S * 0.17, top + S * 0.03), (C - S * 0.075, top + S * 0.09), (C, top),
                   (C + S * 0.075, top + S * 0.09), (C + S * 0.17, top + S * 0.03), (C + S * 0.15, base)], fill=GOLD)
    else:
        d.line([(C, y - h / 2), (C, y - h / 2 - S * 0.09)], fill=WHITE, width=round(S * 0.025))
        d.ellipse([C - S * 0.035, y - h / 2 - S * 0.14, C + S * 0.035, y - h / 2 - S * 0.07], fill=WHITE)
    for side in (-1, 1):
        x = C + side * (w / 2 + S * 0.03)
        d.rounded_rectangle([x - S * 0.025, y - S * 0.06, x + S * 0.025, y + S * 0.06], radius=S * 0.02, fill=WHITE)
    d.rounded_rectangle([C - w / 2, y - h / 2, C + w / 2, y + h / 2], radius=S * 0.06, fill=WHITE)
    # knocked out: a cross for each eye
    for side in (-1, 1):
        cross(d, C + side * S * 0.1, y - S * 0.04, S * 0.036, S * 0.026, RED)
    d.rounded_rectangle([C - S * 0.09, y + S * 0.075, C + S * 0.09, y + S * 0.1], radius=S * 0.012, fill=BLUE[1])


def tier(d, stars):
    r = S * 0.2
    y = C - S * 0.06
    ring(d, C, y, r * 1.25, S * 0.03, WHITE)
    cross(d, C, y, r * 0.55, r * 0.36, WHITE)
    for i in range(stars):
        star(d, C + (i - (stars - 1) / 2) * S * 0.12, C + S * 0.3, S * 0.052, WHITE)


def draw(name):
    top, bottom = TIERS[name][:2] if name in TIERS else BLUE
    img, d = background(top, bottom)
    if name in TIERS:
        tier(d, TIERS[name][2])
    elif name.startswith("wins_"):
        number(d, name.split("_")[1])
    elif name.startswith("bot_"):
        robot(d, name == "bot_elite")
    else:
        board(d, *{
            "first_game": ("....x....", None),
            "first_win": ("x.o.x.o.x", (0, 8)),
            "clean_win": ("x.xxxx.x.", (3, 5)),
            "comeback": ("xooox.o.x", (0, 8)),
        }[name])
    return img.resize((1024, 1024), Image.LANCZOS)


if __name__ == "__main__":
    import json

    for entry in json.loads((HERE / "achievements.json").read_text())["achievements"]:
        draw(entry["image"][:-4]).save(HERE / entry["image"], optimize=True)
        print(entry["image"])
