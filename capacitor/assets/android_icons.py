"""Android launcher icons and splash images: python3 assets/android_icons.py android/app/src/main/res assets"""
import importlib.util, os, sys
from PIL import Image, ImageDraw
spec = importlib.util.spec_from_file_location("icon", os.path.join(os.path.dirname(__file__), "icon.py"))
icon = importlib.util.module_from_spec(spec); spec.loader.exec_module(icon)

res = sys.argv[1]
assets = sys.argv[2]
S = icon.S

def art(margin):
    """The drawing on a transparent canvas."""
    img = Image.new("RGBA", (S, S), (0, 0, 0, 0))
    d = ImageDraw.Draw(img)
    icon.draw_marks(d, margin)
    return img

full = Image.open(f"{assets}/icon-1024.png").convert("RGBA")
fg = art(0.25)
mono = Image.new("RGBA", (S, S), (0, 0, 0, 0))
mono.putalpha(fg.getchannel("A"))
white = Image.new("RGBA", (S, S), (255, 255, 255, 255)); white.putalpha(fg.getchannel("A"))
for dens, k in {"mdpi": 1, "hdpi": 1.5, "xhdpi": 2, "xxhdpi": 3, "xxxhdpi": 4}.items():
    d = f"{res}/mipmap-{dens}"
    n = round(48 * k)
    sq = full.resize((n, n), Image.LANCZOS)
    m = Image.new("L", (n, n), 0); ImageDraw.Draw(m).rounded_rectangle([0, 0, n - 1, n - 1], radius=round(n * 0.18), fill=255)
    out = Image.new("RGBA", (n, n), (0, 0, 0, 0)); out.paste(sq, (0, 0), m); out.save(f"{d}/ic_launcher.png")
    m = Image.new("L", (n, n), 0); ImageDraw.Draw(m).ellipse([0, 0, n - 1, n - 1], fill=255)
    out = Image.new("RGBA", (n, n), (0, 0, 0, 0)); out.paste(sq, (0, 0), m); out.save(f"{d}/ic_launcher_round.png")
    f = round(108 * k)
    fg.resize((f, f), Image.LANCZOS).save(f"{d}/ic_launcher_foreground.png")
    white.resize((f, f), Image.LANCZOS).save(f"{d}/ic_launcher_monochrome.png")

# Status-bar icon of the notifications (ic_stat_morpion): Android draws only its alpha, in white, 24 dp
note = art(0.06)
note_white = Image.new("RGBA", (S, S), (255, 255, 255, 255)); note_white.putalpha(note.getchannel("A"))
for dens, k in {"mdpi": 1, "hdpi": 1.5, "xhdpi": 2, "xxhdpi": 3, "xxxhdpi": 4}.items():
    os.makedirs(f"{res}/drawable-{dens}", exist_ok=True)
    n = round(24 * k)
    note_white.resize((n, n), Image.LANCZOS).save(f"{res}/drawable-{dens}/ic_stat_morpion.png")

splash = Image.open(f"{assets}/splash-2732.png").convert("RGB")
def crop(w, h):
    W = H = 2732
    if w / h < 1:
        cw, ch = round(H * w / h), H
    else:
        cw, ch = W, round(W * h / w)
    x, y = (W - cw) // 2, (H - ch) // 2
    return splash.crop((x, y, x + cw, y + ch)).resize((w, h), Image.LANCZOS)
sizes = {"mdpi": (320, 480), "hdpi": (480, 800), "xhdpi": (720, 1280), "xxhdpi": (960, 1600), "xxxhdpi": (1280, 1920)}
for dens, (w, h) in sizes.items():
    crop(w, h).save(f"{res}/drawable-port-{dens}/splash.png")
    crop(h, w).save(f"{res}/drawable-land-{dens}/splash.png")
crop(480, 320).save(f"{res}/drawable/splash.png")
print("ok")
