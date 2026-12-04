"""Ultimate Morpion icon: a big 3x3 grid whose centre cell holds a small game."""
import sys
from PIL import Image, ImageDraw

S = 4096
BLUE_TOP, BLUE_BOTTOM = (64, 164, 232), (31, 111, 178)
RED, WHITE = (231, 76, 60), (255, 255, 255)

def background(size):
    img = Image.new("RGB", (size, size))
    d = ImageDraw.Draw(img)
    for y in range(size):
        t = y / (size - 1)
        d.line([(0, y), (size, y)], fill=tuple(round(a + (b - a) * t) for a, b in zip(BLUE_TOP, BLUE_BOTTOM)))
    return img

def grid(d, x0, y0, size, width, color):
    third = size / 3
    for i in (1, 2):
        d.rounded_rectangle([x0 + third * i - width / 2, y0, x0 + third * i + width / 2, y0 + size], radius=width / 2, fill=color)
        d.rounded_rectangle([x0, y0 + third * i - width / 2, x0 + size, y0 + third * i + width / 2], radius=width / 2, fill=color)

def cross(d, cx, cy, r, width, color):
    d.line([(cx - r, cy - r), (cx + r, cy + r)], fill=color, width=round(width))
    d.line([(cx - r, cy + r), (cx + r, cy - r)], fill=color, width=round(width))
    for px, py in [(cx - r, cy - r), (cx + r, cy + r), (cx - r, cy + r), (cx + r, cy - r)]:
        d.ellipse([px - width / 2, py - width / 2, px + width / 2, py + width / 2], fill=color)

def ring(d, cx, cy, r, width, color):
    d.ellipse([cx - r, cy - r, cx + r, cy + r], outline=color, width=round(width))

def draw(size, margin):
    img = background(S)
    d = ImageDraw.Draw(img)
    draw_marks(d, margin)
    return img.resize((size, size), Image.LANCZOS)


def draw_marks(d, margin):
    m = S * margin
    g = S - 2 * m
    third = g / 3
    grid(d, m, m, g, S * 0.035, WHITE)
    centre = lambda c, r: (m + third * (c + 0.5), m + third * (r + 0.5))
    # big marks in four corners
    for (c, r), mark in {(0, 0): "x", (2, 0): "o", (0, 2): "o", (2, 2): "x"}.items():
        cx, cy = centre(c, r)
        if mark == "x":
            cross(d, cx, cy, third * 0.26, third * 0.15, RED)
        else:
            ring(d, cx, cy, third * 0.31, third * 0.11, WHITE)
    # the small game in the centre cell
    inner = third * 0.78
    ix, iy = m + third + (third - inner) / 2, m + third + (third - inner) / 2
    grid(d, ix, iy, inner, S * 0.012, WHITE)
    small = inner / 3
    for (c, r), mark in {(0, 0): "x", (1, 1): "x", (2, 0): "o", (0, 2): "o", (2, 2): "x"}.items():
        cx, cy = ix + small * (c + 0.5), iy + small * (r + 0.5)
        if mark == "x":
            cross(d, cx, cy, small * 0.24, small * 0.13, RED)
        else:
            ring(d, cx, cy, small * 0.28, small * 0.1, WHITE)



if __name__ == "__main__":
    import sys
    out = sys.argv[1]
    draw(1024, 0.15).save(f"{out}/icon-1024.png")
    # splash: the same art, smaller, on the plain background colour
    splash = Image.new("RGB", (2732, 2732), (240, 244, 248))
    logo = draw(820, 0.12)
    mask = Image.new("L", logo.size, 0)
    ImageDraw.Draw(mask).rounded_rectangle([0, 0, 819, 819], radius=180, fill=255)
    splash.paste(logo, ((2732 - 820) // 2, (2732 - 820) // 2), mask)
    splash.save(f"{out}/splash-2732.png")
