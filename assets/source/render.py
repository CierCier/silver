import cairosvg, io, os, re, sys
from PIL import Image, ImageDraw, ImageFont

OUT = sys.argv[1]
S = f"{OUT}/svg"; P = f"{OUT}/png"
os.makedirs(P, exist_ok=True)

def png(svgname, w, h=None):
    return Image.open(io.BytesIO(cairosvg.svg2png(url=f"{S}/{svgname}", output_width=w,
                                                   output_height=h or w))).convert("RGBA")

def variant(base, size):
    if size <= 48: return base.replace(".svg", "-small.svg")
    if size == 64: return base.replace(".svg", "-medium.svg")
    return base

ALL = [16, 32, 48, 64, 128, 256, 512, 1024]
BIG = [128, 256, 512, 1024]
plan = {
    "badge-color": ALL, "icon-color": ALL, "icon-tile": ALL,
    "atom-ink": [16, 32, 48, 128, 256, 512, 1024], "atom-white": [16, 32, 48, 128, 256, 512, 1024],
    "atom-black": BIG, "atom-silver": BIG,
}
for name, sizes in plan.items():
    for s in sizes:
        png(variant(f"{name}.svg", s), s).save(f"{P}/{name}-{s}.png", optimize=True)

for f in sorted(os.listdir(S)):
    if f.startswith("lockup"):
        vb = re.search(r'viewBox="0 0 ([\d.]+) ([\d.]+)"', open(f"{S}/{f}").read())
        w, h = float(vb.group(1)), float(vb.group(2))
        for k in (2, 4):
            png(f, round(w * k), round(h * k)).save(f"{P}/{f[:-4]}@{k}x.png", optimize=True)

ico = [png("icon-color-small.svg", s) for s in (16, 32, 48)]
ico[2].save(f"{OUT}/favicon.ico", sizes=[(16, 16), (32, 32), (48, 48)], append_images=ico[:2])
