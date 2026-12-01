"""Generate the Silver Bohr-atom logo kit.

Mark: Bohr model of silver (Ag, Z=47), shells 2, 8, 18, 18, 1.
Wordmark: Inter Display SemiBold (SIL OFL 1.1), converted to outlines.
No masks or <text>: ring gaps are real arc gaps, and the "Ag" in the
nucleus is cut out with fill-rule evenodd, so every SVG renders anywhere.
"""
import math, os, sys
import uharfbuzz as hb
from fontTools.ttLib import TTFont
from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.pens.transformPen import TransformPen
from fontTools.pens.boundsPen import BoundsPen

OUT = sys.argv[1]
os.makedirs(f"{OUT}/svg", exist_ok=True)

INK = "#1B2130"
DARK_TEXT = "#C9CED7"
WHITE = "#FFFFFF"
BLACK = "#000000"
STAMP = "#4A5162"      # mark colour on the silver badge
NAVY = "#1B2130"

FONT_WORD = "/usr/share/fonts/opentype/inter/InterDisplay-SemiBold.otf"
FONT_NUC = "/usr/share/fonts/opentype/inter/InterDisplay-Bold.otf"

def f(x):
    s = f"{x:.2f}".rstrip("0").rstrip(".")
    return "0" if s in ("-0", "") else s

# ---------------------------------------------------------------- text
_fonts = {}
def text_path(txt, font_path, size, tracking=0.0, features=None):
    """Return (svg path d, width, cap_top, baseline_bottom) for txt at `size` (em), baseline y=0."""
    if font_path not in _fonts:
        blob = hb.Blob.from_file_path(font_path)
        _fonts[font_path] = (hb.Font(hb.Face(blob)), TTFont(font_path))
    hbf, tt = _fonts[font_path]
    upem = tt["head"].unitsPerEm
    buf = hb.Buffer(); buf.add_str(txt); buf.guess_segment_properties()
    hb.shape(hbf, buf, features or {"kern": True, "liga": True})
    gs = tt.getGlyphSet(); order = tt.getGlyphOrder()
    sc = size / upem
    pen = SVGPathPen(gs, ntos=f)
    x = 0.0
    n = len(buf.glyph_infos)
    for i, (info, pos) in enumerate(zip(buf.glyph_infos, buf.glyph_positions)):
        name = order[info.codepoint]
        tp = TransformPen(pen, (sc, 0, 0, -sc, x + pos.x_offset * sc, -pos.y_offset * sc))
        gs[name].draw(tp)
        x += pos.x_advance * sc
        if i < n - 1:
            x += tracking * size
    bp = BoundsPen(gs)
    return pen.getCommands(), x

def bbox_of(txt, font_path, size, tracking=0.0):
    hbf, tt = _fonts[font_path]
    upem = tt["head"].unitsPerEm
    buf = hb.Buffer(); buf.add_str(txt); buf.guess_segment_properties()
    hb.shape(hbf, buf, {"kern": True})
    gs = tt.getGlyphSet(); order = tt.getGlyphOrder()
    sc = size / upem
    x = 0.0; xs = []; ys = []
    for i, (info, pos) in enumerate(zip(buf.glyph_infos, buf.glyph_positions)):
        bp = BoundsPen(gs); gs[order[info.codepoint]].draw(bp)
        if bp.bounds:
            x0, y0, x1, y1 = bp.bounds
            xs += [x + x0 * sc, x + x1 * sc]; ys += [-y1 * sc, -y0 * sc]
        x += pos.x_advance * sc + (tracking * size if i < len(buf.glyph_infos) - 1 else 0)
    return min(xs), min(ys), max(xs), max(ys)

# ---------------------------------------------------------------- atom
C = 32.0
SHELLS_FULL = [  # (electrons, ring radius, electron radius, start angle deg)
    (2, 11.0, 1.55, 90),
    (8, 15.6, 1.45, 22.5),
    (18, 20.2, 1.3, 5),
    (18, 24.8, 1.3, 15),
    (1, 29.4, 2.2, 45),      # the single 5s valence electron, upper right
]
NUC_R_FULL = 7.2
RING_W_FULL = 1.15
GAP = 0.6

SHELLS_SMALL = [  # simplified for 16-48 px: nucleus, two rings, valence electron
    (2, 13.5, 3.4, 160),
    (1, 25.5, 4.4, 45),
]
NUC_R_SMALL = 8.0
RING_W_SMALL = 3.6
GAP_SMALL = 1.6

def pt(r, deg):
    a = math.radians(deg)
    return C + r * math.cos(a), C - r * math.sin(a)   # y up = positive angle

def ring_arcs(n, R, er, start, gap):
    """Path of the ring with gaps around each electron."""
    d_half = math.degrees((er + gap) / R)
    angs = [start + i * 360.0 / n for i in range(n)]
    d = []
    for i, a in enumerate(angs):
        a0 = a + d_half
        a1 = (angs[i + 1] if i + 1 < n else angs[0] + 360) - d_half
        span = a1 - a0
        # split long arcs so large-arc flags stay simple
        pieces = max(1, math.ceil(span / 170))
        x, y = pt(R, a0)
        seg = [f"M{f(x)} {f(y)}"]
        for k in range(1, pieces + 1):
            ak = a0 + span * k / pieces
            x, y = pt(R, ak)
            seg.append(f"A{f(R)} {f(R)} 0 0 0 {f(x)} {f(y)}")
        d.append("".join(seg))
    return "".join(d)

def circle_d(cx, cy, r):
    return (f"M{f(cx - r)} {f(cy)}a{f(r)} {f(r)} 0 1 0 {f(2 * r)} 0"
            f"a{f(r)} {f(r)} 0 1 0 {f(-2 * r)} 0Z")

_nuc_cache = {}
def nucleus_d(r, label):
    """Disc with label knocked out (evenodd)."""
    d = circle_d(C, C, r)
    if not label:
        return d
    key = (r, label)
    if key not in _nuc_cache:
        size = r * 1.22
        text_path("A", FONT_NUC, 1)  # load font
        x0, y0, x1, y1 = bbox_of(label, FONT_NUC, size, -0.01)
        # centre on cap height of "A" so descender of g hangs naturally
        ax0, ay0, ax1, ay1 = bbox_of("A", FONT_NUC, size)
        w = x1 - x0
        tx = C - (x0 + w / 2)
        ty = C - (ay0 + ay1) / 2 - size * 0.06
        hbf, tt = _fonts[FONT_NUC]
        upem = tt["head"].unitsPerEm; sc = size / upem
        buf = hb.Buffer(); buf.add_str(label); buf.guess_segment_properties()
        hb.shape(hbf, buf, {"kern": True})
        gs = tt.getGlyphSet(); order = tt.getGlyphOrder()
        pen = SVGPathPen(gs, ntos=f); x = 0
        for info, pos in zip(buf.glyph_infos, buf.glyph_positions):
            tp = TransformPen(pen, (sc, 0, 0, -sc, tx + x, ty))
            gs[order[info.codepoint]].draw(tp)
            x += pos.x_advance * sc - 0.01 * size
        _nuc_cache[key] = pen.getCommands()
    return d + _nuc_cache[key]

SHELLS_MED = [(n, R, er + 0.45, st) for n, R, er, st in SHELLS_FULL]
VARIANTS = {
    False: (SHELLS_FULL, RING_W_FULL, GAP, NUC_R_FULL, True),
    "medium": (SHELLS_MED, 1.6, 0.55, 7.0, False),
    True: (SHELLS_SMALL, RING_W_SMALL, GAP_SMALL, NUC_R_SMALL, False),
}
def atom_parts(small=False, label="Ag"):
    shells, rw, gap, nr, has_label = VARIANTS[small]
    if not has_label: label = None
    rings = "".join(ring_arcs(n, R, er, st, gap) for n, R, er, st in shells)
    dots = "".join(circle_d(*pt(R, st + i * 360.0 / n), er)
                   for n, R, er, st in shells for i in range(n))
    nuc = nucleus_d(nr, label)
    return rings, rw, dots, nuc

def atom_group(fill, small=False, label="Ag", transform=None):
    rings, rw, dots, nuc = atom_parts(small, label)
    t = f' transform="{transform}"' if transform else ""
    return (f'<g{t}><path d="{rings}" fill="none" stroke="{fill}" stroke-width="{f(rw)}" stroke-linecap="round"/>'
            f'<path d="{dots}" fill="{fill}"/>'
            f'<path d="{nuc}" fill="{fill}" fill-rule="evenodd"/></g>')

def grad(id_, y0, y1, stops):
    s = "".join(f'<stop offset="{o}" stop-color="{c}"/>' for o, c in stops)
    return (f'<linearGradient id="{id_}" gradientUnits="userSpaceOnUse" x1="0" y1="{f(y0)}" x2="0" y2="{f(y1)}">{s}</linearGradient>')

SILVER_MARK = [(0, "#EEF1F5"), (1, "#9AA2B0")]
SILVER_BILLET = [(0, "#F4F6F9"), (0.55, "#CBD0D8"), (1, "#A3AAB7")]

def svg(vb, w, h, body, defs=""):
    d = f"<defs>{defs}</defs>" if defs else ""
    return (f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="{vb}" width="{w}" height="{h}" '
            f'role="img" aria-label="Silver">{d}{body}</svg>\n')

def atom_svg(color, small=False, gid="s"):
    if color == "silver":
        defs = grad(gid, 1, 63, SILVER_MARK); fill = f"url(#{gid})"
    else:
        defs = ""; fill = color
    return defs, atom_group(fill, small)

# badge: atom stamped into a square silver billet (replaces billet-*)
def badge_body(style, gid="b", v=False):
    if style == "color":
        defs = grad(gid, 2, 62, SILVER_BILLET)
        t = "translate(32 32) scale(0.8) translate(-32 -32)"
        body = (f'<rect x="2" y="2" width="60" height="60" rx="13" fill="url(#{gid})"/>'
                f'<rect x="2.75" y="2.75" width="58.5" height="58.5" rx="12.25" fill="none" stroke="#FFFFFF" stroke-opacity="0.7" stroke-width="1.5"/>'
                + atom_group("#FFFFFF", v, transform=f"translate(0 0.5) {t}").replace("<g ", '<g opacity="0.8" ', 1)
                + atom_group(STAMP, v, transform=t))
        return defs, body
    c = {"ink": INK, "black": BLACK, "white": WHITE}[style]
    t = "translate(32 32) scale(0.78) translate(-32 -32)"
    body = (f'<rect x="3" y="3" width="58" height="58" rx="12" fill="none" stroke="{c}" stroke-width="3"/>'
            + atom_group(c, v, transform=t))
    return "", body

def icon_color(small=False):
    defs = grad("s", 1, 63, SILVER_BILLET)
    sc = 0.86 if small else 0.9
    body = (f'<rect x="1" y="1" width="62" height="62" rx="14" fill="url(#s)"/>'
            + atom_group("#3E4555", small, transform=f"translate(32 32) scale({sc}) translate(-32 -32)"))
    return defs, body

def icon_tile(small=False):
    defs = grad("s", 4, 60, SILVER_MARK)
    sc = 0.86 if small else 0.88
    body = (f'<rect width="64" height="64" rx="15" fill="{NAVY}"/>'
            + atom_group("url(#s)", small, transform=f"translate(32 32) scale({sc}) translate(-32 -32)"))
    return defs, body

# ---------------------------------------------------------------- wordmark
WORD_SIZE = 54.0           # em size -> cap height ~39 like the old wordmark
TRACK = 0.045
def wordmark(txt):
    d, adv = text_path(txt, FONT_WORD, WORD_SIZE, TRACK)
    x0, y0, x1, y1 = bbox_of(txt, FONT_WORD, WORD_SIZE, TRACK)
    return d, (x0, y0, x1, y1)

MAIN = "SılVER"   # S, dotless i, l, V, E, R: keeps the short-i / tall-l signature
PLAIN = "SILVER"

files = {}
def put(name, content):
    files[name] = content
    with open(f"{OUT}/svg/{name}", "w") as fh:
        fh.write(content)

# atoms (was bird-*)
for col, c in [("ink", INK), ("black", BLACK), ("white", WHITE), ("silver", "silver")]:
    defs, g = atom_svg(c)
    put(f"atom-{col}.svg", svg("0 0 64 64", 256, 256, g, defs))
for col, c in [("ink", INK), ("white", WHITE), ("black", BLACK), ("silver", "silver")]:
    defs, g = atom_svg(c, small=True)
    put(f"atom-{col}-small.svg", svg("0 0 64 64", 64, 64, g, defs))
    defs, g = atom_svg(c, small="medium")
    put(f"atom-{col}-medium.svg", svg("0 0 64 64", 64, 64, g, defs))

# badges (was billet-*)
for st in ["color", "ink", "black", "white"]:
    for v, sfx in ((False, ""), ("medium", "-medium"), (True, "-small")):
        defs, b = badge_body(st, v=v)
        put(f"badge-{st}{sfx}.svg", svg("0 0 64 64", 64, 64, b, defs))

# icons
for small, sfx in ((False, ""), ("medium", "-medium"), (True, "-small")):
    defs, b = icon_color(small); put(f"icon-color{sfx}.svg", svg("0 0 64 64", 64, 64, b, defs))
    defs, b = icon_tile(small); put(f"icon-tile{sfx}.svg", svg("0 0 64 64", 64, 64, b, defs))

# wordmarks
WM = {}
for kind, txt in [("", MAIN), ("-plain", PLAIN)]:
    d, (x0, y0, x1, y1) = wordmark(txt)
    pad = 2
    vb = (x0 - pad, y0 - pad, x1 - x0 + 2 * pad, y1 - y0 + 2 * pad)
    WM[kind] = (d, vb)
    for col, c in [("ink", INK), ("black", BLACK), ("white", WHITE), ("silver", "silver")]:
        if c == "silver":
            defs = grad("w", vb[1], vb[1] + vb[3], SILVER_MARK); fill = "url(#w)"
        else:
            defs = ""; fill = c
        vbs = " ".join(f(v) for v in vb)
        put(f"wordmark{kind}-{col}.svg",
            svg(vbs, f(vb[2] * 2), f(vb[3] * 2), f'<path d="{d}" fill="{fill}"/>', defs))

# lockups
def lockup(kind, mark_color, text_color, stacked=False):
    d, vb = WM[kind]
    if mark_color == "silver":
        defs = grad("s", 1, 63, SILVER_MARK); mfill = "url(#s)"
    else:
        defs = ""; mfill = mark_color
    mark = atom_group(mfill)
    if not stacked:
        th = 38.0                      # wordmark height inside a 64 high lockup
        sc = th / vb[3]
        tw = vb[2] * sc
        x = 64 + 18
        body = (f'<svg x="0" y="0" width="64" height="64" viewBox="0 0 64 64">{mark}</svg>'
                f'<svg x="{f(x)}" y="{f((64 - th) / 2)}" width="{f(tw)}" height="{f(th)}" viewBox="{" ".join(f(v) for v in vb)}">'
                f'<path d="{d}" fill="{text_color}"/></svg>')
        W = x + tw
        return svg(f"0 0 {f(W)} 64", f(W * 2), 128, body, defs)
    tw = 150.0
    sc = tw / vb[2]; th = vb[3] * sc
    W = tw; mx = (W - 72) / 2
    body = (f'<svg x="{f(mx)}" y="0" width="72" height="72" viewBox="0 0 64 64">{mark}</svg>'
            f'<svg x="0" y="{f(72 + 16)}" width="{f(tw)}" height="{f(th)}" viewBox="{" ".join(f(v) for v in vb)}">'
            f'<path d="{d}" fill="{text_color}"/></svg>')
    H = 72 + 16 + th
    return svg(f"0 0 {f(W)} {f(H)}", f(W * 2), f(H * 2), body, defs)

put("lockup-light.svg", lockup("", INK, INK))
put("lockup-dark.svg", lockup("", "silver", DARK_TEXT))
put("lockup-black.svg", lockup("", BLACK, BLACK))
put("lockup-white.svg", lockup("", WHITE, WHITE))
put("lockup-plain-light.svg", lockup("-plain", INK, INK))
put("lockup-plain-dark.svg", lockup("-plain", "silver", DARK_TEXT))
for col, m, t in [("light", INK, INK), ("dark", "silver", DARK_TEXT), ("black", BLACK, BLACK), ("white", WHITE, WHITE)]:
    put(f"lockup-stacked-{col}.svg", lockup("", m, t, stacked=True))

print("\n".join(sorted(files)))
