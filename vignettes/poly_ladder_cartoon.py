"""Cartoon of the model ladder for the Motivation section.

Writes poly_ladder_data/ladder_cartoon.svg: the ladder (blue) from the
binomial 1PL to the nominal model, spurs (red) branching off where they leave
it, a stick figure partway up. Strokes are drawn twice with a small random
wobble so it looks hand-drawn; the seed is fixed so the file is reproducible.
"""
import random
from pathlib import Path

random.seed(506)
BLUE, RED, INK, GREY = "#2166ac", "#d73027", "#333333", "#777777"
W, H = 900, 640
out = []


def wob(v, a=1.6):
    return v + random.uniform(-a, a)


def line(x1, y1, x2, y2, col, w=3.0, passes=2):
    for _ in range(passes):
        mx, my = (x1 + x2) / 2 + random.uniform(-2.5, 2.5), (y1 + y2) / 2 + random.uniform(-2.5, 2.5)
        out.append(f'<path d="M{wob(x1):.1f},{wob(y1):.1f} Q{mx:.1f},{my:.1f} {wob(x2):.1f},{wob(y2):.1f}" '
                   f'stroke="{col}" stroke-width="{w}" fill="none" stroke-linecap="round" opacity="0.9"/>')


def text(x, y, s, col, size=19, anchor="start", weight="normal", style="normal"):
    out.append(f'<text x="{x}" y="{y}" fill="{col}" font-size="{size}" text-anchor="{anchor}" '
               f'font-weight="{weight}" font-style="{style}">{s}</text>')


# The ladder: rails lean in a little towards the top.
RUNGS = [("Binomial 1PL", "one slope, binomial thresholds"),
         ("Binomial 2PL", "item slopes: the baseline"),
         ("+ shared dispersion ν", ""),
         ("+ item dispersion ν", ""),
         ("+ item skew λ", ""),
         ("GPCM", "every threshold free"),
         ("Nominal", "every category its own slope")]
y0, step = 560, 78
ys = [y0 - i * step for i in range(len(RUNGS))]
top, bot = ys[-1] - 40, y0 + 45
lx = lambda y: 400 + (bot - y) * 0.03   # left rail x at height y
rx = lambda y: 480 - (bot - y) * 0.03   # right rail x at height y
line(lx(bot), bot, lx(top), top, BLUE, 5)
line(rx(bot), bot, rx(top), top, BLUE, 5)
for (lab, sub), y in zip(RUNGS, ys):
    line(lx(y), y, rx(y), y, BLUE, 4)
    text(rx(y) + 22, y + 6, lab, BLUE, 21, weight="bold")
    if sub:
        text(rx(y) + 22, y + 27, sub, GREY, 15, style="italic")

# Ground.
line(60, bot, 860, bot, INK, 2, passes=1)
for x in range(80, 860, 38):
    line(x, bot, x - 12, bot + 12, "#999999", 1.2, passes=1)

# Spurs: (rung index, label, vertical offset of the label).
SPURS = [(1, "other links: cloglog, spline", 0),
         (2, "other shapes: GRSM, …", 0),
         (3, "one slope for every item", 0),
         (5, "one slope: RSM, PCM", -52),
         (5, "cumulative logits: GRM", 0),
         (5, "sequential and tree models", 52)]
for i, lab, dy in SPURS:
    y = ys[i]
    ex, ey = 290, y + dy - 6
    line(lx(y), y, ex, ey, RED, 3.2)
    out.append(f'<circle cx="{ex:.0f}" cy="{ey:.0f}" r="4" fill="{RED}"/>')
    text(ex - 10, ey + 6, lab, RED, 18, anchor="end")

# A plank on the ground: the linear factor model never leaves the floor.
line(70, bot - 10, 330, bot - 16, RED, 7)
text(200, bot - 26, "linear factor model: categories as numbers", RED, 17, anchor="middle")

# Stick figure standing on the item-ν rung, reaching for the one above.
fx, fy = 440, ys[3]
line(fx - 12, fy - 2, fx - 2, fy - 38, INK, 2.5)      # left leg
line(fx + 10, fy - 2, fx - 2, fy - 38, INK, 2.5)      # right leg
line(fx - 2, fy - 38, fx, fy - 82, INK, 2.5)          # body
line(fx, fy - 74, fx - 26, ys[4] + 2, INK, 2.5)       # arm up to the next rung
line(fx, fy - 74, fx + 24, ys[4] + 4, INK, 2.5)
out.append(f'<circle cx="{fx + 1}" cy="{fy - 96}" r="13" fill="white" stroke="{INK}" stroke-width="2.5"/>')
text(fx - 75, fy - 62, "worth the next step?", INK, 17, anchor="end", style="italic")
line(fx - 72, fy - 66, fx - 16, fy - 92, INK, 1.4, passes=1)

svg = (f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" role="img" '
       f'aria-label="Cartoon of the ladder of polytomous models with spurs" '
       f'style="width:100%;max-width:{W}px;height:auto;display:block;margin:auto">'
       '<style>text{font-family:"Patrick Hand","Comic Neue","Comic Sans MS",cursive}</style>'
       + "".join(out) + "</svg>")
Path("poly_ladder_data/ladder_cartoon.svg").write_text(svg)
print(len(svg), "bytes")
