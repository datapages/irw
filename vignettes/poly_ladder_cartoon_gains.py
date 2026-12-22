"""Small version of the ladder cartoon for "How far up is it worth climbing?".

Writes poly_ladder_data/ladder_cartoon_gains.svg: the ladder alone (no spurs),
each rung labelled with its median held-out gain over the binomial 2PL, and
each step with the change in that median from the rung below, on omega_t and
omega_c. Medians are over the current-pass tables where every rung was fit
(poly_ladder_data/poly_ladder_pooled.csv, run "new"), so the steps add up.
Strokes wobble as in poly_ladder_cartoon.py; the seed is fixed.
    python3 poly_ladder_cartoon_gains.py
"""
import csv
import random
import statistics as st
from pathlib import Path

random.seed(507)
BLUE, INK, GREY, UP, DOWN = "#2166ac", "#333333", "#777777", "#1a7a3a", "#b2182b"
RUNGS = [("binom_1pl", "Binomial 1PL"), ("binom_2pl", "Binomial 2PL"), ("s_cnu", "+ shared dispersion ν"),
         ("s_inu", "+ item dispersion ν"), ("s_inl", "+ item skew λ"), ("gpcm", "GPCM"), ("nominal", "Nominal")]

# ---- medians over the tables with every rung -----------------------------------
num = lambda s: float(s) if s not in ("", "NA") else None
d = {}
for r in csv.DictReader(open("poly_ladder_data/poly_ladder_pooled.csv")):
    if r["run"] == "new" and r["model"] in dict(RUNGS):
        d.setdefault(r["table"], {})[r["model"]] = (num(r["imv_t"]), num(r["imv_c"]))
need = [m for m, _ in RUNGS if m != "binom_2pl"]
tabs = [t for t, v in d.items() if all(m in v and None not in v[m] for m in need)]
med = {m: (0.0, 0.0) if m == "binom_2pl" else
          (st.median(d[t][m][0] for t in tabs), st.median(d[t][m][1] for t in tabs)) for m, _ in RUNGS}

# ---- drawing --------------------------------------------------------------------
W, H = 540, 440
out = []
wob = lambda v, a=1.4: v + random.uniform(-a, a)


def line(x1, y1, x2, y2, col, w=3.0, passes=2):
    for _ in range(passes):
        mx, my = (x1 + x2) / 2 + random.uniform(-2, 2), (y1 + y2) / 2 + random.uniform(-2, 2)
        out.append(f'<path d="M{wob(x1):.1f},{wob(y1):.1f} Q{mx:.1f},{my:.1f} {wob(x2):.1f},{wob(y2):.1f}" '
                   f'stroke="{col}" stroke-width="{w}" fill="none" stroke-linecap="round" opacity="0.9"/>')


def text(x, y, s, col, size=19, anchor="start", weight="normal", style="normal"):
    out.append(f'<text x="{x}" y="{y}" fill="{col}" font-size="{size}" text-anchor="{anchor}" '
               f'font-weight="{weight}" font-style="{style}">{s}</text>')


f3 = lambda x: f"{x:+.3f}".replace("-", "−")
sub_ = lambda c: f'ω<tspan dy="0.28em" font-size="72%">{c}</tspan><tspan dy="-0.28em">\u200a</tspan>'   # subscript, then back to the baseline
WT, WC = sub_("t"), sub_("c")
y0, step = 395, 56
ys = [y0 - i * step for i in range(len(RUNGS))]
top, bot = ys[-1] - 22, y0 + 26
lx = lambda y: 175 + (bot - y) * 0.03
rx = lambda y: 235 - (bot - y) * 0.03
line(lx(bot), bot, lx(top), top, BLUE, 5)
line(rx(bot), bot, rx(top), top, BLUE, 5)
line(30, bot, 520, bot, INK, 2, passes=1)
for (m, lab), y in zip(RUNGS, ys):
    line(lx(y), y, rx(y), y, BLUE, 4)
    text(rx(y) + 18, y + 1, lab, BLUE, 23, weight="bold")
    sub = "the baseline" if m == "binom_2pl" else f"{WT} {f3(med[m][0])} · {WC} {f3(med[m][1])}"
    text(rx(y) + 18, y + 20, sub, GREY, 17, style="italic")
# step gains, between rungs on the left
for i in range(1, len(RUNGS)):
    a, b = RUNGS[i - 1][0], RUNGS[i][0]
    dt, dc = med[b][0] - med[a][0], med[b][1] - med[a][1]
    ym = (ys[i - 1] + ys[i]) / 2
    text(lx(ym) - 16, ym - 1, f"{f3(dt)} {WT}", UP if dt > 0.002 else (DOWN if dt < 0 else GREY), 21, anchor="end", weight="bold")
    text(lx(ym) - 16, ym + 17, f"{f3(dc)} {WC}", GREY, 16, anchor="end")
text(18, 22, f"median gains, {len(tabs)} tables", INK, 17, style="italic")

svg = (f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" role="img" '
       f'aria-label="The model ladder with the median held-out gain at each step" '
       f'style="width:100%;max-width:{W}px;height:auto;display:block;margin:auto">'
       '<style>text{font-family:"Patrick Hand","Comic Neue","Comic Sans MS",cursive}</style>'
       + "".join(out) + "</svg>")
Path("poly_ladder_data/ladder_cartoon_gains.svg").write_text(svg)
print(len(tabs), "tables;", {m: tuple(round(x, 4) for x in v) for m, v in med.items()})
