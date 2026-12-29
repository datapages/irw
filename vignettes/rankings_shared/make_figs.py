"""Build the draft artifact's figures and tables from results_a.json.

Emits one HTML fragment file per piece into build/, so assembling the page is a
concatenation and a rerun after more tables land is one command.
Usage: python3 make_figs.py
"""
import json, math, pathlib, statistics as st, collections, html

HERE = pathlib.Path(__file__).parent
BUILD = HERE / "build"
BUILD.mkdir(exist_ok=True)

FAMILY = {"irv": "election", "stv": "election", "sequential": "election", "bottoms_up": "election",
          "condorcet": "debian", "jury": "jury", "survey": "survey"}
PANELS = [("election", "Ranked-choice elections", "IRV and STV contests: New South Wales, 35 US jurisdictions and a few French experimental votes"),
          ("debian", "Debian developer votes", "Condorcet ballots on project resolutions"),
          ("jury", "Juries", "Eurovision: five jurors per country rank every act; Ballon d'Or: one journalist per country"),
          ("survey", "Survey rankings", "ranking questions put to respondents")]


def group_of(name):
    return name.split("_")[1] if name.startswith("rcv_") else name.split("_")[0]


def spearman(xs, ys):
    def ranks(v):
        order = sorted(range(len(v)), key=lambda i: v[i])
        rk = [0.0] * len(v)
        i = 0
        while i < len(v):
            j = i
            while j + 1 < len(v) and v[order[j + 1]] == v[order[i]]:
                j += 1
            for k in range(i, j + 1):
                rk[order[k]] = (i + j) / 2 + 1
            i = j + 1
        return rk
    rx, ry = ranks(xs), ranks(ys)
    mx, my = sum(rx) / len(rx), sum(ry) / len(ry)
    num = sum((a - mx) * (b - my) for a, b in zip(rx, ry))
    den = (sum((a - mx) ** 2 for a in rx) * sum((b - my) ** 2 for b in ry)) ** 0.5
    return num / den


def load():
    res = json.load(open(HERE / "results_a.json"))
    meta = json.load(open(HERE / "design_meta.json"))
    rows = []
    for name, r in sorted(res.items()):
        if "gain_pl_vs_uniform" not in r:
            continue
        r = dict(r)
        r["group"] = group_of(name)
        m = meta.get(name, {})
        rows.append({"table": name, "fam": FAMILY.get(m.get("method"), "other"), "group": r["group"],
                     "method": m.get("method", "?"), "juris": m.get("jurisdiction", ""),
                     "office": m.get("office", ""), "items": r["n_items"],
                     "ballots": r["n_ballots"], "ballots_all": r.get("n_ballots_total"),
                     "marks": r["mean_marks"], "capped": r.get("capped", False),
                     "cons": r["gain_pl_vs_uniform"], "camps": r.get("gain_mix2_vs_pl")})
    return rows


# ---- tiny SVG scatter helper ---------------------------------------------------
def logscale(lo, hi, px0, px1):
    a, b = math.log10(lo), math.log10(hi)
    return lambda v: px0 + (px1 - px0) * (math.log10(max(v, lo)) - a) / (b - a)


def ticks(lo, hi):
    out = []
    e = math.floor(math.log10(lo))
    while 10 ** e <= hi * 1.001:
        for mult in (1, 2, 5):
            v = mult * 10 ** e
            if lo * 0.999 <= v <= hi * 1.001:
                out.append(v)
        e += 1
    return out


def fmt(v):
    if v >= 1:
        return f"{v:g}"
    return f"{v:g}".lstrip("0") or "0"


def scatter(rows, xk, yk, xlab, ylab, xlim, ylim, w=330, h=250, diag=False,
            labels=(), title="", rug=()):
    pad_l, pad_b, pad_t, pad_r = 44, 36, 20 if title else 8, 14
    x = logscale(xlim[0], xlim[1], pad_l, w - pad_r)
    y = logscale(ylim[0], ylim[1], h - pad_b, pad_t)
    s = [f'<svg viewBox="0 0 {w} {h}" class="fig" role="img" aria-label="{html.escape(xlab)} against {html.escape(ylab)}">']
    if title:
        s.append(f'<text x="{pad_l}" y="13" class="pt">{html.escape(title)}</text>')
    # grid + ticks
    for v in ticks(*xlim):
        px = x(v)
        s.append(f'<line x1="{px:.1f}" y1="{pad_t}" x2="{px:.1f}" y2="{h-pad_b}" class="grid"/>')
        s.append(f'<text x="{px:.1f}" y="{h-pad_b+14}" class="tk" text-anchor="middle">{fmt(v)}</text>')
    for v in ticks(*ylim):
        py = y(v)
        s.append(f'<line x1="{pad_l}" y1="{py:.1f}" x2="{w-pad_r}" y2="{py:.1f}" class="grid"/>')
        s.append(f'<text x="{pad_l-6:.1f}" y="{py+3.5:.1f}" class="tk" text-anchor="end">{fmt(v)}</text>')
    if diag:
        s.append(f'<line x1="{x(max(xlim[0], ylim[0])):.1f}" y1="{y(max(xlim[0], ylim[0])):.1f}"'
                 f' x2="{x(min(xlim[1], ylim[1])):.1f}" y2="{y(min(xlim[1], ylim[1])):.1f}" class="diag"/>')
    s.append(f'<line x1="{pad_l}" y1="{h-pad_b}" x2="{w-pad_r}" y2="{h-pad_b}" class="axis"/>')
    s.append(f'<line x1="{pad_l}" y1="{pad_t}" x2="{pad_l}" y2="{h-pad_b}" class="axis"/>')
    for r in rows:
        xv, yv = r[xk], r[yk]
        if xv is None or yv is None:
            continue
        s.append(f'<circle cx="{x(xv):.1f}" cy="{y(yv):.1f}" r="3.6" class="pt-mark" tabindex="0"'
                 f' data-t="{html.escape(r["table"])}" data-j="{html.escape(r["juris"])}"'
                 f' data-cons="{r["cons"]:.3f}" data-camps="{"" if r["camps"] is None else f"{r["camps"]:.3f}"}"'
                 f' data-n="{r["items"]}" data-b="{r["ballots_all"] or r["ballots"]:,}" data-m="{r["marks"]:.2f}"'
                 f' data-cap="{"1" if r["capped"] else ""}"/>')
    for r in rug:
        xv = r[xk]
        if xv is None:
            continue
        s.append(f'<path d="M{x(xv)-4:.1f},{h-pad_b+1} l4,-7 l4,7 z" class="pt-rug" tabindex="0"'
                 f' data-t="{html.escape(r["table"])}" data-j="{html.escape(r["juris"])}"'
                 f' data-cons="{r["cons"]:.3f}" data-camps=""'
                 f' data-n="{r["items"]}" data-b="{r["ballots_all"] or r["ballots"]:,}" data-m="{r["marks"]:.2f}"'
                 f' data-cap="{"1" if r["capped"] else ""}"/>')
    for tbl, text, dx, dy in labels:
        r = next((q for q in rows if q["table"] == tbl), None)
        if r is None:
            r = next((q for q in rug if q["table"] == tbl), None)
            if r is None or r[xk] is None:
                continue
            px, py = x(r[xk]), h - pad_b - 10
        elif r[xk] is None or r[yk] is None:
            continue
        else:
            px, py = x(r[xk]), y(r[yk])
        s.append(f'<circle cx="{px:.1f}" cy="{py:.1f}" r="3.6" class="pt-mark hi" tabindex="0"'
                 f' data-t="{html.escape(r["table"])}" data-j="{html.escape(r["juris"])}"'
                 f' data-cons="{r["cons"]:.3f}" data-camps="{"" if r["camps"] is None else f"{r["camps"]:.3f}"}"'
                 f' data-n="{r["items"]}" data-b="{r["ballots_all"] or r["ballots"]:,}" data-m="{r["marks"]:.2f}"'
                 f' data-cap="{"1" if r["capped"] else ""}"/>')
        anchor = "end" if dx < 0 else "start"
        s.append(f'<text x="{px+dx:.1f}" y="{py+dy:.1f}" class="lab" text-anchor="{anchor}"'
                 f' pointer-events="none">{html.escape(text)}</text>')
    s.append(f'<text x="{(pad_l+w-pad_r)/2:.0f}" y="{h-4}" class="ax" text-anchor="middle">{html.escape(xlab)}</text>')
    s.append(f'<text x="11" y="{(pad_t+h-pad_b)/2:.0f}" class="ax" text-anchor="middle"'
             f' transform="rotate(-90 11 {(pad_t+h-pad_b)/2:.0f})">{html.escape(ylab)}</text>')
    s.append("</svg>")
    return "".join(s)


def main():
    rows = load()
    res = json.load(open(HERE / "results_a.json"))
    with_camps = [r for r in rows if r["camps"] is not None]
    xlim = (0.003, 25)
    ylim = (0.001, 2.0)

    # Figure 1: small multiples, consensus against camps, one panel per family
    panels = []
    for fam, title, sub in PANELS:
        rs = [r for r in with_camps if r["fam"] == fam]
        no_camps = [r for r in rows if r["fam"] == fam and r["camps"] is None]
        n_fam = sum(1 for r in rows if r["fam"] == fam)
        if not rs and not no_camps:
            continue
        lab = []
        if fam == "election":
            lab = [("rcv_burlington_20060307_mayor", "Burlington 2006", 9, 4),
                   ("rcv_alaska_20221108_hd10", "Alaska HD10", -8, -6),
                   ("rcv_mpls_20131105_mayor", "Mpls mayor 2013", -8, -12),
                   ("rcv_easthampton_20211102_mayor", "Easthampton 2021", -8, 4)]
        if fam == "jury":
            lab = [("eurovision_2017_final", "Eurovision 2017", 7, -4),
                   ("ballondor_2023_jury", "Ballon d'Or 2023", -6, -4)]
        panels.append(
            f'<figure class="panel"><div class="fig-wrap">'
            + scatter(rs, "cons", "camps", "consensus gain", "camps gain", xlim, ylim,
                      diag=True, labels=lab, rug=no_camps)
            + f'</div><figcaption><strong>{html.escape(title)}</strong> '
              f'<span class="n">{n_fam} tables</span><br>{html.escape(sub)}'
              + ('' if not no_camps else
                 f'<br><span class="n">{len(no_camps)} with under 150 ballots, too few to fit two camps. '
                 f'They are the triangles: placed at their consensus gain, with no camps gain to show (not a gain of zero)</span>')
              + '</figcaption></figure>')
    n_floor = sum(1 for r in with_camps if r["camps"] <= ylim[0])
    note = (f'<p class="fig-note">Both axes are logarithmic and clipped at the plotted range. '
            f'The dashed line is where the second order is worth as much as the first. '
            f'Hollow triangles on the bottom rule are tables with under 150 ballots, '
            f'placed at their consensus gain with no camps gain. '
            f'{n_floor} tables sit on the bottom rule, meaning a camps gain at or below '
            f'{ylim[0]:g} ({sum(1 for r in with_camps if r["camps"] < 0)} of them negative: the mixture lost on held-out ballots). '
            + (f'{n_left} tables sit on the left rule with a consensus gain at or below {xlim[0]:g}.</p>'
               if (n_left := sum(1 for r in with_camps if r["cons"] <= xlim[0])) else '</p>'))
    (BUILD / "fig_cloud.html").write_text(
        '<figure class="figset"><figcaption class="fignum">Figure 1. Consensus gain against camps gain, '
        f'one point per table, {len(with_camps)} tables with at least 150 ballots as dots and the '
        f'{len(rows) - len(with_camps)} smaller ones as triangles on the bottom rule. Hover or tap a mark '
        'for its numbers.</figcaption>'
        '<div class="grid-2">' + "".join(panels) + "</div>" + note + '</figure>')

    fams_rows_elec = [r for r in rows if r["fam"] == "election"]
    # Figure 2: the field-concentration confound
    f2 = scatter(rows, "items", "cons", "candidates on the ballot", "consensus gain",
                 (2.5, 90), xlim,
                 labels=[("rcv_mpls_20131105_mayor", "Minneapolis mayor 2013 (35)", -8, -5),
                         ("rcv_easthampton_20211102_mayor", "Easthampton 2021 (67, mostly write-ins)", -8, 4),
                         ("rcv_cambridge_20231107_school", "Cambridge school 2023 (45)", -8, 12),
                         ("ballondor_2023_jury", "Ballon d'Or 2023 (25)", 8, 4),
                         ("eurovision_2017_final", "Eurovision 2017 (26)", -8, 4),
                         ("rcv_burlington_20060307_mayor", "Burlington 2006 (6)", 8, 4)],
                 w=680, h=300)
    (BUILD / "fig_items.html").write_text(
        '<figure class="figset"><figcaption class="fignum">Figure 2. Consensus gain against the number of '
        f'candidates on the ballot, all {len(rows)} fitted tables. Spearman &rho; = +{spearman([r["items"] for r in rows], [r["cons"] for r in rows]):.2f} '
        f'over the corpus, +{spearman([r["items"] for r in fams_rows_elec], [r["cons"] for r in fams_rows_elec]):.2f} within elections.</figcaption>'
        f'<div class="fig-wrap wide">{f2}</div></figure>')

    # Extremes table
    def row_html(r):
        camps = "—" if r["camps"] is None else f"{r['camps']:.3f}"
        return ("<tr><td class='mono'>" + html.escape(r["table"]) + "</td>"
                f"<td>{r['items']}</td><td>{r['ballots']:,}{'*' if r['capped'] else ''}</td>"
                f"<td>{r['marks']:.2f}</td><td>{r['cons']:.3f}</td><td>{camps}</td></tr>")

    top = sorted(rows, key=lambda r: -r["cons"])[:6]
    bot = sorted(rows, key=lambda r: r["cons"])[:6]
    camps_led = sorted([r for r in with_camps if r["camps"] > r["cons"]],
                       key=lambda r: -(r["camps"] / max(r["cons"], 1e-9)))[:6]
    head = ("<thead><tr><th>table</th><th>cand.</th><th>ballots</th><th>marks/ballot</th>"
            "<th>consensus</th><th>camps</th></tr></thead>")
    parts = []
    for cap, rs in [("Most shared", top), ("Least shared", bot),
                    ("Camps beat consensus", camps_led)]:
        parts.append(f'<h4>{cap}</h4><div class="t-wrap"><table>{head}<tbody>'
                     + "".join(row_html(r) for r in rs) + "</tbody></table></div>")
    (BUILD / "tables.html").write_text("".join(parts))

    # Numbers the prose needs
    fams = collections.defaultdict(list)
    groups = collections.defaultdict(list)
    for r in rows:
        fams[r["fam"]].append(r)
        groups[r["group"]].append(r)
    nn = [r for r in fams["election"] if r["group"] != "nsw"]
    stats = {"n_fitted": len(rows), "n_with_camps": len(with_camps),
             "n_capped": sum(1 for r in rows if r["capped"]),
             "camps_beat": sum(1 for r in with_camps if r["camps"] > r["cons"]),
             "by_family": {f: {"n": len(rs),
                               "cons_med": round(st.median(r["cons"] for r in rs), 3),
                               "cons_min": round(min(r["cons"] for r in rs), 3),
                               "cons_max": round(max(r["cons"] for r in rs), 3),
                               "camps_med": round(st.median([r["camps"] for r in rs if r["camps"] is not None]), 3)
                               if any(r["camps"] is not None for r in rs) else None}
                           for f, rs in fams.items()},
             "ballots_total": sum(r["ballots_all"] or r["ballots"] for r in rows),
             "n_results": len(res),
             "skipped": collections.Counter(group_of(n) for n, r in res.items() if "skipped" in r),
             "n_skipped": sum(1 for r in res.values() if "skipped" in r),
             "n_failed": sum(1 for r in res.values() if "failed" in r),
             "camps_neg": sum(1 for r in with_camps if r["camps"] < 0),
             "n_floor": n_floor,
             "rho_items_cons_all": round(spearman([r["items"] for r in rows], [r["cons"] for r in rows]), 3),
             "rho_items_cons_elec": round(spearman([r["items"] for r in fams["election"]],
                                                   [r["cons"] for r in fams["election"]]), 3),
             "elec_by_items": {lab: {"n": len(rs), "cons_med": round(st.median(r["cons"] for r in rs), 3)}
                               for lab, lo, hi in [("3", 3, 3), ("4-5", 4, 5), ("6-9", 6, 9), ("10+", 10, 999)]
                               for rs in [[r for r in fams["election"] if lo <= r["items"] <= hi]] if rs},
             "elec_nonnsw": {"n": len(nn), "cons_med": round(st.median(r["cons"] for r in nn), 3),
                             "n_camps": sum(1 for r in nn if r["camps"] is not None),
                             "camps_beat": sum(1 for r in nn if r["camps"] is not None and r["camps"] > r["cons"])},
             "n_election_groups": len({r["group"] for r in fams["election"]}),
             "by_group": {g: {"n": len(rs), "n_camps": sum(1 for r in rs if r["camps"] is not None),
                              "camps_beat": sum(1 for r in rs if r["camps"] is not None and r["camps"] > r["cons"]),
                              "cons_med": round(st.median(r["cons"] for r in rs), 3),
                              "camps_med": round(st.median([r["camps"] for r in rs if r["camps"] is not None]), 3)
                              if any(r["camps"] is not None for r in rs) else None,
                              "items_med": st.median(r["items"] for r in rs),
                              "marks_med": round(st.median(r["marks"] for r in rs), 2)}
                          for g, rs in sorted(groups.items(), key=lambda kv: -len(kv[1]))}}
    (BUILD / "stats.json").write_text(json.dumps(stats, indent=1))
    print(json.dumps(stats, indent=1))


if __name__ == "__main__":
    main()
