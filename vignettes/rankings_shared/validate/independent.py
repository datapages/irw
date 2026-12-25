"""Second implementation of the page's two gains, sharing no code with pilot.py.

Plackett-Luce by Hunter's MM updates on unique ballots (not L-BFGS on log-worths, no ridge but a
tiny floor on worths), mixture by EM from two informative starts (first mark = leading candidate or not;
and first mark = second candidate or not) rather than random ones, and its own fold split.
Usage: python3 independent.py [results.json]
"""
import collections, csv, json, math, pathlib, random, sys

CACHE = pathlib.Path.home() / ".cache/irw_rank_vignette/tables"
HERE = pathlib.Path(__file__).parent
TABLES = ["rcv_burlington_20060307_mayor", "rcv_alaska_20221108_hd10", "debian_2019_gr_init_systems",
          "rcv_alaska_20221108_hd15", "haas_2023_group_leader", "pradel_2024_speech_types",
          "eurovision_2017_final", "ballondor_2023_jury"]


def read(name):
    rank = collections.defaultdict(list)
    with open(CACHE / f"{name}.csv", newline="") as fh:
        for r in csv.DictReader(fh):
            if not r["item"].startswith("("):
                rank[r["id"], r["task"]].append((int(r["resp"]), r["item"]))
    return [tuple(dict.fromkeys(i for _, i in sorted(v))) for v in rank.values()]


def mm(counts, items, iters=400):
    w = {i: 1 / len(items) for i in items}
    wins = collections.Counter()
    for b, c in counts.items():
        for i in b:
            wins[i] += c
    for _ in range(iters):
        den, everyone = collections.Counter(), 0.0
        for b, c in counts.items():
            left, cum = sum(w.values()), 0.0
            for i in b:                       # i is available up to and including its own mark
                cum += c / left
                den[i] += cum
                left = max(left - w[i], 1e-300)
            everyone += cum                   # the unmarked are available at every mark
            for i in b:
                den[i] -= cum
        new = {i: max(wins[i], 1e-3) / (den[i] + everyone) for i in items}
        s = sum(new.values())
        new = {i: v / s for i, v in new.items()}
        step = max(abs(math.log(new[i] / w[i])) for i in items)
        w = new
        if step < 1e-7:
            break
    return w


def marks(w, b):
    left, out = sum(w.values()), []
    for i in b:
        out.append(w[i] / left)
        left = max(left - w[i], 1e-300)
    return out


def em(counts, items, hard, iters=60):
    post = {b: (0.9 if b[0] == hard else 0.1) for b in counts}
    for _ in range(iters):
        wa = mm({b: c * post[b] for b, c in counts.items()}, items, 30)
        wb = mm({b: c * (1 - post[b]) for b, c in counts.items()}, items, 30)
        pi = sum(c * post[b] for b, c in counts.items()) / sum(counts.values())
        ll = 0.0
        for b, c in counts.items():
            a, z = pi * math.prod(marks(wa, b)), (1 - pi) * math.prod(marks(wb, b))
            post[b] = a / (a + z)
            ll += c * math.log(a + z)
    return ll, pi, wa, wb


def gains(name):
    ballots = read(name)
    items = sorted({i for b in ballots for i in b})
    random.Random(7).shuffle(ballots)
    tot = [0.0, 0.0, 0.0]
    m = 0
    camps = len(ballots) >= 150
    for k in range(5):
        train = collections.Counter(b for j, b in enumerate(ballots) if j % 5 != k)
        w = mm(train, items)
        if camps:
            lead = collections.Counter()
            for b, c in train.items():
                lead[b[0]] += c
            _, pi, wa, wb = max((em(train, items, h) for h, _ in lead.most_common(2)), key=lambda x: x[0])
        for b in ballots[k::5]:
            one = marks(w, b)
            if camps:
                a, z = pi, 1 - pi
                for pa, pz in zip(marks(wa, b), marks(wb, b)):
                    tot[2] += math.log((a * pa + z * pz) / (a + z))
                    a, z = a * pa, z * pz
            for p, q in enumerate(one):
                tot[0] += math.log(q)
                tot[1] -= math.log(len(items) - p)
                m += 1
    return (math.exp((tot[0] - tot[1]) / m) - 1, 1 - tot[0] / tot[1],
            math.exp((tot[2] - tot[0]) / m) - 1 if camps else None)


if __name__ == "__main__":
    ref = json.load(open(sys.argv[1] if len(sys.argv) > 1 else HERE.parent / "results_final.json"))
    for t in TABLES:
        c, s, k = gains(t)
        r = ref.get(t, {})
        f = lambda x: "   --  " if x is None else f"{x:.4f}"
        print(f"{t:38s} consensus {f(c)} / {f(r.get('gain_pl_vs_uniform'))}   share {f(s)} / {f(r.get('share_removed'))}"
              f"   camps {f(k)} / {f(r.get('gain_mix2_vs_pl'))}", flush=True)
