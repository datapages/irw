"""Single-contest numbers the page quotes, computed rather than typed. Writes facts.json.

Usage: python3 facts.py results_final.json   (after compute_final.py)
"""
import collections, json, statistics, sys
import numpy as np
from compute_a import CACHE, HERE, pilot
from compute_final import STARTS, seed_of, train_ll

R = json.load(open(HERE / sys.argv[1]))


def ballots_of(name):
    return pilot.load(CACHE / f"{name}.csv")


def by_mark(name):
    """Held-out gains split by position on the ballot, plus the two camps fitted to all ballots."""
    items, b = ballots_of(name)
    n, B = len(items), pilot.pad(b)
    pilot.RNG = np.random.default_rng(seed_of(name))
    parts = []
    for f in pilot.folds(len(b)):
        test = np.zeros(len(b), bool)
        test[f] = True
        tr, te = B[~test], B[test]
        lm, lu = pilot.choice_loglik(pilot.fit_pl(tr, n), te, n)
        fits = [pilot.fit_mix(tr, n) for _ in range(STARTS)]
        pi, th = max(fits, key=lambda x: train_ll(*x, tr))
        pos = np.broadcast_to(np.arange(te.shape[1]), te.shape)[te >= 0]
        parts.append(np.stack([lm, lu, pilot.mix_choice_loglik(pi, th, te, n), pos]))
    lm, lu, lx, pos = np.concatenate(parts, 1)
    g = lambda a, c, k: float(np.exp((a - c)[k].mean()) - 1)
    pi, th = max((pilot.fit_mix(B, n) for _ in range(STARTS)), key=lambda x: train_ll(*x, B))
    return {"first_cons": g(lm, lu, pos == 0), "later_cons": g(lm, lu, pos > 0),
            "first_camps": g(lx, lm, pos == 0), "later_camps": g(lx, lm, pos > 0),
            "pi": sorted(map(float, pi), reverse=True),
            "camp_top_worth": [float((np.exp(t) / np.exp(t).sum()).max()) for t in th]}


def second_choices(name):
    items, b = ballots_of(name)
    first = collections.Counter(x[0] for x in b)
    out = {"n": len(b), "first": {items[k]: v / len(b) for k, v in first.items()}, "then": {}}
    for k in first:
        nxt = collections.Counter(items[x[1]] if len(x) > 1 else "stop" for x in b if x[0] == k)
        tot = sum(nxt.values())
        out["then"][items[k]] = {a: v / tot for a, v in nxt.items()}
    (a, _), (c, _) = first.most_common(2)
    cont = [x for x in b if x[0] in (a, c) and len(x) > 1]
    out["other_leader_share"] = sum(x[1] in (a, c) for x in cont) / len(cont)
    return out


split = [t for t, r in R.items() if t.startswith("rcv_alaska_") and r.get("gain_mix2_vs_pl") is not None
         and r["gain_mix2_vs_pl"] > r["gain_pl_vs_uniform"]]
share = [second_choices(t)["other_leader_share"] for t in split]
hd10 = "rcv_alaska_20221108_hd10"
out = {"alaska_split_n": len(split), "alaska_other_leader_median": statistics.median(share),
       "hd10": {**second_choices(hd10), **by_mark(hd10)}}
json.dump(out, open(HERE / "facts.json", "w"), indent=1, sort_keys=True)
print(json.dumps(out, indent=1))
