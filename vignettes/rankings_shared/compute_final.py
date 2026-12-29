"""The run behind the posted page. Same method as compute_a.py (pilot.py's Plackett-Luce,
5-fold held-out scoring), with three changes:

  * the two-camp mixture is fitted from STARTS random starts in every fold and the start with
    the best TRAINING likelihood is kept, so the camps gain no longer rides on one start;
  * the fold split, ballot sample and starts are seeded from the table's name, so a table's
    result does not depend on which tables ran before it;
  * the mean log-likelihoods are stored, not only their ratio. `share_removed` is
    1 - LL(model)/LL(uniform): the share of guessing's uncertainty the single order removes.

Usage: python3 compute_final.py [--cap N] [--out results_final.json] [--only t1,t2,...]
       python3 compute_final.py --shard 0/4     # one of four processes, writes results_final.s0.json
       python3 compute_final.py --merge         # fold the shard files into results_final.json
Resumable, sharded or not. Run niced with the BLAS thread variables set to 1 (see README.md).
"""
import argparse, collections, csv, hashlib, itertools, json, time
import numpy as np
from compute_a import CACHE, HERE, group_of, pilot

STARTS = 3
MIN_BALLOTS = 150


def seed_of(name):
    return int(hashlib.sha256(name.encode()).hexdigest()[:8], 16)


class SeveralQuestions(Exception):
    """The table's tasks rank different things, so there is no one list to fit an order to."""


def load(path):
    """pilot.load's result, read row by row so a large table is never held as a list of dicts.
    Raises SeveralQuestions when two tasks have no option in common."""
    by, items, lists = collections.defaultdict(list), set(), collections.defaultdict(set)
    with open(path, newline="") as fh:
        rd = csv.reader(fh)
        head = next(rd)
        a, t, i, p = (head.index(c) for c in ("id", "task", "item", "resp"))
        for row in rd:
            if row[i] not in pilot.RESERVED:
                by[row[a], row[t]].append((int(row[p]), row[i]))
                items.add(row[i])
                lists[row[t]].add(row[i])
    if any(a.isdisjoint(b) for a, b in itertools.combinations(lists.values(), 2)):
        raise SeveralQuestions(len(items))
    items = sorted(items)
    idx = {it: k for k, it in enumerate(items)}
    return items, [[idx[it] for it in dict.fromkeys(x for _, x in sorted(v))] for v in by.values()]


def train_ll(pi, thetas, B):
    L = np.stack([pilot.ballot_ll(t, B) for t in thetas], 1) + np.log(pi)
    m = L.max(1, keepdims=True)
    return float((m[:, 0] + np.log(np.exp(L - m).sum(1))).sum())


def analyse(ballots, n):
    B = pilot.pad(ballots)
    N = len(ballots)
    lm, lu, best, starts = [], [], [], [[] for _ in range(STARTS)]
    for f in pilot.folds(N):
        test = np.zeros(N, bool)
        test[f] = True
        tr, te = B[~test], B[test]
        a, b = pilot.choice_loglik(pilot.fit_pl(tr, n), te, n)
        lm.append(a)
        lu.append(b)
        if N >= MIN_BALLOTS:
            fits = [pilot.fit_mix(tr, n, K=2) for _ in range(STARTS)]
            held = [pilot.mix_choice_loglik(pi, th, te, n) for pi, th in fits]
            for s, h in zip(starts, held):
                s.append(h)
            best.append(held[int(np.argmax([train_ll(pi, th, tr) for pi, th in fits]))])
    lm, lu = np.concatenate(lm), np.concatenate(lu)
    out = {"gain_pl_vs_uniform": pilot.imv_from_ll(lm, lu), "n_marks": int(len(lm)),
           "ll_model": float(lm.mean()), "ll_uniform": float(lu.mean()),
           "share_removed": float(1 - lm.mean() / lu.mean())}
    if best:
        out["gain_mix2_vs_pl"] = pilot.imv_from_ll(np.concatenate(best), lm)
        out["camps_by_start"] = [pilot.imv_from_ll(np.concatenate(s), lm) for s in starts]
    return out


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--cap", type=int, default=20000)
    ap.add_argument("--out", default="results_final.json")
    ap.add_argument("--only", default=None)
    ap.add_argument("--shard", default=None)
    ap.add_argument("--merge", action="store_true")
    a = ap.parse_args()
    names = sorted(p.stem for p in CACHE.glob("*.csv"))
    if a.only:
        names = [x for x in names if x in set(a.only.split(","))]
    out = HERE / a.out
    results = json.load(open(out)) if out.exists() else {}
    if a.merge:
        for part in sorted(HERE.glob(f"{out.stem}.s*.json")):
            results.update(json.load(open(part)))
        out.write_text(json.dumps(results, indent=1, sort_keys=True))
        print(len(results), "of", len(names), "tables in", out.name)
        return
    if a.shard:
        k, m = map(int, a.shard.split("/"))
        prior = json.load(open(HERE / "results_a.json"))          # deal out by earlier run time
        todo = sorted((x for x in names if x not in results),
                      key=lambda x: (-prior.get(x, {}).get("secs", 0), x))
        names = todo[k::m][::-1]
        out = out.with_name(f"{out.stem}.s{k}.json")
        results = json.load(open(out)) if out.exists() else {}
    for i, name in enumerate(names, 1):
        if name in results:
            continue
        t0 = time.time()
        try:
            items, ballots = load(CACHE / f"{name}.csv")
            n, n_all = len(items), len(ballots)
            if n < 3:
                results[name] = {"group": group_of(name), "n_items": n, "skipped": "<3 items"}
                continue
            pilot.RNG = np.random.default_rng(seed_of(name))
            capped = bool(a.cap) and n_all > a.cap
            if capped:
                ballots = [ballots[k] for k in pilot.RNG.choice(n_all, a.cap, replace=False)]
            r = {"group": group_of(name), "n_items": n, "n_ballots": len(ballots),
                 "n_ballots_total": n_all, "capped": capped, "cap": a.cap, "starts": STARTS,
                 "seed": seed_of(name), "mean_marks": round(float(np.mean([len(b) for b in ballots])), 3)}
            r.update(analyse(ballots, n))
            r["secs"] = round(time.time() - t0, 1)
            results[name] = r
            print(f"[{i}/{len(names)}] {name} cons={r['gain_pl_vs_uniform']:.4f} share={r['share_removed']:.3f}"
                  f" camps={r.get('gain_mix2_vs_pl', float('nan')):.4f} {r['secs']}s", flush=True)
        except SeveralQuestions as e:
            results[name] = {"group": group_of(name), "n_items": e.args[0], "skipped": "several questions"}
        except Exception as e:                                   # noqa: BLE001
            results[name] = {"group": group_of(name), "failed": f"{type(e).__name__}: {e}"[:300]}
            print(f"[{i}/{len(names)}] {name} FAILED {e}", flush=True)
        tmp = out.with_suffix(".tmp")
        tmp.write_text(json.dumps(results, indent=1, sort_keys=True))
        tmp.replace(out)
    print("done:", sum("gain_pl_vs_uniform" in r for r in results.values()), "fitted,",
          sum("failed" in r for r in results.values()), "failed,",
          sum("skipped" in r for r in results.values()), "skipped")


if __name__ == "__main__":
    main()
