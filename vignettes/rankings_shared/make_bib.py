"""references.bib for the page, from the IRW repo's metadata/rank_biblio.csv: one entry per
distinct source (New South Wales's district files collapse to one entry per election).

Usage: python3 make_bib.py /path/to/rank_biblio.csv
"""
import csv, json, pathlib, re, sys
HERE = pathlib.Path(__file__).parent
METHODS = """@article{plackett1975,
  author = {Plackett, R. L.}, title = {The Analysis of Permutations}, journal = {Applied Statistics},
  volume = {24}, number = {2}, pages = {193--202}, year = {1975}, doi = {10.2307/2346567}
}

@book{luce1959,
  author = {Luce, R. Duncan}, title = {Individual Choice Behavior: A Theoretical Analysis},
  publisher = {Wiley}, year = {1959}
}

@article{turner2020,
  author = {Turner, Heather L. and van Etten, Jacob and Firth, David and Kosmidis, Ioannis},
  title = {Modelling rankings in {R}: the {PlackettLuce} package}, journal = {Computational Statistics},
  volume = {35}, number = {3}, pages = {1027--1057}, year = {2020}, doi = {10.1007/s00180-020-00959-3}
}
"""
rows = {r["table"].lower(): r["BibTex"].strip()
        for r in csv.DictReader(open(sys.argv[1], encoding="utf-8-sig"))}
keys, used = {}, set()
fitted = {t for t, r in json.load(open(HERE / "results_a.json")).items() if "skipped" not in r}
for name in sorted(fitted):
    b = rows[name.lower()]
    if name.startswith("rcv_nsw_"):
        y = name[8:12]
        b = ("@misc{X,\n  author = {{NSW Electoral Commission}},\n  title = {%s {NSW} State Election results, "
             "Legislative Assembly preference data, all districts},\n  year = {%s},\n"
             "  url = {https://pastvtr.elections.nsw.gov.au/}\n}" % (y, y))
    body = re.sub(r"^@(\w+)\{[^,]*,", r"@\1{KEY,", b)
    if body in keys:
        continue
    a = re.search(r"author\s*=\s*\{+\s*([^,}]+)", b)
    y = re.search(r"year\s*=\s*\{?(\d{4})", b)
    base = re.sub(r"\W", "", a[1].split()[-1].lower() if a else "source") + (y[1] if y else "")
    k, i = base, 0
    while k in used:
        i += 1
        k = f"{base}_{i}"
    used.add(k)
    keys[body] = k
    if name in sys.argv[2:]:
        print(name, k)
out = HERE.parent / "rankings_shared_data" / "references.bib"
out.write_text(METHODS + "\n" + "\n\n".join(b.replace("KEY", k, 1) for b, k in keys.items()) + "\n")
print(len(keys), "sources:", *sorted(used))
