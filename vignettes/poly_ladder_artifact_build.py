"""Build a private-artifact copy of the rendered page: _site/vignettes/poly_ladder.html
plus the local files it names, into vignettes/poly_ladder_data/artifact/.
Header, footer and analytics are stripped (memory: quarto-html-to-artifact)."""
import re, shutil, pathlib, urllib.parse
site = pathlib.Path("_site"); page = site / "vignettes" / "poly_ladder.html"
out = pathlib.Path("vignettes/poly_ladder_data/artifact")
shutil.rmtree(out, ignore_errors=True); out.mkdir(parents=True)
h = page.read_text()
h = re.sub(r'<header id="quarto-header".*?</header>', "", h, flags=re.S)
h = re.sub(r'<footer class="footer">.*?</footer>', "", h, flags=re.S)
h = re.sub(r'<script[^>]*googletagmanager[^>]*></script>', "", h)
h = re.sub(r"<script[^>]*>[^<]*gtag\(.*?</script>", "", h, flags=re.S)
h = h.replace("../site_libs/", "site_libs/")
# Third-party widget libraries load from public CDNs (byte-identical to the
# rendered copies, checked by sha256 on 12-18) rather than being re-published.
CDN = {
  "site_libs/plotly-main-2.25.2/plotly-latest.min.js": "https://cdn.jsdelivr.net/gh/plotly/plotly.R@v4.12.0/inst/htmlwidgets/lib/plotlyjs/plotly-latest.min.js",
  "site_libs/jquery-3.5.1/jquery.min.js": "https://code.jquery.com/jquery-3.5.1.min.js",
  "site_libs/htmlwidgets-1.6.4/htmlwidgets.js": "https://cdn.jsdelivr.net/gh/ramnathv/htmlwidgets@v1.6.4/inst/www/htmlwidgets.js",
  "site_libs/plotly-binding-4.12.0/plotly.js": "https://cdn.jsdelivr.net/gh/plotly/plotly.R@v4.12.0/inst/htmlwidgets/plotly.js",
  "site_libs/typedarray-0.1/typedarray.min.js": "https://cdn.jsdelivr.net/gh/plotly/plotly.R@v4.12.0/inst/htmlwidgets/lib/typedarray/typedarray.min.js",
  "site_libs/crosstalk-1.2.2/js/crosstalk.min.js": "https://cdn.jsdelivr.net/gh/rstudio/crosstalk@v1.2.2/inst/www/js/crosstalk.min.js",
  "site_libs/crosstalk-1.2.2/css/crosstalk.min.css": "https://cdn.jsdelivr.net/gh/rstudio/crosstalk@v1.2.2/inst/www/css/crosstalk.min.css",
  "site_libs/plotly-htmlwidgets-css-2.25.2/plotly-htmlwidgets.css": "https://cdn.jsdelivr.net/gh/plotly/plotly.R@v4.12.0/inst/htmlwidgets/lib/plotlyjs/plotly-htmlwidgets.css",
}
for k, v in CDN.items():
    h = h.replace('"' + k + '"', '"' + v + '"')
files = set()
for ref in re.findall(r'(?:href|src)="([^"#?]+)', h):
    if re.match(r"(https?:|data:|mailto:|//)", ref) or ref.startswith("#"): continue
    src = (site / ref) if ref.startswith("site_libs/") else (site / "vignettes" / ref)
    if src.is_file(): files.add((ref, src))
for ref, src in files:
    dst = out / urllib.parse.unquote(ref); dst.parent.mkdir(parents=True, exist_ok=True); shutil.copy(src, dst)
    if src.suffix == ".css":   # fonts named by url(...)
        for u in re.findall(r'url\(["\']?([^"\')?#]+)', src.read_text(errors="ignore")):
            if u.startswith("data:") or u.startswith("http"): continue
            f = (src.parent / u).resolve()
            if f.is_file():
                d = (dst.parent / u); d.parent.mkdir(parents=True, exist_ok=True); shutil.copy(f, d)
meta = ('<meta name="claude:search" content="A long methods page comparing twelve polytomous item response '
        'models, from a binomial model to the nominal response model, across many datasets by out-of-sample '
        'prediction and conventional fit statistics. Readers move sliders in interactive widgets that draw '
        'category curves and thresholds, and read figures and tables of results. Also called a model ladder or '
        'model comparison study.">')
h = re.sub(r"(</title>)", r"\1\n" + meta, h, count=1)
(out / "index.html").write_text(h)
esc = [str(p) for p in out.rglob("*") if p.is_file() and p.suffix in (".js", ".css", ".html") and b"\x1b" in p.read_bytes()]
print(len(list(out.rglob("*.*"))), "files;", sum(p.stat().st_size for p in out.rglob("*") if p.is_file()) // 1024, "KB; ESC in:", esc)
