"""Builds the shape-ladder widgets for poly_ladder.qmd from the earlier
results page (github.com/ben-domingue/binomial-model, branch shape-ladder-collab,
scratch/ladder_site/index.html; live as a Claude artifact).

Writes poly_ladder_data/widgets/{css,map,one,five,results,script}.html.
The CSS is scoped under .sl so it does not restyle the site page; section
headings become plain divs (the page's own headings carry the TOC); the
results are read from window.SL_RES, set inline by the page.

Usage: python3 poly_ladder_widgets_build.py <index.html>
"""
import re, sys, pathlib
src = pathlib.Path(sys.argv[1]).read_text()
out = pathlib.Path("poly_ladder_data/widgets"); out.mkdir(parents=True, exist_ok=True)

# ---- CSS: second <style> block, scoped ----
styles = re.findall(r"<style>(.*?)</style>", src, re.S); css = styles[-1]
css = re.sub(r"/\*.*?\*/", "", css, flags=re.S)
def scope_rules(block):
    res = []
    for m in re.finditer(r"([^{}]+)\{([^{}]*)\}", block):
        sel, body = m.group(1).strip(), m.group(2)
        sels = []
        for s in sel.split(","):
            s = s.strip()
            if s.startswith(":root[data-theme"): continue
            if s in (":root", "body"): sels.append(".sl")
            elif s == "*": sels.append(".sl *")
            elif s in ("h1", "h2"): sels.append(".sl .sl-" + s)
            else: sels.append(".sl " + s)
        if sels: res.append(",".join(sels) + "{" + body + "}")
    return "\n".join(res)
parts, pos = [], 0
for m in re.finditer(r"@media[^{]+\{((?:[^{}]*\{[^{}]*\})*)\s*\}", css):
    parts.append(scope_rules(css[pos:m.start()]))
    parts.append(css[m.start():m.start() + css[m.start():].index("{") + 1] + scope_rules(m.group(1)) + "}")
    pos = m.end()
parts.append(scope_rules(css[pos:]))
scoped = "\n".join(parts).replace("color-scheme:light dark", "color-scheme:light")
scoped += "\n.sl{font-size:15px;line-height:1.55;margin:1rem 0 1.5rem}.sl .band{padding:0}.sl .wrap{max-width:none}"
(out / "css.html").write_text("<style>\n" + scoped + "\n</style>\n")

# ---- HTML sections ----
secs = re.findall(r'<section class="band"><div class="wrap">(.*?)</div></section>', src, re.S)
names = ["intro", "map", "one", "five", "results"]
for n, body in zip(names, secs):
    if n == "intro": continue
    body = re.sub(r"<h2>(.*?)</h2>", r'<div class="sl-h2">\1</div>', body)
    body = body.replace("on the 50-dataset sample", "on the 150-table shape-ladder run")
    body = re.sub(r"Same 50 randomly drawn datasets, holdout and scoring as the GRSM comparison:",
                  "The 150 tables of the earlier shape-ladder run (IRW v252), with", body)
    body = body.replace("Rows marked “running” fill in when the ladder run finishes.", "")
    body = body.replace("3. Results: 50 datasets, IMV vs Binom 2PL", "Table by table")
    (out / f"{n}.html").write_text('<div class="sl">' + body + "</div>\n")

# ---- script ----
script = re.findall(r"<script>(.*?)</script>", src, re.S)[-1]
script = script.replace("fetch('results.json').then(r=>r.json())", "Promise.resolve(window.SL_RES)")
# the colour variables are scoped under .sl here, not on <body>
script = script.replace("const css=n=>getComputedStyle(document.body).getPropertyValue(n).trim();",
  "const css=n=>{const v=getComputedStyle(document.querySelector('.sl')||document.body).getPropertyValue(n).trim();"
  "const m=v.match(/^light-dark\\(\\s*([^,]+),/);return m?m[1].trim():v};")
assert "light-dark" in script
# rows from this run (src "new", e.g. the nominal model) are drawn in another colour
a = "const p={x:r[idx],y:i+jy,ds:r.dataset};"
assert a in script; script = script.replace(a, "const p={x:r[idx],y:i+jy,ds:r.dataset,src:r.src};")
b = "{data:pts,backgroundColor:acc+'66',borderColor:acc,"
assert b in script
script = script.replace(b, "{data:pts,backgroundColor:c=>c.raw&&c.raw.src==='new'?item+'88':acc+'66',"
                           "borderColor:c=>c.raw&&c.raw.src==='new'?item:acc,")
cdn = re.search(r'<script src="([^"]+chart[^"]+)"></script>', src).group(1)
# rows from this run never count as "still running" and never narrow the
# "finished by every model" set; they are drawn for whichever tables have them
c1 = "function setCommon(){const cnt={},by={};RES.forEach(r=>{cnt[r.model]"
assert c1 in script
script = script.replace(c1, "let NEWM=new Set();function setCommon(){const cnt={},by={};RES.forEach(r=>{if(r.src==='new'){NEWM.add(r.model);return}cnt[r.model]")
script = script.replace("datasets have every model so far", "datasets have every main model")
# pooled results: models differ in table counts; nothing is "still running"
script = script.replace("PEND=new Set(Object.keys(cnt).filter(m=>cnt[m]<0.8*mx));", "PEND=new Set();")
c2 = "const rows=id=>(common&&PEND.has(id))?[]:RES.filter(r=>r.model===id&&(kf==='all'||r.K==kf)&&(!common||!COMMON||COMMON.has(r.dataset)));"
assert c2 in script
script = script.replace(c2, "const rows=id=>(common&&PEND.has(id))?[]:RES.filter(r=>r.model===id&&(kf==='all'||r.K==kf)&&(NEWM.has(id)||!common||!COMMON||COMMON.has(r.dataset)));")
# sample-size filter on the results chart (Ben, 12-17)
c3 = "(kf==='all'||r.K==kf)&&"
assert c3 in script
script = script.replace(c3, "(kf==='all'||r.K==kf)&&nOK(r)&&", 1)
NB = "const NBINS={'all':[0,Infinity],'< 500':[0,500],'500–1,000':[500,1000],'1,000–3,000':[1000,3000],'3,000+':[3000,Infinity]};let nf='all';const nOK=r=>{const b=NBINS[nf];return r.N>=b[0]&&r.N<b[1]};\n"
c4 = "const rows=id=>"
assert c4 in script
script = script.replace(c4, NB + c4, 1)
c5 = "const setKR=k=>{kf=k;kButtons($('kR'),['all',3,4,5,6,7],kf,setKR);drawRes()};"
assert c5 in script
script = script.replace(c5, c5 + "\nconst setNR=k=>{nf=k;kButtons($('nR'),Object.keys(NBINS),nf,setNR);drawRes()};", 1)
script = script.replace("\nsetKR('all');", "\nnf='all';kButtons($('nR'),Object.keys(NBINS),nf,setNR);\nsetKR('all');", 1)
# colour dots by slope (red one slope, blue item slopes), as in the static figures
script = script.replace('const p={x:r[idx],y:i+jy,ds:r.dataset,src:r.src};', 'const p={x:r[idx],y:i+jy,ds:r.dataset,src:r.src,sh:r.sh};')
script = script.replace("backgroundColor:c=>c.raw&&c.raw.src==='new'?item+'88':acc+'66'", "backgroundColor:c=>c.raw&&c.raw.sh?'#d7302788':'#2166ac66'")
script = script.replace("borderColor:c=>c.raw&&c.raw.src==='new'?item:acc", "borderColor:c=>c.raw&&c.raw.sh?'#d73027':'#2166ac'")
# row order from the page (ladder first, then spurs)
script = script.replace("let RORDER=['s_cnu','s_cnl','grsm','s_inu','s_inu_cl','s_inl','gpcm','sa_binom','sa_cnu','sa_cnl','sa_grsm','sa_inu','sa_inu_cl','sa_inl','gpcm_eqa','cmb_inu','grm','grm_eqa','grsm_cum'];", "let RORDER=window.SL_ORDER?[...window.SL_ORDER]:['s_cnu','s_cnl','grsm','s_inu','s_inu_cl','s_inl','gpcm','sa_binom','sa_cnu','sa_cnl','sa_grsm','sa_inu','sa_inu_cl','sa_inl','gpcm_eqa','cmb_inu','grm','grm_eqa','grsm_cum'];")
script = script.replace("function addContrib(){RES.forEach(r=>{if(!RORDER.includes(r.model)){RORDER.push(r.model);RNAME[r.model]=r.label||r.model;PFX[r.model]=r.params||'—'}})}", "function addContrib(){RES.forEach(r=>{if(!RORDER.includes(r.model))RORDER.push(r.model);if(!RNAME[r.model]){RNAME[r.model]=r.label||r.model;PFX[r.model]=r.params||'—'}})}")
# Params column of the results table: formulas for the models outside the grid (the fallback gave them all the cumulative GRSM's count)
script = script.replace("id==='cmb_inu'?'3J':id==='grm'?'KJ':id==='grm_eqa'?'(K − 1)J + 1':'2J + K − 2';", "({nominal:'2(K − 1)J',grm:'KJ',grm_eqa:'(K − 1)J + 1',grsm_cum:'2J + K − 2',tutz:'KJ',tree:'KJ',cmb_inu:'3J',binom_1pl_cll:'J + 1',np_spline:'—',linfa:'3J'})[id]||'—';")
# model map: ladder/spur edges and the off-grid panel
script = script.replace('const at=(r,c)=>MODELS.find(m=>m.row===r&&m.col===c);', "const at=(r,c)=>MODELS.find(m=>m.row===r&&m.col===c);const LAD=new Set(['binom_2pl','sa_binom','s_cnu','s_inu','s_inl','gpcm','nominal']);")
script = script.replace('h+=`<button class="cell${m.id===\'binom_2pl\'?\' binom\':\'\'}${m.id===selModel?\' sel\':\'\'}" data-m="${m.id}">', 'h+=`<button class="cell ${LAD.has(mid)?\'lad\':\'spur\'}${m.id===\'binom_2pl\'?\' binom\':\'\'}${m.id===selModel?\' sel\':\'\'}" data-m="${m.id}">')
script = script.replace(" $('map').innerHTML=h;", ' const OFF=[[\'Bottom of the ladder\',[\'sa_binom\']],[\'Top of the ladder\',[\'nominal\']],[\'Cumulative (graded)\',[\'grm\',\'grm_eqa\',\'grsm_cum\']],[\'Sequential and tree\',[\'tutz\',\'tree\']],[\'Other threshold shapes\',[\'cmb_inu\']],[\'Other binomial links\',[\'binom_1pl_cll\',\'np_spline\']],[\'Linear factor model\',[\'linfa\']]];\n const PX={sa_binom:\'J + 1\',nominal:\'2(K − 1)J\',grm:\'KJ\',grm_eqa:\'(K − 1)J + 1\',grsm_cum:\'2J + K − 2\',tutz:\'KJ\',tree:\'KJ\',cmb_inu:\'3J\',binom_1pl_cll:\'J + 1\',np_spline:\'—\',linfa:\'3J\'};\n let x=\'<div class="offhd">Outside the grid</div><div class="off">\';\n OFF.forEach(([g,ids])=>{const cards=ids.map(id=>{const rr=rows(id);if(!rr.length&&!RES.some(r=>r.model===id))return \'\';\n  const vc=rr.length?`<b>${f3(med(rr.map(q=>q.imv_c)))}</b> ω<sub>c</sub> · ${f3(med(rr.map(q=>q.imv_t)))} ω<sub>t</sub> <span class="ps">(${rr.length} tables)</span>`:\'<span class="pd">no tables in this selection</span>\';\n  return `<div class="cell xcell ${LAD.has(id)?\'lad\':\'spur\'}"><span class="nm">${id===\'sa_binom\'?\'Binomial 1PL\':(RNAME[id]||id)}</span><span class="ps">${PX[id]||\'—\'} params</span><span class="rs">${vc}</span></div>`}).join(\'\');\n  if(cards)x+=`<div class="offg"><div class="offgl">${g}</div><div class="offc">${cards}</div></div>`});\n $(\'map\').innerHTML=h;$(\'mapOff\').innerHTML=x+\'</div>\';')
(out / "script.html").write_text(f'<script src="{cdn}"></script>\n<script>{script}</script>\n')
print("ok", [p.name for p in out.iterdir()])

r = (out / "results.html").read_text()
r = r.replace('<span class="l" style="margin-left:10px">K</span><span id="kR"></span></div>',
  '<span class="l" style="margin-left:10px">K</span><span id="kR"></span></div>\n<div class="btns"><span class="l">Respondents N</span><span id="nR"></span></div>', 1)
assert 'id="nR"' in r
(out / "results.html").write_text(r)
for f in ["one.html", "five.html"]:
    t = (out / f).read_text()
    t = re.sub(r'(<div class="sl-h2">)\d+\.\s*', r'\1', t)
    t = t.replace("KL from the true CRFs", "KL from the true category curves")   # CRF is never defined on the page
    (out / f).write_text(t)

# Split the summary table out of the results widget so the page can number it
# as its own table (the script finds #tRes by id wherever it sits).
r = (out / "results.html").read_text()
i = r.find('<div class="scroll"')
if i >= 0:
    (out / "results_table.html").write_text('<div class="sl"><div class="scroll"><table id="tRes"></table></div></div>\n')
    (out / "results.html").write_text(r[:i].rstrip() + "\n</div>\n")

r = (out / "results.html").read_text().replace('finished by every model', 'with every main model')
(out / "results.html").write_text(r)

m = (out / "map.html").read_text()
m = m.replace('<div class="map" id="map"></div>', '<div class="map" id="map"></div>\n<div id="mapOff"></div>\n<style>.sl .cell.lad{border-left:4px solid #2166ac}.sl .cell.spur{border-left:4px solid #d73027}.sl .offhd{font-size:13px;color:var(--mut);margin:14px 0 6px}.sl .off{display:flex;flex-direction:column;gap:8px}.sl .offg{display:grid;grid-template-columns:150px 1fr;gap:6px;align-items:start}.sl .offgl{font-size:13px;color:var(--mut);padding-top:9px}.sl .offc{display:grid;grid-template-columns:repeat(auto-fill,minmax(210px,1fr));gap:6px}.sl .xcell{cursor:default}</style>')
m = re.sub(r'<p class="desc">.*?</p>', '<p class="desc">Across: how much of the threshold shape is free. Down: whether that shape is shared by all items or estimated for each item. “Slopes a” switches every cell between one discrimination per item and one shared by all items. Blue edges mark rungs of the ladder, red edges spurs (grouped in the ladder-and-spurs table under Results); models that do not fit the grid are listed below it. Click a grid model to load its shape pattern into the five-item widget. Each cell shows its median IMV against the binomial 2PL (ω<sub>c</sub>, with ω<sub>t</sub> beside it), following the filters of the table-by-table figure.</p>', m, count=1, flags=re.S)
(out / "map.html").write_text(m)
