"""Assemble the draft artifact page from build/ fragments.

Usage: python3 build_page.py <out.html>   (rerun after make_figs.py)
"""
import json, sys, pathlib

HERE = pathlib.Path(__file__).parent
B = HERE / "build"
S = json.load(open(B / "stats.json"))
fam = S["by_family"]
OUT = pathlib.Path(sys.argv[1] if len(sys.argv) > 1 else HERE / "rankings_draft.html")

HEAD = """<!doctype html>
<html lang="en">
<meta charset="utf-8">
<meta name="viewport" content="width=device-width,initial-scale=1">
<title>How much of a ranking is shared</title>
<meta name="claude:viewport-fit-sides" content="cover">
<link rel="stylesheet" href="https://fonts.googleapis.com/css2?family=Libre+Franklin:wght@500;600;700&family=Source+Serif+4:ital,opsz,wght@0,8..60,400;0,8..60,600;1,8..60,400&family=IBM+Plex+Mono:wght@400;500&display=swap">
<style>
/* Layout: one reading column; figures break out to a wider measure. */
:root{
  --paper:#fbfaf7; --panel:#f3f1ec; --ink:#16181c; --ink-2:#4c5159; --ink-3:#7b818b;
  --rule:#ddd9d0; --accent:#2a78d6; --accent-2:#c75a24; --mark:#2a78d6; --mark-hi:#eb6834;
  --flag:#f6efe2; --flag-rule:#d8c69c;
  --display:"Libre Franklin",system-ui,sans-serif;
  --body:"Source Serif 4",Georgia,serif;
  --mono:"IBM Plex Mono",ui-monospace,monospace;
}
@media (prefers-color-scheme:dark){:root:not([data-theme="light"]){
  --paper:#15171a; --panel:#1d2024; --ink:#eceae4; --ink-2:#b4b8bf; --ink-3:#848a93;
  --rule:#2e3237; --accent:#3987e5; --accent-2:#e0783f; --mark:#3987e5; --mark-hi:#d95926;
  --flag:#241f17; --flag-rule:#5a4a2c; color-scheme:dark;
}}
:root[data-theme="dark"]{
  --paper:#15171a; --panel:#1d2024; --ink:#eceae4; --ink-2:#b4b8bf; --ink-3:#848a93;
  --rule:#2e3237; --accent:#3987e5; --accent-2:#e0783f; --mark:#3987e5; --mark-hi:#d95926;
  --flag:#241f17; --flag-rule:#5a4a2c; color-scheme:dark;
}
body{background:var(--paper);color:var(--ink);font-family:var(--body);font-size:17px;line-height:1.62;
  padding-left:max(16px,env(safe-area-inset-left,0px));padding-right:max(16px,env(safe-area-inset-right,0px));
  padding-block:0 4rem;-webkit-text-size-adjust:100%}
.wrap{max-width:62rem;margin:0 auto}
.col{max-width:36rem;margin-inline:auto}
h1,h2,h3,h4,.eyebrow,.pt,.tk,.ax,.lab,th,.n,figcaption{font-family:var(--display)}
h1{font-size:clamp(1.9rem,1.2rem + 2.6vw,2.9rem);line-height:1.08;font-weight:700;letter-spacing:-.02em;
  text-wrap:balance;margin:.4em 0 .3em}
h2{font-size:1.32rem;font-weight:600;letter-spacing:-.01em;margin:3rem 0 .2rem;text-wrap:balance}
h3{font-size:1.02rem;font-weight:600;margin:2rem 0 .1rem}
h4{font-size:.8rem;font-weight:600;text-transform:uppercase;letter-spacing:.08em;color:var(--ink-2);margin:1.6rem 0 .4rem}
p{margin:.75em 0}
.eyebrow{font-size:.74rem;text-transform:uppercase;letter-spacing:.13em;color:var(--ink-3);margin-top:2.2rem}
.lede{font-size:1.14rem;color:var(--ink-2)}
a{color:var(--accent)}
code,.mono{font-family:var(--mono);font-size:.86em}
.flag{background:var(--flag);border:1px solid var(--flag-rule);border-left-width:3px;border-radius:2px;
  padding:.85rem 1rem;margin:1.5rem 0;font-size:.92rem;line-height:1.5}
.flag strong{font-family:var(--display);font-weight:600}
.num{font-family:var(--display);font-variant-numeric:tabular-nums;font-weight:600;color:var(--ink)}
hr{border:0;border-top:1px solid var(--rule);margin:2.5rem 0}
/* figures */
.fig-wrap{min-width:0;overflow-x:auto}
svg.fig{display:block;width:100%;height:auto;max-width:100%;min-width:300px}
.grid{stroke:var(--rule);stroke-width:1}
.axis{stroke:var(--ink-3);stroke-width:1}
.diag{stroke:var(--ink-3);stroke-width:1;stroke-dasharray:3 3}
.pt-mark{fill:var(--mark);fill-opacity:.5;stroke:var(--paper);stroke-width:1}
.pt-mark.hi{fill:var(--mark-hi);fill-opacity:1}
.tk{font-size:9.5px;fill:var(--ink-3);font-variant-numeric:tabular-nums}
.ax{font-size:10.5px;fill:var(--ink-2)}
.lab{font-size:10px;fill:var(--ink);font-weight:500}
.pt{font-size:11px;fill:var(--ink);font-weight:600}
.grid-2{display:grid;grid-template-columns:repeat(auto-fit,minmax(min(100%,21rem),1fr));gap:1.4rem 1.6rem;margin:1.4rem 0}
figure{margin:0}
figcaption{font-size:.84rem;line-height:1.45;color:var(--ink-2);margin-top:.3rem}
figcaption .n{color:var(--ink-3);font-weight:500}
.fig-note{max-width:36rem;margin:.2rem auto 0;font-family:var(--display);font-size:.79rem;line-height:1.45;color:var(--ink-3)}
.wide{margin:1.4rem 0}
/* tables */
.t-wrap{overflow-x:auto;min-width:0}
table{border-collapse:collapse;font-size:.86rem;width:100%}
th{text-align:left;font-weight:600;font-size:.72rem;text-transform:uppercase;letter-spacing:.06em;
  color:var(--ink-3);border-bottom:1px solid var(--rule);padding:.35rem .7rem .35rem 0;white-space:nowrap}
td{padding:.3rem .7rem .3rem 0;border-bottom:1px solid var(--rule);font-variant-numeric:tabular-nums;white-space:nowrap}
td.mono{font-size:.78rem;white-space:normal}
th:not(:first-child),td:not(:first-child){text-align:right}
/* Plackett-Luce explainer */
.widget{background:var(--panel);border:1px solid var(--rule);border-radius:3px;padding:1.1rem 1.2rem 1.3rem;margin:2rem 0 2.5rem}
.w-head{margin:0 0 .3rem;font-size:1.05rem}
.w-intro,.w-foot{font-size:.9rem;line-height:1.5;color:var(--ink-2);margin:.3rem 0 0;max-width:46rem}
.w-foot{margin-top:1rem;padding-top:.8rem;border-top:1px solid var(--rule)}
.w-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(min(100%,17rem),1fr));gap:1.1rem 1.8rem;margin-top:1rem}
.w-panel{min-width:0}
.w-panel h4{margin:0 0 .5rem}
.w-bars{display:flex;flex-direction:column;gap:.3rem}
.w-row{display:grid;grid-template-columns:2.6rem 1fr 3rem;align-items:center;gap:.5rem}
.w-name{font-size:.8rem;color:var(--ink-2)}
.w-val{font-size:.82rem;text-align:right;font-variant-numeric:tabular-nums}
.w-slide{width:100%;accent-color:var(--accent);min-width:0}
.w-reset{margin-top:.7rem;font-family:var(--display);font-size:.78rem;background:none;color:var(--ink-2);
  border:1px solid var(--rule);border-radius:2px;padding:.3rem .6rem;cursor:pointer}
.w-reset:hover{color:var(--ink);border-color:var(--ink-3)}
.w-hint{font-size:.82rem;color:var(--ink-3);margin:0 0 .5rem}
.chips{display:flex;flex-wrap:wrap;gap:.35rem;margin-bottom:.7rem}
.chip{font-family:var(--mono);font-size:.8rem;padding:.25rem .55rem;border:1px solid var(--rule);
  border-radius:2px;background:var(--paper);color:var(--ink-2);cursor:pointer}
.chip[aria-pressed="true"]{background:var(--accent);border-color:var(--accent);color:#fff}
.chip:hover{border-color:var(--ink-3)}
.w-table{font-size:.84rem}
.w-table td.step{color:var(--ink-3)}
.w-table td.pick{color:var(--ink)}
.w-table td.rat{color:var(--accent-2);font-weight:500}
.w-table th:not(:first-child),.w-table td:not(:first-child){text-align:right}
.w-out{font-size:.9rem;margin:.7rem 0 0;color:var(--ink-2)}
/* the two numbers */
.w-tiles{display:grid;grid-template-columns:repeat(auto-fit,minmax(min(100%,14rem),1fr));gap:.8rem;margin:1rem 0 .6rem}
.w-tile{background:var(--paper);border:1px solid var(--rule);border-radius:3px;padding:.75rem .9rem .7rem}
.w-tile-k{font-family:var(--display);font-size:.72rem;font-weight:600;text-transform:uppercase;letter-spacing:.08em;color:var(--ink-2)}
.w-tile-v{font-size:2rem;line-height:1.1;margin:.15rem 0 .25rem;color:var(--accent-2)}
.w-tile-s{font-family:var(--display);font-size:.76rem;line-height:1.4;color:var(--ink-3)}
.w-camps{margin-top:1.4rem;padding-top:1rem;border-top:1px solid var(--rule)}
.w-camps h4{margin:0 0 .3rem}
.w-camp h5{font-family:var(--display);font-size:.8rem;font-weight:600;margin:.6rem 0 .3rem;color:var(--ink-2)}
.w-camp h5 .n{font-weight:500;color:var(--ink-3)}
.w-row-ro{grid-template-columns:2.6rem 1fr 3rem}
.w-bar{height:.55rem;background:var(--rule);border-radius:2px;overflow:hidden;min-width:0}
.w-bar span{display:block;height:100%;background:var(--accent)}
/* the model written out */
.w-math{max-width:44rem;margin-top:1.5rem;padding-top:1rem;border-top:1px solid var(--rule)}
.w-math h4{margin-top:0}
.w-math p{font-size:.9rem;line-height:1.55;color:var(--ink-2);margin:.7em 0}
.eq{text-align:center;font-size:1rem;color:var(--ink);margin:1.1rem 0;padding:.15rem 0;
  overflow-x:auto;overflow-y:hidden;white-space:nowrap;min-width:0}
.eq i{font-style:italic}
.eq sub,.eq sup{font-size:.7em}
.frac{display:inline-flex;flex-direction:column;align-items:center;vertical-align:middle;
  line-height:1.3;margin:0 .15em}
.fnum{padding:0 .4em .12em;border-bottom:1px solid currentColor}
.fden{padding:.12em .4em 0}
.w-live{font-family:var(--mono);font-size:.76rem!important;line-height:1.75!important;
  background:var(--paper);border:1px solid var(--rule);border-radius:2px;padding:.55rem .7rem;
  overflow-x:auto;white-space:nowrap;min-width:0}
.ff{font-variant-numeric:tabular-nums;white-space:nowrap}
.w-facts{margin:1.4rem 0 0;font-size:.87rem;line-height:1.5;color:var(--ink-2)}
.w-facts dt{font-family:var(--display);font-size:.71rem;font-weight:600;text-transform:uppercase;
  letter-spacing:.07em;color:var(--ink-3);margin-top:.85rem}
.w-facts dd{margin:.15rem 0 0}
:focus-visible{outline:2px solid var(--accent);outline-offset:2px}
@media (prefers-reduced-motion:reduce){*{animation:none!important;transition:none!important}}
.figset{margin:1.6rem 0}
.fignum{font-size:.84rem;color:var(--ink-2);margin:0 0 .4rem;max-width:36rem;margin-inline:auto}
.pt-rug{fill:none;stroke:var(--mark);stroke-width:1.2;cursor:pointer}
.pt-rug:hover,.pt-rug:focus,.pt-rug.on{stroke:var(--mark-hi);fill:var(--mark-hi);outline:none}
.pt-mark{cursor:pointer;transition:r .08s}
.pt-mark:hover,.pt-mark:focus,.pt-mark.on{fill:var(--mark-hi);fill-opacity:1;r:5.5;outline:none}
.tip{position:fixed;z-index:10;pointer-events:none;background:var(--ink);color:var(--paper);
  font-family:var(--display);font-size:.76rem;line-height:1.45;padding:.5rem .65rem;border-radius:3px;
  max-width:18rem;box-shadow:0 2px 10px rgba(0,0,0,.25);display:none}
.tip b{font-family:var(--mono);font-weight:500;display:block;margin-bottom:.15rem;word-break:break-all}
.tip .tj{opacity:.75;display:block;margin-bottom:.3rem}
.tip table{font-size:.76rem;width:auto;color:inherit}
.tip td{padding:.05rem .6rem .05rem 0;border:0;color:inherit}
.tip td:first-child{opacity:.75}
footer{margin-top:3rem;padding-top:1.2rem;border-top:1px solid var(--rule);font-size:.84rem;color:var(--ink-3)}
footer code{color:var(--ink-2)}
</style>
"""


def main():
    cloud = (B / "fig_cloud.html").read_text()
    items = (B / "fig_items.html").read_text()
    tables = (B / "tables.html").read_text()
    widget = (B / "widget.html").read_text()
    e, d, j, s = fam["election"], fam["debian"], fam["jury"], fam["survey"]

    G = S["by_group"]
    eb = S["elec_by_items"]
    nn = S["elec_nonnsw"]
    nsw, ak, nyc, sf, oak, mpls, cam, ev, bd = (G["nsw"], G["alaska"], G["nyc"], G["sf"], G["oakland"],
                                                G["mpls"], G["cambridge"], G["eurovision"], G["ballondor"])
    skipped = S["skipped"]
    body = f"""
<div class="wrap">
<div class="col">
<p class="eyebrow">IRW vignette · draft</p>
<h1>How much of a ranking is shared?</h1>
<p class="lede">Two numbers per table, computed the same way for a six-candidate mayoral
election and for five jurors ranking twenty-six songs: how much a single consensus order
buys you over knowing nothing, and how much more two orders buy you over one.</p>

<div class="flag"><strong>Draft.</strong> Not the posted vignette. It reads both shards of the
family, <code>irw_rank</code> v2.1 (950 tables) and <code>irw_rank_2</code> v2.1 (68 tables):
{S['n_results']:,} tables and 99,224,348 rows, released 2026-11-02.
<span class="num">{S['n_fitted']}</span> tables are fitted. The other {S['n_skipped']} are left out
because they have fewer than three named options, too few to separate a shared order from a vote
share. Tables over 20,000 ballots are fitted on a seeded 20,000-ballot sample ({S['n_capped']} of
them). Still open: how to handle
the number of candidates (see <em>One problem with the statistic</em>).</div>
</div>

{widget}

<div class="col">
<h2>The ballots, and what a count throws away</h2>
<p>The <a href="https://itemresponsewarehouse.org/tables/rcv_burlington_20060307_mayor/">2006 mayoral election in Burlington, Vermont</a> was run by instant runoff among six
candidates, five positions on the ballot. The city certified a final round of 4,761 votes to
3,986; a count written against the IRW table reproduces it (4,761 to 3,985, the one vote a
documented discrepancy in the city's own file). That count is a good check on the table and a
poor summary of it. The city received 9,865 ballots; 9,784 of them ranked at least one
candidate (77 were blank and 4 marked only an overvote), and that is the table. In our
count, the final round accounts for 8,746 of those; the other 1,038 ranked neither finalist. So the
count uses the ballots to answer one question, who wins, and in doing so collapses 9,784 orderings
over six candidates into two numbers.</p>
<p>So we ask something the count cannot. We fix a single order of the candidates and use it to
predict each next mark on a held-out ballot. How much better is that than guessing among the
candidates not yet marked? We call it the <em>consensus gain</em>. Then we allow two orders instead
of one, let the ballots sort themselves between them, and ask how much the second order adds.
We call that the <em>camps gain</em>. A table needs at least three named options to
get the first number, and at least 150 ballots to get the second.</p>
<p>Both are average likelihood ratios per mark, scored on ballots the model has not seen. 0 means no
improvement, and 0.20 means each mark is on average 20% more likely. What differs is the comparison:
the consensus gain is measured against guessing, the camps gain against the single order. So the
second number is what the first one missed.</p>
<p>Read together, they separate a few cases. A high consensus gain with a small camps gain means one
order describes most ballots well, as in Burlington. A low consensus gain with a larger camps gain
means the electorate is split and knowing the side helps, as in several Alaska contests below. When
both are low, neither one order nor two says much.</p>
<p>The same quantity goes by other names. log<sub>2</sub>(1 + gain) is the difference in
<em>logarithmic score</em>, in bits per mark, and 1 + gain is the ratio of the uniform model's
<em>perplexity</em> to the fitted model's.</p>

<h2>What {S['n_fitted']} tables look like</h2>
<p>The families separate (Figure 1), but the widest spread is <em>within</em> elections,
and it tracks the number of candidates (Figure 2).</p>
</div>

{cloud}

<div class="col">
<p>Elections have a median consensus gain of <span class="num">{e['cons_med']:.2f}</span> across
<span class="num">{e['n']}</span> contests, from New South Wales, {S['n_election_groups'] - 3} US
jurisdictions and a few French experimental votes, with a range from 0.00 to {e['cons_max']:.1f}. The highest of them is
<code>rcv_easthampton_20211102_mayor</code>, a Massachusetts city whose 2021
mayoral file codes 63 written-in names as candidates, 67 in all, with 1.7 marks a ballot: nearly all
the marks go to the four printed names, so a model that learns this makes each mark on average more
than twenty times as likely as a uniform guess. The next highest are Cambridge's 2023 school committee
race (45 candidates, 4.0) and Minneapolis's 2013 mayoral race (35 candidates, 2.75). At the
other end, the {eb['3']['n']} three-candidate contests have a median gain of {eb['3']['cons_med']:.3f};
four or five candidates give {eb['4-5']['cons_med']:.2f}, six to nine {eb['6-9']['cons_med']:.2f},
ten or more {eb['10+']['cons_med']:.2f}. Debian's developers, voting on project resolutions, sit at
<span class="num">{d['cons_med']:.2f}</span>, close to the
elections with six to nine candidates. Eurovision juries have the lowest median of the main sources,
<span class="num">{ev['cons_med']:.2f}</span> across eighteen shows, even though long lists tend to
push the gain up: five professional jurors per
country, ranking the same 16 to 26 performances, agree only modestly about what they saw. The three Ballon d'Or juries
score {bd['cons_med']:.2f} and look like the other end of the jury world, but they are top-five
and top-ten ballots over 25 to 30 names, so the same concentration is doing much of the
work. They appear at the bottom of their panel in Figure 1 because they have no camps gain, not
because it is zero: each has about 100 ballots, under the 150 we require before fitting two camps.
The twelve Eurovision semi-finals are there for the same reason. The survey rankings post {s['cons_med']:.2f} across {s['n']} tables and the French
37-name European Parliament lists are at the top of that group.</p>
<p>The camps gain is where the corpus pays for its breadth. A second order beats a single one in <span class="num">{S['camps_beat']}</span> of
{S['n_with_camps']} tables, and {nsw['camps_beat'] + ak['camps_beat']} of those are in two places. <span class="num">{nsw['camps_beat']}</span>
of the {nsw['n']} New South Wales districts: optional preferential voting, six candidates
to a district, {nsw['marks_med']} marks to a ballot, voters in party blocs, median consensus
{nsw['cons_med']:.3f} and a further {nsw['camps_med']:.3f} from splitting the electorate in two.
And <span class="num">{ak['camps_beat']}</span> of {ak['n']} Alaska contests, mostly
three- and four-candidate legislative generals. There the two leading candidates each have a large
bloc, and voters who mark a second choice usually give it to a minor candidate: across those
{ak['camps_beat']} contests, a median of 25% give it to the other leading candidate instead. Over all
{ak['n']}, the medians are consensus
{ak['cons_med']:.3f}, camps {ak['camps_med']:.3f}, so in the typical Alaska contest the second order is
worth more than the first. Elsewhere that is uncommon: {nyc['camps_beat']} of {nyc['n_camps']} New York primaries,
{sf['camps_beat']} of {sf['n_camps']} San Francisco contests, {oak['camps_beat']} of {oak['n_camps']}
in Oakland, {mpls['camps_beat']} of {mpls['n_camps']} in Minneapolis, and
{nn['camps_beat'] - ak['camps_beat']} of {nn['n_camps'] - ak['n_camps']} across all elections outside
New South Wales and Alaska. Debian is {G['debian']['camps_beat']} of
{G['debian']['n']}, Eurovision finals none of six. One plausible reason is party
structure: New South Wales districts and Alaska generals put rival parties on one ballot, while New
York's primaries are within a party and many US city races are nonpartisan. These places also differ in
their voting rules and ballot lengths, and nothing here separates those explanations.</p>
<p>The small cases are legible in the same way. Alaska's House District 10 in 2022 (consensus
0.041, camps 0.145) is three candidates and 6,797 ballots: c02 takes 52% of first marks, c03 43%,
c01 5%. The single fitted ranking, c02 then c03 then c01, makes first marks about
16% more likely than guessing does, but later ones 12% <em>less</em> likely. It predicts c03 after c02, but of the c02 voters who mark a second
choice, 77% pick c01, and of the c03 voters who continue, 72% pick c01 too. Most voters stop after
one mark (67% of c02's and 55% of c03's), so those second choices come from a minority of each side.
These are two blocs of similar size, each with its own first choice, and the voters who continue
usually pick c01 over the other bloc's candidate. The
mixture finds exactly those two camps (55% and 45%, each with its own candidate at 0.93), and
knowing the first mark makes the second much easier to predict. House District 15 is the same
pattern with even less consensus: consensus 0.006, camps 0.157. Debian's 2019 vote on init systems and its 2026 vote on LLM usage also have a larger camps gain (0.190 and 0.221) than consensus gain (0.063 and 0.065). The extremes are
survey tables: <code>atsusaka_2024_alaska_rcv_survey</code>, where a single order is worth nothing
and two orders are worth 1.35, and <code>corstange_2022_syria_factions_2015</code>, where the
camps gain (1.72) is more than thirteen times the consensus gain (0.13).</p>

<h2>One problem with the statistic</h2>
<p>The consensus gain tends to be higher when there are more candidates, whether or not voters agree about
them. Guessing at random among three names is right a third of the time; among thirty it is almost
never right. So in a long field, a model that has learned only that most candidates get hardly any
votes already beats guessing by a wide margin, and it has learned nothing about whether voters put
the serious candidates in the same <em>order</em>.</p>
<p>Figure 2 shows the result. Across the {e['n']} election contests, those with more candidates tend
to have the higher gains (rank correlation <span class="num">+{S['rho_items_cons_elec']:.2f}</span>).
Easthampton is the extreme case: its gain of {e['cons_max']:.1f} mostly reflects how many write-in
names its file lists. The Ballon d'Or juries are a milder one: each juror marks only five or ten of
the 25 to 30 names, and the marks pile up on a few of them.</p>
</div>

{items}

<div class="col">
<p>So the consensus gain mixes two things: how far the votes concentrate on a few candidates, and how
much voters agree about order beyond that. Scoring against how popular each
candidate is overall, instead of against guessing, does not separate them: popularity is already most
of what a single order contains, so almost nothing is left. Gains should therefore not be compared
between contests with very different numbers of candidates.</p>

<h2>The tables at the edges</h2>
{tables}
<p class="mono" style="color:var(--ink-3);font-size:.78rem">* fitted on a seeded 20,000-ballot sample.</p>

<h2>Limitations</h2>
<p><strong>Unmarked candidates count as passed over.</strong> If a voter marks three of six candidates,
we treat the other three as available and not chosen. The <code>PlackettLuce</code> R package instead
treats them as if they had not been on the ballot. This choice matters more than any other on the page:
fitted the package's way and scored as we do here, Burlington's consensus gain falls from 0.48 to 0.31,
and in at least one New South Wales district it drops below zero, worse than guessing. Our reading is
natural for a ballot paper, and less clear for a survey that asked only for a top few.</p>
<p><strong>Small camps gains are noise.</strong> The two-camp fit starts from random values, and refits
can land in different places: two runs on Alaska's House District 10 gave 0.129 and 0.145. Differences
below about 0.02 should not be read. In {S['camps_neg']} tables the camps gain is negative, meaning two
camps predicted unseen ballots worse than one order.</p>
<p><strong>A few places dominate.</strong> Each point is one contest, and
{nsw['n'] + nyc['n'] + ak['n'] + mpls['n'] + sf['n'] + oak['n']} of the {S['n_fitted']} come from just
six places: {nsw['n']} are New South Wales districts, and the other
{nyc['n'] + ak['n'] + mpls['n'] + sf['n'] + oak['n']} are from New York, Alaska, Minneapolis, San
Francisco and Oakland. The overall medians mostly describe those places, not ranked-choice elections
in general.</p>
<p><strong>What was left out.</strong> {S['n_skipped']} tables have fewer than three named options. Marks
for write-ins that the source does not name, and overvotes, are dropped. The {S['n_capped']} tables with
more than 20,000 ballots are fitted on a random 20,000, and we have not checked how much that matters.</p>

<footer>
<p>Computed from <code>irw_rank:93f5</code> v2.1 (950 tables) and <code>irw_rank_2:byyj</code> v2.1
(68 tables), {S['n_results']:,} tables and 99,224,348 rows, staged locally and row-count verified
table by table against Redivis. Plackett–Luce,
5-fold cross-validation, ridge 0.01 on log-worths; reserved <code>(overvote)</code> and
<code>(write-in)</code> marks dropped, first mark of a repeated candidate kept, gaps ignored. Fitted in
two batches, 2026-10-22 and 2026-11-02, with the same code. Candidate names are not stored
anywhere in IRW; the items are alphabetical codes. Analysis and text were drafted with Claude.</p>
</footer>
</div>
</div>
"""
    tip = """
<div class="tip" id="tip" role="tooltip"></div>
<script>
(function () {
  var tip = document.getElementById("tip"), cur = null;
  function show(el, x, y) {
    var d = el.dataset, camps = d.camps ? d.camps : "\u2014 (under 150 ballots)";
    tip.innerHTML = "<b>" + d.t + "</b>" + (d.j ? "<span class='tj'>" + d.j + "</span>" : "") +
      "<table><tr><td>consensus gain</td><td>" + d.cons + "</td></tr>" +
      "<tr><td>camps gain</td><td>" + camps + "</td></tr>" +
      "<tr><td>candidates</td><td>" + d.n + "</td></tr>" +
      "<tr><td>ballots</td><td>" + d.b + (d.cap ? " (fitted on 20,000)" : "") + "</td></tr>" +
      "<tr><td>marks per ballot</td><td>" + d.m + "</td></tr></table>";
    tip.style.display = "block";
    var w = tip.offsetWidth, h = tip.offsetHeight;
    var left = x + 14, top = y + 14;
    if (left + w > window.innerWidth - 8) left = x - w - 14;
    if (top + h > window.innerHeight - 8) top = y - h - 14;
    tip.style.left = Math.max(8, left) + "px"; tip.style.top = Math.max(8, top) + "px";
  }
  function hide() { tip.style.display = "none"; if (cur) { cur.classList.remove("on"); cur = null; } }
  document.querySelectorAll("svg.fig").forEach(function (svg) {
    svg.addEventListener("pointermove", function (e) {
      var el = e.target.closest ? e.target.closest(".pt-mark,.pt-rug") : null;
      if (el) { if (cur && cur !== el) cur.classList.remove("on"); cur = el; el.classList.add("on"); show(el, e.clientX, e.clientY); }
      else hide();
    });
    svg.addEventListener("pointerleave", hide);
    svg.addEventListener("click", function (e) {
      var el = e.target.closest ? e.target.closest(".pt-mark,.pt-rug") : null;
      if (el) { cur = el; el.classList.add("on"); show(el, e.clientX, e.clientY); e.stopPropagation(); }
    });
    svg.addEventListener("focusin", function (e) {
      var el = e.target.closest ? e.target.closest(".pt-mark,.pt-rug") : null;
      if (el) { var r = el.getBoundingClientRect(); cur = el; show(el, r.left + r.width / 2, r.top + r.height / 2); }
    });
    svg.addEventListener("focusout", hide);
  });
  document.addEventListener("click", hide);
  window.addEventListener("scroll", hide, {passive: true});
})();
</script>
"""
    OUT.write_text(HEAD + body + tip)
    print("wrote", OUT, f"{OUT.stat().st_size/1024:.0f} KB")


if __name__ == "__main__":
    main()
