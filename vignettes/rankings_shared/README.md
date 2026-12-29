# How much of a ranking is shared: compute for `rankings_shared.qmd`

Two numbers for every rankings table with at least three named options, from `irw_rank` v2.1 (950 tables) and `irw_rank_2` v2.1 (68 tables), both released 2026-11-02:

- **consensus gain**: fit one Plackett-Luce order on four-fifths of the ballots, predict each mark of the held-out fifth, and compare with a uniform pick among the candidates not yet marked. `exp(mean log-likelihood difference per mark) - 1`.
- **camps gain**: the same for a two-class Plackett-Luce mixture, scored against the single order, where there are at least 150 ballots.

`share_removed` is `1 - LL(model)/LL(uniform)`. 1,018 tables: 791 fitted, 225 skipped for having fewer than three named options, 2 skipped for holding several unrelated ranking questions, 0 failed. Run finished 2026-12-12.

The two skipped for several questions (`atsusaka_2024_alaska_rcv_survey`, `atsusaka_2025_ranking_questions`) were fitted in that run with their options pooled into one list. That was a mistake in `compute_final.py`, not in the tables, which mark the questions with `task`. The check was added and their entries replaced on 2026-12-28; no other result changed.

## Files

| | |
|---|---|
| `pilot/pilot.py` | the method (Plackett-Luce fit, mixture, held-out scoring); everything else imports it unchanged |
| `stage_rank.py` | stages the tables into `~/.cache/irw_rank_vignette/tables/` and checks each row count against Redivis (`staging_report.csv`) |
| `compute_final.py` | the run behind the page. Writes `results_final.json`. Resumable, `--shard k/4` and `--merge` to split it across processes |
| `facts.py` | the single-contest numbers the page quotes (Alaska). Writes `facts.json` |
| `make_widget.py`, `widget.css` | the ballot widget, `../_rankings_shared_widget.qmd` |
| `make_bib.py` | `../rankings_shared_data/references.bib` |
| `../rankings_shared_compute.R` | packs the results into the `.rds` the page reads |
| `validate/independent.py` | a separate implementation, run on eight tables |
| `requirements.txt` | Python package versions |
| `capcheck.json` | ten capped tables refitted on all their ballots |
| `compute_a.py`, `results_a.json`, `make_figs.py`, `build_page.py`, `DRAFT_RUN.md` | the earlier run and standalone draft, kept for the record. `compute_final.py` uses `results_a.json` only to balance its shards |

## Rerunning

Run order is in the header of `../rankings_shared_compute.R`. numpy uses every core unless told otherwise, so:

```
OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1 NUMEXPR_NUM_THREADS=1 \
  nice -n 19 ionice -c3 python3 compute_final.py
```

The compute is in Python because the `PlackettLuce` R package drops unmarked candidates from each choice set, and the page needs them kept.
