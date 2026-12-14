# Lab brief: picking the CEO in step 09's low-confidence filings

## The task
Each Form 990 filing (group, `OBJECTID`) lists people (items, `person.id`). Pick the
filing's CEO: zero people (no CEO), one, or rarely two (co-CEOs, changeover years).
`l` / `y` is the label (person is a CEO of the filing). Costs per filing:
swap (wrong person) 5, miss (no one named, label has one) 3, extra (right person
plus a wrong one) 1, CEO named in a filing with none 0.1.

Today's system is step 09 (`s9_pick`). Its confidence band per filing is `band2`
(high / medium / low, after the cross-year continuity step); `why2` is the reason.
Step 09 is 98.9% right in high, 94.5% in medium, **68.2% in low** (1,233 filings,
rounds 0 and 1 together; low holds most of the loss). **The goal: more right
filings in the low band**, without breaking high and medium. A model may be used
only in the low band (a router), or everywhere.

## Data (read only; do not edit)
- `~/Documents/PARTVII\lab-lowband\cand.rds`: data.table, 51,504 rows
  (one per person per filing), 3,737 filings, 360 organizations. `fold` (1-5) splits by
  organization. The final holdout organizations are NOT in this file; never look for them.
- `filings.rds`: one row per filing (band, why, fold...).
- Evaluator: `source("data-raw/partvii-validation/53-lab-low-band.R")`
  defines `lab_decide(cand, p, t1, t2)` (top person if p >= t1, second if p >= t2),
  `lab_err(decisions)` (per-filing error type) and `lab_score(err, by)`. Sourcing it
  runs nothing else. Use them for every reported number, so results are comparable.
  `readRDS(".../baseline-err.rds")` is step 09's per-filing result.

## Columns
Person: `own` (own pay), `rel` (related-org pay), `hrs`, `hrel` (related hours), boxes
`tru off key former`, `title` (all titles, " | " joined), title families `t_*`
(`t_head` = CEO/president/ED/administrator/GM), `rel_share`, `shared`, ranks
`rel_rank own_rank tot_rank hrs_rank head_own_rank`, field `own_pct rel_pct hrs_pct own_gap
n_head n_ceo_t n_ft own_max rel_max hrs_max`, networked990 (2022-23 only)
`sys_exec sys_top apex_top net_role n990`.
Panel (same person, synthid `EMP_ID`, same org): `ceo09_prev ceo09_next` (step 09 named
them CEO at high/medium the year before/after), `listed_prev listed_next`, `tenure`,
`n_years`, `n_ceo09_hm`.
Filing: `formtype form_ez subsection ntee staffed n_people n_paid n_board rel_pay_share
rel_pay_share_staff n_shared_staff n_shared_board share_shared_board top_paid_by_rel n_rel_only
sr_n_related sr_n_controlled sr_position`.
Step 09 echo: `s9_pick` (= `ceo`), `role`, `ceo_path`, `lead`, `band2`, `why2`, `diag.*`
(internals; `diag.p_*` are the 990-EZ role model's probabilities).

**Forbidden as features (they encode the label):** `l`, `y`, `res`. Also do not use
`band`/`why` (an older band; use `band2`/`why2`). Identifiers (`OBJECTID person.id org_id ein
name EMP_ID`) are not features.

## Rules
- R: `"/c/Program Files/R/R-4.5.1/bin/Rscript.exe"` (bash) . Packages: data.table, glmnet,
  xgboost, rpart, survival, pROC. No Python. Write scripts to a file and run them.
- Out-of-fold only: fit on 4 folds, predict the 5th. Choose thresholds and any
  tuning inside the training folds (nested), or report clearly that a threshold was
  chosen on the out-of-fold set and give the nested number too.
- Write only in your folder `lab-lowband/<your-folder>/`. Outputs:
  1. your scripts; 2. `oof.rds` (OBJECTID, person.id, p); 3. `results.csv` (rows from
  `lab_score`, with a `model` column: overall, by `band2`, and for the "router" version
  that keeps step 09 in high/medium); 4. `KEY-FEATURES.md` (what drives it, plain words);
  5. `REPORT.md` (one page: the numbers; which step-09 low-band errors it fixes and which
  it creates, by `why2` and error type; where it fails and what information would fix it).
- Report numbers honestly; a model that does not beat step 09 is a finding.
- Keep it to about 30-45 minutes of work.
