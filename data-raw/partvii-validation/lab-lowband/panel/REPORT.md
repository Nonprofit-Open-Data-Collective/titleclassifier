# Panel decoding: deciding all years of an organization jointly (lab-lowband/panel)

**Question:** does deciding an organization's years jointly beat deciding each filing alone?
**Answer:** only slightly. A good per-filing model gets almost all of the gain over step 09. The joint
decoder adds about 0.3 points of low-band right % in the nested test (+4 filings net) and about 1 point
in the non-nested ablation.

## Method
- **Per-filing score:** an xgboost logit on filing-level features: step 09's internals, titles, pay and hours
  ranks, filing features, and step 09's cross-year echo (`ceo09_prev/next`, `n_ceo09_hm`). Labels from other
  years are never used. Scores are 5-fold out-of-fold by organization (`oof.rds`, column `p`).
- **Joint decoder:** a forward-backward HMM over each organization's timeline. The state each year is
  which EMP_ID is CEO, or none. The emission is w * logit(p). A change costs c, scaled down by transition
  marks (dated, interim or former titles on a head or top-paid person) and for a newly listed person, and
  divided by the year gap. The posterior marginal is `q_joint` in `oof.rds`.
- **Nested tuning:** inner 4-fold out-of-fold scores on the training orgs pick c, the two mark discounts, w,
  t1 and t2, either for all filings or for low-band filings only. Each outer fold is then scored with a model
  fit on its 4 training folds. Every number below comes from `lab_err`/`lab_score` (`results.csv`).

## Results (nested, out-of-fold, 3,737 filings)
| model | all | high | medium | **low** | loss/100 (all) |
|---|---|---|---|---|---|
| step 09 | 86.8 | 98.9 | 94.5 | **68.2** | 40.4 |
| per-filing xgb, everywhere | 91.4 | 98.8 | 95.0 | 81.5 | 25.5 |
| joint HMM, everywhere | **91.9** | 98.8 | **96.0** | 81.8 | **25.1** |
| router: per-filing in low (tuned on low) | 91.3 | 98.9 | 94.5 | 81.9 | 27.1 |
| **router: joint in low (tuned on low)** | 91.4 | 98.9 | 94.5 | **82.2** | 27.4 |

- **Low band:** the joint router gets **82.2% vs 68.2%** for step 09 (+173 right filings of 1,233). The per-filing
  router gets 81.9%. The joint decoder's own share is 27 fixed against 23 broken.
- **Overall:** the router is at **91.4%**, and high and medium are unchanged by construction. Joint decoding
  everywhere does a little better overall (91.9%) because it also lifts medium (94.5 to 96.0). It costs one
  high-band filing (98.9 to 98.8).
- **Ablation** (`ablation.csv`, not nested: thresholds picked on the OOF set and parameters fixed at the
  usual nested choice): joint beats per-filing by 0.9 points in the low band with the panel-echo features
  (83.4 vs 82.5) and by 1.1 without them (81.9 vs 80.8). Step 09's echo features and the decoder partly overlap.

## Ceiling: how stable is the label? (`label-stability.csv`)
- Label CEO changes occur in 486 of 3,377 consecutive org-year pairs (14.4%), or **0.13 changes per org-year**.
  185 of 360 orgs never change.
- By band, labels change in 23.7% of low-band years against 8 to 12% in high and medium. Low-band years are
  where the changes happen, which is the hardest case for a stay bonus.
- Transition marks are informative: labels change in 35.7% of year pairs with a mark against 8.2% without one.
- In 84.8% of low-band filings the label equals a neighbor year's label, so the structure could, in principle,
  fix 356 of step 09's 392 low-band errors. But only 77 of those errors have a label matching step 09's
  high/medium pick in a neighbor year. Low-band years cluster: when one year is uncertain, its neighbors
  usually are too, so there is little solid ground to copy from.

## Step 09 low-band errors: fixed and created (step 09 to joint router)
- **Fixed: 234.** By old error type: miss 91, swap 78, extra 60, board_run 5. **Created: 61.** By new error type:
  swap 33, board_run 17, miss 11.
- **Extras are gone:** the model never names a second person (t2 = 1.01), and naming the right one of two
  co-CEOs counts as right.
- **By `why2` (net right):**
  - "several CEOs": +67
  - "paid people but no CEO found": +54
  - "CEO inferred from pay, in a network": +21
  - "no paid people": +17
  - "network member: system and local heads easily confused": +12
  - "not clearly the top full-time person": -2
  - other reasons: about 0
- **Joint vs per-filing (the structure alone):**
  - Where it helps: board_run (11 fixed), miss (10) and swap (6); "paid people but no CEO found" (+7) and
    "CEO from the model path" (+6).
  - Where it hurts: "CEO inferred from pay, in a network" (-7) and "not clearly the top full-time person"
    (-6). In these, the stay bonus carries a wrong person (often a system head or the top-paid non-head) across
    years, or it overrides a real handover that left no mark.

## Where it fails, and what would fix it
- **What remains in the low band:** swap 97, board_run 62 (cost 0.1 each), miss 60. More than half are in
  network filings ("CEO inferred from pay, in a network", 60 errors; system/local heads, 21; CEO title not best
  paid in a network, 17). A timeline does not help when the wrong person (the system head) is stable across
  years too.
- **Information that would fix it:**
  - Which entity employs the person: a local vs system indicator per person, or Schedule R / networked990
    role in all years (it exists only for 2022-23 now).
  - Explicit start and end dates, parsed into a month instead of a flag.
  - Board-only filings, where no CEO is the truth. A low t1 (0.20, at the grid edge) trades board_run (cheap)
    for misses (expensive).
- **Design limits:** the single-CEO state space cannot represent co-CEOs. Joint decoding helps most if
  emissions are well calibrated, and w = 0.6 shows the xgb probabilities are too sharp to use directly.

## Files
`panel-decode.R` (main, nested), `label-stability.R`, `analyze.R`, `ablation.R`, `explore*.R`, `oof.rds`, `results.csv`,
`chosen-params.csv`, `importance.csv`, `ablation.csv`, `label-stability.csv`, `errs.rds`, `compare.rds`, `work.rds`.
