# Boost: what drives it (plain words)

The best variant has two parts: a within-filing ranker (xgboost rank:pairwise, trained on all filings)
that orders the people, and a has-CEO filing model that decides whether to name anyone.
Contributions are xgboost `predcontrib` (SHAP) values on low-band rows (`shap-best.csv`, `shap-has-ceo.csv`).

## Who is the CEO (the ranker, share of mean |SHAP|)
1. **Step 09's own 990-EZ role-model probability `diag.p_CEO`** (26%). By far the strongest single signal.
   The boost mostly *re-weighs* step 09's evidence rather than finding new evidence.
2. **Officer box `off`** (10%). Being checked as an officer pushes up; directors-only push down.
3. **Head-type title `t_head`** (CEO / president / ED / administrator / GM) (8%).
4. **Share of the roster's top hours `hrs_pct`** (7%). The full-time person is favored over the best-paid one.
5. **Panel: years step 09 named this person CEO at high/medium confidence, `n_ceo09_hm`** (4%), plus `ceo`
   (step 09's pick) and `pceo_rank` (rank of `diag.p_CEO` in the filing) (~3% each).

Next: raw hours, gap to the max `diag.p_CEO`, CFO/secretary/vice titles (push down when they are the
only titles), pay gap to the next person, and the head-title pay rank.

## Whether to name anyone (the has-CEO model)
1. The filing's highest `diag.p_CEO` (19%).
2. Whether anyone on the roster was named CEO by step 09 in other years (`max_n_ceo09_hm`, 12%).
3. Most hours and most pay on the roster (`hrs_max`, `own_max`, ~5% each), and how many people step 09
   picked (`n_s9`). Filings with no full-time or paid people are judged board-run.

## Do interactions matter?
Little for accuracy. Low-band right %, nested thresholds:
ranker depth 1 = 84.1, depth 3 = 84.3, depth 6 = 84.3; binary depth 1 = 79.1, depth 3 = 81.2, depth 6 = 80.0.
So for the ranker, interactions add about 0.2 points (within noise); for the per-person binary model
they add about 2 points, mostly because a binary model needs interactions to compare a person against
their own filing, which the ranker gets for free from grouping. SHAP interaction values on a depth-6
binary model spread 57% of |SHAP| off-diagonal, but thinly: the largest pair (`diag.p_CEO` x `n_ceo09_hm`,
i.e. "the role model likes them AND they were CEO in other years") is only 1% of the total.
The structure that matters is the **within-filing comparison**, not feature interactions.
