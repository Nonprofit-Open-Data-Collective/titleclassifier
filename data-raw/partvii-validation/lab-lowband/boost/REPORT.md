# Boost (xgboost) on step 09's low band: report

(Saved by the main session from the agent's returned text; the agent's file write was blocked.)

**Setup.**
- Features: 195 person features (categoricals one-hot, `why2` split into flags, within-filing ranks) and 158 filing features for the has-CEO model.
- Variants: binary per person, or a pairwise ranker plus a has-CEO model. Each is trained on all filings or on low-band filings only, at depth 1, 3, 6 or tuned.
- Tuning: 5 outer folds by organization. nrounds, depth and the thresholds are tuned on inner out-of-fold predictions.

| Model | Low (1,233): right / loss per 100 | Overall | High | Medium |
|---|---|---|---|---|
| Step 09 | 68.2 / 93.8 | 86.8 / 40.4 | 98.9 | 94.5 |
| **Ranker + has-CEO, trained on all, depth 3** (best) | **84.3 / 45.0** | router **92.1 / 24.3** | | |
| Ranker + has-CEO, trained on all, depth tuned in inner CV | 83.4 / 49.6 | router 91.8; everywhere 92.0 | 98.9 | 96.0 |
| Ranker + has-CEO, trained on low only, depth 3 | 82.3 / 48.7 | router 91.4 | | |
| Binary, trained on low only, depth 3 | 82.2 / 51.3 | router 91.4 | | |
| Binary, trained on all, depth 3 | 81.2 / 51.6 | | | |
| Binary, trained on all, depth 1 | 79.1 / 65.9 | | | |

**Selection.** The best variant was picked among 16; the fully nested result is 83.4.

**Training set.** For the ranker, training on all filings beats training on the low band alone. Models trained on the low band alone break the medium band (90-93%).

**Fixes and creations.** The model fixes 256 low-band filings (115 misses, 85 swaps, 55 extras, 1 board-run). It creates 57 errors (31 board-run, 26 swaps).

| Reason (why2) | Filings | Step 09 right | Boost right |
|---|---|---|---|
| Paid people but no CEO found | 295 | 192 | 256 |
| CEO inferred from pay, in a network | 274 | 193 | 233 |
| Several CEOs | 172 | 87 | 147 |
| CEO title, not the best paid, in a network | 135 | 116 | 116 |
| Network member | 90 | 57 | 70 |
| Model path | 86 | 64 | 67 |
| No paid people | 34 | 12 | 29 |

**Drivers** (share of mean |SHAP|):
- `diag.p_CEO`: 26%
- `off`: 10%
- `t_head`: 8%
- `hrs_pct`: 7%
- `n_ceo09_hm`: 4%

**Depth.** For the ranker, depth adds about 0.2 points.

**Remaining errors:**
- Swaps in networks between the system head and the local head. These need the person's employing entity.
- Changeover swaps. These need start and end dates.
- Board-run calls on CEO-less filings with a paid manager. These need a staff-vs-head signal.
