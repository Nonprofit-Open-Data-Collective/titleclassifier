# Choice models on step 09's low band: report

(Saved by the main session from the agent's returned text; the agent's file write was blocked.)

**Paradigm.** (1) Penalized logistic regression (glmnet, lasso) on person rows, 140 features in 8 families. (2) Conditional logit: a softmax over the people in each filing plus an explicit "no CEO" alternative that carries the filing-level features (fitted as a penalized stratified Cox model, which is the conditional logit likelihood). Each was also trained on low-band filings only. Out-of-fold by organization (5 folds). Lambda and the thresholds t1/t2 are chosen inside the 4 training folds (nested). Every number comes from lab_decide/lab_err/lab_score.

## Numbers (low band, 1,233 filings; step 09 = 68.2% right, loss 93.8 per 100)

| Variant (router: model in the low band, step 09 in high/medium) | Low right % | Low loss/100 | Overall right % |
|---|---|---|---|
| Step 09 | 68.2 | 93.8 | 86.8 |
| **Logit, thresholds tuned for right %** (best) | **81.2** | 51.9 | **91.1** |
| Clogit + none, trained on low only, tuned for right % | 81.1 | 51.1 | 91.0 |
| Logit trained on low only, tuned for right % | 80.4 | 53.7 | 90.8 |
| Clogit + none, tuned for right % | 79.6 | 56.1 | 90.6 |
| Clogit + none, tuned for loss | 63.6 | 43.1 | 85.3 |
| Logit, tuned for loss | 64.0 | 48.6 | 85.4 |

- **Using a model everywhere is worse.** The logit is 67.8% right overall and the clogit 69.6%, against 86.8%. Loss-tuned thresholds name someone in hundreds of board-run filings, at a cost of 0.1 each.
- **Tuning for loss and tuning for right % disagree.** The loss-optimal t1 is about 0.01-0.05. Tuned for right %, t1 is about 0.2-0.35 and t2 0.95 or more.
- **Selection.** The best variant was picked among 8 on the out-of-fold set; the top three are within 0.8 points.
- **Competition (clogit) does not beat independent scoring on right %.** It does reduce swaps (58 against 81 when tuned for loss). The rivals help decide *which person*, not *whether anyone*.

## Fixes and breaks (best variant, low band)

217 filings fixed and 57 broken: a net gain of 160 (+13.0 points).

- **Fixed:** 84 misses, 73 swaps and 51 extras became right, and 9 board-run filings are now correctly left without a CEO.
- **Broken:** 37 filings correctly left without a CEO now name a volunteer president, 13 right picks became misses, and 6 became swaps.

## Top features (standardized coefficients)

- Hours (log): +0.74
- `n_ceo09_hm`: +0.53
- Head title: +0.47
- CFO/treasurer title: -0.44
- Top own pay: +0.44
- 990-EZ board probability: -0.43
- Vice title: -0.43

In the ablation, dropping step 09's echo costs 4.6 points and dropping the panel features 2.4 points.

## Where it fails (232 errors: 86 swaps, 67 misses, 78 board-run, 1 extra)

1. **System CEO vs local executive** in health-system subsidiaries: 48 of the 86 swaps. Needs a person-to-entity link.
2. **Labeled CEOs without a head title** in "paid people but no CEO found" (a treasurer, chair, "employee" or director of operations). They score 0 to 0.2.
3. **Volunteer presidents and teachers/principals** in board-run filings. Their scores overlap those of true small-organization CEOs. Needs a filing-level "is there an executive" signal from Part I/IX (employees, compensation).
