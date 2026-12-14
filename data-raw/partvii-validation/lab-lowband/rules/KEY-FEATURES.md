# Key features: rule mining on step 09's low band

Three rules survive the out-of-fold test. They run only in low-band filings (`band2 == "low"`), in order, on top of `s9_pick`:

1. **H3, panel continuity (fills a miss).** Step 09 names no one, but exactly one listed person was named CEO by step 09 (at high or medium) in the year before or after. Name that person.
   `n_pk == 0 & prev_ceo == 1 & n_prev_ceo == 1`, where `prev_ceo = ceo09_prev | ceo09_next`.
   The driver is the synthid panel. A CEO doesn't vanish for one year; step 09 simply lost them that year.
2. **A1, role-model fallback (fills a miss).** Step 09 still names no one. Name the one person the role model gives a non-trivial CEO probability, as long as they hold no finance title and aren't tagged former.
   `n_pk == 0 & diag.p_CEO >= 0.0146 & !t_cfo & !t_former`, unique.
   The drivers are `diag.p_CEO`, plus no CFO/treasurer title and no former/past/emeritus tag. On each set of 4 training folds, rpart split first on `diag.p_CEO` at about 0.01 to 0.018. A miss costs 3 and a wrongly named CEO in a board-run filing costs 0.1, so a rule with about 53% precision still pays.
3. **H4, keep the continuing CEO (fixes an extra).** Step 09 names several people and at least one of them was its CEO in a neighbouring year. Drop the others.
   `n_pk >= 2 & n_pk_prev >= 1 & prev_ceo == 0`, dropping the matching people.

What didn't carry weight:
- Pay ranks, hours and the officer box. They were useful inside rpart but unstable across folds.
- Former/dated title tags. Dropping these people does harm, because the tagged person is often the labelled CEO.
- The head-title swap. Switching from a pick with no head title to the unique head-titled officer is right and wrong about equally often.
