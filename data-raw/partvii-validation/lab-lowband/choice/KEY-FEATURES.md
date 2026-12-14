# Key features: choice models (penalized logit, conditional logit with a "none" option)

Source: `coefficients.csv` (full-data fits, standardized = beta x sd) and `ablation.csv`
(drop one family, refit out-of-fold, re-tune thresholds nested).

## What drives the person score (penalized logit, top by standardized effect)
1. **Hours** (`l_hrs`, +0.74): the more hours a person reports, the more likely the CEO. Strongest single term.
2. **Panel: named CEO by step 09 at high/medium in other years** (`n_ceo09_hm`, +0.53): continuity across years
   of the same person (synthid) is the second-strongest signal.
3. **Head title** (`t_head`, +0.47; CEO/president/ED/administrator/GM), and the negative officer titles
   **CFO/treasurer** (-0.44), **vice** (-0.43), **secretary** (-0.36).
4. **Top own pay** (`own_rank1`, +0.44) and related-org pay (`l_rel`, +0.36).
5. **Step 09 echo**: the 990-EZ role model's `p_BOARD` (-0.43) and `p_CEO` (+0.19), the officer box (`off`, +0.37),
   step 09's own pick (`s9`, +0.20), the thesaurus/eligibility flags.
6. **Field**: many head-titled rivals in the filing lower everyone's score (`n_head`, -0.36); big rosters (-0.31).

The conditional logit (rivals compete in a softmax, plus a "no CEO" alternative) ranks the same person-side terms
(hours, p_BOARD, officer box, pay gap to the next person, head title, panel). Its "none" option is pushed down by:
someone in the roster named CEO by step 09 in a neighbouring year (`none_max_ceo09_any`), a full-time person present,
a large top related pay, and a "CEO title, not the best paid" reason; and pushed up by officer-box people being present
(volunteer-officer boards).

## Family ablation (router, thresholds tuned for right %, low band; full logit = 81.2% right, loss 51.9)
| dropped | logit right / loss change | clogit right / loss change |
|---|---|---|
| step-09 echo | -4.6 pts / +9.0 | -3.9 / +9.8 |
| panel | -2.4 / +8.2 | -1.2 / +2.5 |
| title | -1.2 / +6.4 | +1.3 / -2.3 |
| boxes | -1.1 / +5.9 | +0.9 / -0.6 |
| pay | -1.2 / +2.5 | +0.8 / +0.1 |
| network / Schedule R | -0.8 / +2.6 | +0.3 / -1.1 |
| hours | +0.6 / -0.8 | +0.7 / +1.8 |
| field | +0.5 / +0.9 | +1.4 / +0.9 |

Plain words: the step-09 echo (its pick, path, reasons, internal role model) and the cross-year panel are the only
families whose loss is clearly larger than noise (one low-band filing = 0.08 pts; differences under ~1.5 pts are noise).
Hours, pay and field are individually strong but redundant with each other: drop one and the others cover it.
Network/Schedule R features add little, because networked990 roles exist only for 2022-23.
