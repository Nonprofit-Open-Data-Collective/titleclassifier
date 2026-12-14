# Key features: panel decoding (lab-lowband/panel)

## The per-filing score (xgboost, one row per person per filing)
Ranked by gain in a fit on all development data (`importance.csv`):

1. **Step 09's own view of the person.** These come first by far: `diag.p_CEO` (the role model's CEO
   probability), `s9_pick`/`ceo` (step 09 named them) and `diag.rules_role=CEO`. Together they carry
   about 75% of the gain. The model mostly re-weighs step 09. It learns when to trust step 09's pick
   and when to fall back on its runner-up.
2. **Head title and pay rank among heads.** `t_head` (CEO/president/ED/administrator/GM), `head_own_rank`
   (rank by own pay among people with a head title), `own_gap` (pay lead over the next person), and `n_head`
   (how many heads compete).
3. **Panel echo (step 09's picks in other years, not labels).** `n_ceo09_hm` (how many other years step
   09 named this person CEO at high or medium confidence) is the 4th feature by gain. `n_years` and
   `ceo09_prev/next` add a little. Dropping all the panel features costs 1.2 to 1.7 points of low-band right %
   (`ablation.csv`).
4. **Size and type of the role.** Hours, total pay, related-org pay share, the officer box, and board size.

## The joint decoder (HMM per organization)
The state each year is which person (EMP_ID) is CEO, or none. Scoring:
- **Emission:** w * logit(p) for a person, and 0 for none. The nested tuning always chose **w = 0.6**, which
  flattens the per-filing score.
- **Stay vs change:** staying costs nothing. A change costs c, and the chosen c is usually **1** (folds chose
  0, 0.5, 1, 1, 1, 2 and 3).
- **Transition marks lower the change cost.** With a dated, interim or former title on a head or a top-2-paid
  person (this year or last), the penalty is scaled by **0.25 to 0.5**. When the person stepping in is newly
  listed in that year, it is scaled by **0.25**. Both discounts were chosen in almost every fold, and they match
  the data: label changes happen in 35.7% of year pairs with a mark, against 8.2% without one.
- **Decision:** the decision uses the posterior marginal. The top person is named if their marginal is
  >= 0.20 to 0.25. A second person was never named (t2 = 1.01 in every fold), so the model makes no "extra"
  errors.

## In plain words
The decoder says: "if the same person looked like the CEO last year and next year, lean toward them this
year. If the titles show a handover, or a new face appears, let the CEO change." Most of that information
already reaches the per-filing model through step 09's cross-year echo (`n_ceo09_hm`, `ceo09_prev/next`). This
is why the decoder adds only a little on top.
