# Rule mining on step 09's low band: report

**Method.** Step 09's 1,233 low-band filings had these errors: swap 136, miss 133, extra 73, board-run 50.

I grouped them into four archetypes by `why2` and error type:
- A: no one named, so a miss. Mostly "paid people but no CEO found" and "no paid people".
- B: several named, so an extra. Mostly "several CEOs".
- C: one named, the wrong person, so a swap. Mostly "CEO inferred from pay, in a network", "CEO title, not the best paid", "model path" and "system/local heads".
- D: someone named in a board-run filing.

Each archetype has an action:
- A: add a person (unique, or the top paid if several match).
- B: drop people.
- C: swap to a unique match, or to the top paid if several match.
- D: clear the pick.

The conditions came from rpart (depth 3, so at most 3 conditions). Every node path of a tree fitted on 4 folds was a candidate. I kept the path with the best training net loss and counted it on the 5th fold, applying the rules in sequence.

Six pre-specified rules (H1 to H6) went through the same test. All counts below are out of fold, summed over the 5 folds. "Precision" is the share of fired filings that are right after the rule, with a Wilson 95% interval.

A rule was kept if its total loss change was negative and it lowered loss in at least as many folds as it raised it. The kept set was then re-run.

## Kept rules (final sequential pass)
| rule | plain words | fired | fixes | breaks | loss change | precision [95% CI] |
|---|---|---|---|---|---|---|
| H3 | no one named: take the unique person step 09 named CEO in a neighbouring year | 35 | 28 | 5 | -79.5 | 80% [64, 90] |
| A1 | no one named: take the unique person with role-model CEO prob >= 1.5%, no finance title, not former | 95 | 50 | 38 | -132.2 | 53% [43, 62] |
| H4 | several named: keep the neighbouring-year CEO(s), drop the rest | 75 | 19 | 0 | -3.0 | 91% [82, 95] |

Notes on the kept rules:
- 36 of A1's 38 breaks are a CEO named in a board-run filing, which costs 0.1 each.
- H4's 0 breaks don't make it free: some extras turn into swaps.
- No rule has a precision lower bound of 96% or more. So no rule can move a filing out of the low band; they raise accuracy, not confidence.

## Rejected (out of fold)
| rule | fired | fixes | breaks | loss change |
|---|---|---|---|---|
| A2 add top-paid match | 64 | 25 | 29 | -52.1 (3 of 5 folds worse) |
| H2 drop former/dated among several | 63 | 9 | 17 | +54.0 |
| B1 mined drop | 22 | 5 | 2 | +27.0 |
| H6 swap to unique neighbour-year CEO | 66 | 23 | 19 | -20.0 (3 of 5 folds worse) |
| H5 swap to unique head-titled officer | 133 | 43 | 46 | +15.0 |
| C1/C2 mined swaps | 0 | 0 | 0 | no condition had positive training gain |
| D1 clear pick | 123 | 49 | 29 | -7.9 in pass 1; +39.8 in pass 2 |

H1 (unique full-time officer with a head title) never fires: step 09 already picks that person.

## Numbers (`lab_score`, picks p = 1, t1 = t2 = 0.5)
| | right % | swap | miss | extra | board-run | loss/100 |
|---|---|---|---|---|---|---|
| step 09, low | **68.2** | 136 | 133 | 73 | 50 | 93.8 |
| + rules, low | **72.6** | 149 | 46 | 50 | 93 | 76.4 |
| step 09, all | 86.8 | | | | | 40.4 |
| + rules, all | 88.2 | | | | | 34.6 |

High and medium are unchanged (98.9% / 94.5%), because the rules fire only in the low band. That makes the router version and the "everywhere" version the same.

**What changed in the low band** (`changes-by-why.csv`):
- Fixed: 56 misses in "paid but no CEO found", 18 misses in "no paid people", 4 in system/local, 15 + 2 extras in "several CEOs", 2 extras and 2 swaps elsewhere.
- Created: 43 board-run filings (right_none to named; 36 in "paid but no CEO found"), 9 miss-to-swap, and 6 extra-to-swap.

## Where it fails
- **Swaps in network filings: no rule.** This covers "CEO inferred from pay, in a network" (62 left), "CEO title, not the best paid, in a network" (19), the model path (13) and system/local heads (13).
  - The true CEO usually holds a head title (87%, against 38% for the wrong pick), but there are often several head titles.
  - Every swap rule is about half right, and a wrong swap costs 5.
  - What would fix it: knowing which entity's head the title refers to (a local versus a system or parent qualifier), plus the 990 role in the Schedule R or networked990 for all years, not only 2022-23.
- **Extras among several CEOs: 44 left.** Former/dated tags point the wrong way. A start/end date for each officer would fix this.
- **Board-run picks: 93.** Clearing a pick gains 0.1 and a wrong clear costs 3, so a rule would need more than 97% precision. None reaches it.
- **Residual misses: 40.** These have no panel CEO and no model signal.
