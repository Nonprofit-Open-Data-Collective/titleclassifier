# Feature design for review (refinement lab, Prompt 1)

*Draft 2026-12-13, revised the same day with the review decisions in section 9
(labels option c, two model tracks, confidence by title type). The
framework is `data-dev/REFINEMENT-LAB-FRAMEWORK.md`. Companion files:
`features.csv` (one row per proposed feature) and `RULES.csv` (every step 09
rule as it stands, plus candidates). Nothing here is built yet.*

## 0. Problem card (Prompt 0, partly verified)

| Task | Group | Item | Label | Choose | "None" valid? |
|---|---|---|---|---|---|
| has-CEO | filing (`object.id`) | the filing | any person is CEO | yes / no | — |
| pick-CEO | filing | person (`person.id`, one row per person) | `ceo` flag | 1, sometimes 2+ (co-CEOs; transition overlap) | yes (board-governed, no paid staff) |
| board | filing | person | board seat yes / no | any subset | yes |
| role | person | role label | CEO / OFFICER / BOARD / MANAGER / PROFESSIONAL / STAFF | exactly 1 | UNSURE |

**Verified:**
- **Testing frame:** `PARTVII_DIR/lab-panel/` (`32-lab-panel.R`, FINDINGS
  F-037). About 3,000 organizations × TY2010-2024, with inclusion
  probabilities, a locked 20% holdout and 5 folds, all assigned by
  organization.
- **Current system:** step 09 (`resolve_roles()`). Its outputs (`role.*`,
  `org.leadership`) are already in `classified.parquet`.
- **Data columns:** every source column cited in `features.csv` exists in the
  S3 `classified/` and `people-by-ein/` tables. That was checked against the
  schema; each feature has not been built and checked one by one yet.

**Not settled (needs you):**
- **Labels: decided, option (c).**
  - The already-labeled organizations (F-031 sample and holdout, gold v2)
    join the panel as a purposive `legacy` stratum, with all 15 years of
    their filings. They have no inclusion probability, so population
    estimates leave them out. The F-031 held-out organizations stay in the
    locked holdout.
  - A round-0 random draw of 200 filings, one per organization, from the
    `random` component (40 of them in the holdout) is the unbiased check
    (`label-round0.csv`, with each filing's labeling probability).
  - The label disagreements (NEXT-PLAN item 1) are settled before any model
    comparison.
- **Costs.** The cost of a wrong CEO accept, of a review and of a miss, and
  the review capacity per 1,000 filings. These set the operating point.
- **Mode.** Whether the lab may use *next year's* data. That is allowed for
  retrospective panel classification; it is not available when one new
  filing arrives. See the `runtime` column below.

## 1. Unit and grain

- **Item = one person on one filing.** Step 09 already collapses split-title
  rows to one person (`role.primary`). Features from several rows are
  aggregated per person: any-flag, max pay and hours, and the set of titles.
- **Group = filing.** Competition features are computed within the filing.
- **Panel features** link the same person across years by synthid `EMP_ID`,
  within the organization.

## 2. Families (counts are rows in `features.csv`)

| Family | n | Built from | Main idea |
|---|---|---|---|
| A. Item attributes | 39 | pay (organization / related / other), hours, the 6 checkboxes, every step 06 status flag, **checkbox checks (IRS pay thresholds, title-pay logic), institutional actors** | Pay and hours in bands set at step 09's own thresholds; each box as a tri-state with `not_available` on 990-EZ, not 0 |
| B. Comparison atoms | 14 | crosswalk level, board role, domain, SOC, match type, **qualifier (strata) and qualifier word**, step 08 taxonomy flags, step 09 title tests, thesaurus | Title against the role lexicons; qualifier x level (DEPUTY EXECUTIVE DIRECTOR is subordinate, CO-CEO is duplex, COMMITTEE CHAIR is not the board chair) |
| C. Presence tri-states | 5 groups | 38 keywords on the raw and on the standardized title | `raw only` catches signals the standardizer dropped (CEO/PRESIDENT -> BOARD PRESIDENT) |
| D. Graded similarity | 5 | `title.v7`, raw vs standard | Distance to CEO / ED / PRESIDENT; how far standardization moved the title; truncation |
| E. Rarity and frequency | 6 | population title counts | How informative a title is; each title's population rate of pay, officer box and trustee box |
| F. Provenance | 9 | return flags, list order, **the v1-v7 title path**, multiple-title markers | Which steps rewrote the title and how many; split-title order; amended, partial year, group return; list position |
| G. Structure | 8 | pay and hours ranks and shares | Place within the filing |
| H. Competition | 15 | counts and gaps within the filing, step 08 `num.*` counts | Rival CEO titles, pay gap to the runner-up, ties at the top, working-board share |
| I. Cross-time | 37 | synthid `EMP_ID` | Last year's role, title, box and pay; the incumbent's presence; tenure; blip shape; leave-one-out long-run role; **title, box and pay-band consistency across years; churn (retained / new / departed); pay volatility within a person; checkbox consistency across years** |
| J. Group context | 9 | Part I, BMF, `org.type` | Form, expense size, organization type, NTEE, subsection, year, board size |
| K. Existing rule outputs | 8 | step 09 | Position, role, CEO type, leadership; internal flags and model probabilities if exposed |
| L. Filing structure | 32 | the whole filing's titles, pay and hours | Is a chair identified (and paid, and also the exec)? How complete is the board officer slate? Paid staff vs stipended board; does plain DIRECTOR repeat (the board of directors)? Pay concentration; clinical / academic / artistic / curatorial / investment staff; dual leadership lines |
| M. Organization archetype | 7 | NTEE, subsection, `org.type`, population priors | Archetype; how often its CEO is not the top earner; the titles that out-earn its CEO; department heads vs the chief; pay rank among administrators only; pay through related organizations |
| N. Part VI governance | 8 | Part VI lines 1a, 1b, 3, 6-7, 15a (990 only) | **Voting members: an independent check on board size** (labeled BOARD count against the seats the filer reports); independent members; delegated management; members elect the board; a CEO pay process |
| O. Schedule J | 10 | Schedule J Parts I-II (filers paying someone over $150k) | Itemized pay mix per person (base, bonus, deferred, related-org, paid out from prior years), perks and severance: the chief executive's pay looks different from a clinician's or a departed executive's |

**Considered and rejected:**
- **Person names, gender and parsed name parts.** They don't describe the
  role, and they risk fitting individuals. They are used only for linking.
- **The organization name as free text.** `org_type` already carries the
  useful part, and the name was used to build it.
- **Raw title as a high-cardinality factor.** Replaced by the keyword
  tri-states, the crosswalk atoms and the title-frequency priors, which
  generalize to unseen titles.
- **Schedule O text.** Not in the panel. Worth asking for, since it explains
  some "SEE SCHEDULE O" titles (`flag_sched_o` marks them).
- **Cross-organization person links** (synthid profiles `n_orgs`). The
  cross-organization linkage is only tested in a few metro areas so far.
  Revisit when it is built.

## 3. Encoding (framework conventions)

- **Checkboxes take three levels:** yes / no / `not_available` (990-EZ). A
  missing box and an unchecked box are different evidence. This is the
  biggest encoding change from the current model, which reads 990-EZ boxes
  as 0.
- **Keywords** are tri-states over raw vs standardized title: both / raw
  only / standard only / neither.
- **Cross-time features** add a `not_seen` level for a person absent last
  year, rather than NA.
- **Counts and pay** use `log1p`. Hours are capped at 80.
- **Population priors** (family E) are smoothed rates computed on the
  training folds only, so the holdout's titles don't inform them.

## 4. Runtime classes (`runtime` column)

| Class | Available when | Use |
|---|---|---|
| `filing` | one filing alone | everything the package can ship today |
| `panel-past` | earlier filings of the same organization are linked | shippable if synthid links are part of the pipeline |
| `panel-both` | earlier and later filings | retrospective panel cleaning only; never in a model meant for single new filings |

Every model should be fitted twice, with `filing` features only and with
`filing` + `panel-past`. That shows what the panel is worth. `panel-both`
features belong in a third, retrospective track.

## 5. Rules (`RULES.csv`)

- **R01-R22 are step 09 as it stands:** the position rules, designation,
  the chair veto, imputation eligibility, rule 7, the thesaurus, the
  stipend demotions, the 990-EZ route and the model guard.
- **R23-R33 are candidates:**
  - from NEXT-PLAN item 2: stipend officers, multi-CEO systems, the overlap
    rule;
  - from the feature design: related-org pay only, institutional trustees,
    the split-title CEO loss, truncated titles;
  - from F-036's 15-year panel: incumbent continuity, A-B-A blips under an
    unchanged title, inferred CEOs that dissent from the long-run role, and
    form switches.

Severity is not decided here. The foundation measures each rule's
reliability (fires, fires on the truth, precision) and that decides hard,
soft or feature (framework section 2).

## 6. Leakage audit

| Risk | Features | Handling |
|---|---|---|
| Echo of the system under test | family K; `prev_role`, `ever_ceo_before`, `prev_ceo_*`, `next_role`, `consensus_role_loo` (built from step 09's roles in other years) | Mark as echo. Report every model with and without them. Never use labels that were confirmed from step 09's output for the with-echo run. |
| Same-year leakage in cross-time features | `consensus_role_loo` | Leave-one-year-out: the year being classified never counts toward its own consensus. |
| Population priors seeing the holdout | `title_freq`, `title_p_*` | Compute inside each training fold. The holdout never contributes. |
| An organization on both sides of a split | every panel feature | Folds and holdout are by organization (`32-lab-panel.R`). |
| Training data of the shipped 990-EZ model | `model_p_*` | Its training organizations (2019-23 calibration sample) are excluded from the panel. |
| Weak labels used as features | silver labels (F-026), long-run consensus | Weak labels can be label *sources* (Dawid-Skene, Prompt 3) but never inputs to the same model. |

## 7. What step 09 would need to expose

Four features need small, behavior-neutral changes in `R/09-*.R`. They return
values step 09 already computes; the regression gate must stay identical.
- `thesaurus_ceo`, `thesaurus_not_ceo` (internal `.th_ceo`, `.th_not`);
- `rule_desig`, `rule_chair_pattern`, `rule_elig`, `rule_rule7`;
- `model_p_<role>`: class probabilities from `predict_roles()`.

**Decided 2026-12-13:** they are returned only when `resolve_roles(...,
diagnostics = TRUE)` is set, so the default output does not change and the
regression gate stays identical. To be built with the foundation (Prompt 2).

## 8. For review: questions still open

1. ~~Labels~~: decided, option (c) (section 0).
2. ~~Retrospective track~~: decided, two parallel tracks (section 9).
3. ~~Exposing step 09's internals~~: decided, behind `diagnostics = TRUE`
   (section 7).
4. ~~Error tolerance and review unit~~: decided (section 14). Was: how sure before an
   auto-accept, which error is worse, and whether a review covers a filing,
   a person or an organization's timeline.
5. Anything missing from the families? Candidates I did not add:
   - Schedule J compensation detail;
   - the Part VI governance questions (number of voting members, independent
     members);
   - Schedule O text.

   Part VI's voting-member count would give the board task an independent
   check on board size.

## 9. Two parallel tracks (decided 2026-12-13)

Every paradigm fits two models on the same folds, labels and evaluator:

| Track | Features | Purpose | Ships as |
|---|---|---|---|
| **X, cross-section** | `runtime = filing` only | What one filing can tell us | package code (step 09 rules, or rules plus a model) |
| **P, panel** | X + `panel-past` + `panel-both`: synthid links, title / box / pay consistency, blip shape, leave-one-out long-run role | The cleanest retrospective labels for the panel data | a panel-cleaning pass over the S3 build, outside the package |

A middle fit, **X + `panel-past`**, is also reported: what a pipeline with
synthid links but no look-ahead would gain.

### Measuring what time adds

1. **Information gain.** For each task, the metric difference P - X and
   (X + past) - X on the same out-of-fold groups, with bootstrap intervals by
   organization. Also the drop in log-loss, which measures information
   directly rather than through one operating point.
2. **Where it helps.** The gain broken down by region:
   - form (990 / 990-EZ);
   - size;
   - organization type;
   - the qualifier and title layer of section 10;
   - organizations seen 2-4, 5-9 or 10-15 years (no help is expected for
     one-year organizations).
3. **How often time is enough to resolve a conflict.** A *conflict* is a
   person-filing where the cross-section evidence disagrees with itself.
   This is fixed before modeling, from features only:
   - checkbox vs title (trustee box on an exec title, officer box on a board
     title);
   - track X's out-of-fold probability between 0.2 and 0.8;
   - X's pick differs from step 09's;
   - two or more CEO candidates within 10% pay of each other.

   For each conflict, record:
   - **resolvable:** the panel evidence is decisive, i.e. the person has 3+
     other years with a 2/3 long-run role, or an A-B-A blip with an
     unchanged title;
   - **resolved correctly:** P's decision matches the label.

   Report the resolvable share and its precision with Beta intervals, overall
   and by region. "Time resolves 70% of conflicts at 97% precision" is the
   headline this produces.
4. **Echo control.** The panel features are built from step 09's roles in
   other years, so P is partly step 09 voting with itself. P is reported:
   - with and without the role-based panel features (`prev_role`,
     `consensus_role_loo`, `next_role`), keeping the raw consistency
     features (title, box and pay across years), which do not echo;
   - on independently labeled cases only (framework section 11).

### How the tracks feed each other

- **Distillation (Prompt 10).** P labels the whole unlabeled panel (about
  3,000 organizations × 15 years). X is then refit on P's confident labels,
  not just the hand labels: the panel teaches the cross-section model.
  - Check X-distilled against X-hand on the hand-labeled out-of-fold groups.
  - Watch the echo. P's confident labels lean on step 09's past calls, so
    distilled X can inherit step 09's systematic errors. The random-stream
    labels are the check.
- **Labeling.** Where X and P disagree, the case goes to the label-growth
  queue (Prompt 7). Those are the cases where time changed the answer, the
  most informative ones to label.

## 10. Confidence by title type (decided 2026-12-13)

The problem map (Prompt 9) reports confidence for each stage of the title
pipeline, so a user can see how far to trust a role given how its title was
read. `CONFIDENCE-TABLE.csv` has one row per (layer, category, task), with n,
precision / accuracy and a Beta interval, computed with the sample weights:

| Layer | Category | Example rows |
|---|---|---|
| Step 06 status | each status flag, and none | INTERIM, OUTGOING, FORMER, FUTURE, FOUNDER, AT LARGE, EX OFFICIO, REGIONAL, PARTIAL, SCHED O |
| Step 07 standardization | match type x qualifier | exact / pattern / unmapped; superior / subordinate / duplex / regional / committee / none |
| Step 07 path | number of steps that rewrote the title | 0, 1, 2, 3+; split-title order 1 vs 2+ |
| Step 08 taxonomy | level x board role | CEO, OFFICER, MANAGER ...; CHAIR, VICE CHAIR, MEMBER ... |
| Step 09 decision | how the role was reached | CEO designated / co-ceo / interim / imputed / thesaurus / model; position source title+pay / checkbox / title |
| Final title | `title.standard`, the top 50 titles and the rest pooled | EXECUTIVE DIRECTOR, PRESIDENT, TREASURER ... |

- Each row is reported for the baseline (step 09), track X and track P. That
  gives a direct read of where time improves confidence for each title type.
- Rows under 30 cases are marked.

**Before labels exist,** the 15-year panel already gives a label-free proxy
for the same table. For each category, report:
- cross-time stability;
- dissent from the long-run role;
- blip rate.

(F-036 measures these by role and CEO type.) That proxy can be built now
from the `longpanel` case files.

## 11. Context and organization archetypes (added 2026-12-13)

### How many context variables?

There's no fixed number. Any summary of the filing's other rows can describe
the field around one person, and the design caps it at what can be named and
explained. Families L (26) and M (7) add 33, and families H and J already had
24. They answer three kinds of question:

- **Is the slot already filled?** Is a chair identified (and paid, and also
  carrying an exec title)? How complete is the board officer slate? Is there
  an EXECUTIVE DIRECTOR next to a PRESIDENT, which makes the president the
  board's? These matter most for the chair-vs-CEO boundary.
- **What does a repeated title mean?** Plain DIRECTOR held by 3+ mostly unpaid
  or trustee-boxed people names the board of directors (`director_means_board`,
  rule R38). A single paid DIRECTOR is staff, and may be the chief.
- **What kind of staff is there?** Paid staff vs stipended board, people at
  35+ hours, pay concentration, and clinical / academic / artistic /
  curatorial / investment titles. These say whether the CEO competes with
  professionals who out-earn them.

Every L feature is computed per filing from its own rows, so it is
cross-section and shippable.

### Modeling the hard organization types

F-038 (`33-ceo-pay-rank.R`, 1.26 million full-990 filings with a paid,
title-designated CEO) shows where pay is a poor guide to the CEO:

| Archetype | CEO not top paid | Out-earners |
|---|---|---|
| hospital | 56% | doctors, unmapped clinical titles, medical directors |
| clinic / health service | 41% | doctors, medical directors, CMOs |
| college / university | 31% | "BOARD PRESIDENT" (likely the university president misread), deans, coaches |
| performing arts | 15% | artistic and music directors |
| museum | 5% | (pay is not the problem here) |
| most other types | 7-12% | CFOs, paid board titles |

Museums are hard for a different reason than hospitals: the issue is what a
title means, not who is paid most. Five ways to model this, cheapest first:

1. **Archetype features in both tracks** (family M):
   - `archetype`;
   - the archetype's `arch_ceo_not_top_rate`;
   - an `outearner_title` lexicon learned per archetype on the training
     folds;
   - `pay_rank_among_admin`, i.e. the pay rank with clinical, academic and
     artistic titles removed.

   A boosted model can then learn that "top paid" means little in a hospital.
2. **Candidate rules** R34-R39:
   - rank among administrators in hospitals and clinics;
   - artistic directors are not the CEO when an executive director is
     present;
   - flag the university "board president" who out-earns the CEO;
   - department heads are never the CEO;
   - DIRECTOR-as-board;
   - flag paid board titles that out-earn the CEO.

   The foundation measures each one's reliability before deciding severity.
3. **A fork test** (framework section 4). Does a per-archetype model, shrunk
   toward the global one, beat the global model for hospitals / clinics,
   universities and performing arts? Adopt the fork only if the interval
   excludes zero on the holdout. This is the formal test of whether these
   archetypes need their own route, like the 990-EZ route.
4. **Discover archetypes from structure, not just NTEE.** NTEE is missing or
   wrong for many organizations (about a quarter of the F-038 filings have no
   usable code). A small clustering of filings on family-L structure (clinical
   share, artistic share, pay concentration, CEO-not-top) finds "behaves like
   a hospital" without the code. It runs only if steps 1-3 leave a gap
   (framework section 4, tool 4).
5. **Enough labeled cases per archetype.** The panel's `orgtype` component
   oversamples the CEO-thesaurus types (lodges, unions, veterans posts...) but
   not hospitals, clinics or performing arts. Proposed: add an `archetype`
   component (about 40 organizations each for hospital, clinic, university,
   performing arts and museum), so each has enough cases to certify a rule
   (framework section 6: about 150 cases a rule; label rounds would focus
   there).

## 12. The staged pipeline and iterative refinement (decided 2026-12-13)

The lab follows the package's own stages. Each stage treats the previous
stage's labels as **guesses**: optional inputs, never truth.

| Stage | What | Track | Where it lives |
|---|---|---|---|
| A. Clean and map | Natural-language cleanup and deterministic mapping (steps 01-08): title versions, status flags, crosswalk level, qualifier, board role | both | package, unchanged |
| B. Cross-section cleanup | A classifier that resolves ambiguous titles (PRESIDENT, DIRECTOR, VP, SECRETARY...) from the filing's context (families A-H, J-M) | X | package (step 09, then rules plus a model) |
| C. Longitudinal cleanup | Link people over time (synthid) and re-classify with cross-time context (family I) | P | panel-cleaning pass over the S3 build |
| D. Triangulation | Re-run the class models in an order, each reading the others' current guesses, until the labels settle | X and P | both |

### Stage D: one model per class, run in an order

Refining one class changes the context for the others. Once the board is
known, an unpaid PRESIDENT with a full board slate is the board's. Once the
CEO is known, a second CEO-like title is more likely an officer. So each
class has its own model, which reads the other classes' current guesses as
inputs:

- **Proposed order:** board -> CEO -> officers -> staff (manager /
  professional / staff) -> board -> CEO. Board goes first because it is the
  most stable class (99.3% year to year, F-036) and is checkbox-confirmed.
  The second board and CEO passes use the refined officer and staff calls.
- **Guess inputs** are the family-L "slot filled" features computed from the
  current pass rather than the crosswalk:
  - is a chair identified;
  - how many CEOs are named;
  - how complete the board officer slate is;
  - how many officers there are;
  - this person's current guess for each class.

  At pass 0 they come from stage A/B (crosswalk and step 09).

**Guards, so the passes help rather than echo:**
1. **Guesses are optional by design.** Train each class model with the guess
   inputs randomly masked (dropped for a share of groups). The model then
   works with or without them, and does not merely copy the last pass.
2. **Out-of-fold guesses only.** A guess used as an input in training must
   come from a model that did not see that organization (stacking discipline).
   Otherwise the passes leak the labels.
3. **Labels are never inputs.** Hand labels score the passes; they never feed
   one.
4. **Stop rule.** At most 3 full cycles. Stop early when fewer than 0.1% of
   person-filing calls change between cycles. Calls that keep flipping
   (oscillation) are an ambiguity signal and go to the review queue.
5. **The order is tested, not assumed.** Compare the proposed order against
   CEO-first and a single joint model on the same folds. In the framework's
   terms the order is an `order` gene and each pass a `model` gene
   (section 5). Keep the cheapest order within the interval of the best.
6. **Each pass is scored on its own** (the RESULTS.csv row per pass), so the
   gain of every step in the cycle is visible. A pass that adds nothing is
   dropped.

In the X track, every guess comes from the same filing, so stage D is still
cross-section and can ship. In the P track, the guesses also include other
years' calls (`prev_role`, `consensus_role_loo`).

## 13. Error tolerance and review unit (the question as asked)

The framework sets its operating point from three choices. In plain terms:

1. **How sure before an auto-accept?** When a CEO is named with no one
   checking, how often may it be wrong:
   - 1 in 100 (99% precision);
   - 1 in 200 (99.5%);
   - 1 in 1,000 (99.9%)?

   The stricter the target, the more cases go to review, and the more labels
   are needed to *show* the target is met. With no errors observed, showing
   99% takes about 300 checked auto-accepts per region; 99.5% takes about
   600 (framework section 6).
2. **Which mistake is worse?**
   - (a) naming the wrong person as CEO;
   - (b) naming no CEO when there is one;
   - (c) naming a CEO for a board-run organization that has none.

   A rough ratio is enough, e.g. "a wrong CEO is 3 times as bad as a missed
   one".
3. **What does one review cover, and who does it?** Three possible units:

   | Unit | The reviewer sees | One decision settles |
   |---|---|---|
   | filing | one filing's Part VII list | that filing's CEO and board |
   | person-panel | one person across all their years at the organization | that person's role in every year |
   | organization timeline | all years of one organization: the CEO succession and board changes | every filing of the organization (up to 15) |

   - The cross-section track (X) is naturally reviewed per filing.
   - The panel track (P) is naturally reviewed per organization timeline:
     one look at a 15-year CEO succession settles many filings at once, and
     makes blips and transitions obvious.
   - Reviewers can be tiered: auto-accept -> model review (Opus reached 96%
     of filings at about $11 per 1,000 filings, F-035) -> human review for
     what the models split on. Capacity is then a budget, in dollars per
     round for model review and hours per round for human review, rather
     than "reviews per 1,000 filings".

## 14. Decided 2026-12-13: tolerance, error severity, timeline calibration

**Auto-accept target: 99% precision** (1 wrong CEO in 100 auto-accepts),
certified per region. With no errors observed that takes about 300 checked
auto-accepts per region.

**Error severity, worst first.** The evaluator weights errors in this order;
the weights are a starting point, to tune:

| Rank | Error | Why | Weight |
|---|---|---|---|
| 1 | **Swap:** a real CEO exists, is missed, and someone else is named | Hard to detect: the filing looks fine | 5 |
| 2 | **Miss:** a real CEO exists and none is named | Bad, but flaggable: such filings can be left out of a study | 3 |
| 3 | **Extra leader:** a second CEO who holds another leadership role (artistic director, director of collections, medical director) | The real CEO is still named | 1 |
| 4 | **Cross-time-fixable:** an error that comparing titles, pay or hours across years would catch (a mislabeled transition year, a one-year blip) | The panel pass repairs it | 0.5 |
| 5 | **CEO named in a board-run organization** | Those organizations mostly leave the study (paid-CEO samples) | 0.1 |

Consequences:
- **The swap is what the 99% target protects against.** Precision is
  measured on swaps plus extras.
- **The review queue is ordered by expected swap risk** rather than plain
  uncertainty.
- **A model that converts swaps into misses (abstaining) is an
  improvement.**

**Calibrate on organization timelines.** Until labels grow, the main measure
of the labeling system is its consistency within each organization's
timeline, across several dimensions. `34-timeline-consistency.R` scores:
- **CEO:** coverage, continuity, blips, return spells, and the error
  signatures above (swap, miss, extra, transition);
- **board:** seat persistence; seats likely missed or spurious against a
  person's long-run role; board size stability;
- **titles:** for each title category (BOARD PRESIDENT / SECRETARY /
  TREASURER, CEO, CFO, COO, CHANCELLOR, LIBRARIAN ... every title with enough
  holders), how often the title stays the same and, when it does, how often
  the role stays the same;
- **CEO regime per organization:** zero / one (with transition years) /
  multiple, plus the sustained moves zero -> one, one -> zero,
  one -> multiple, multiple -> one, and unstable.

On the legacy (hand-labeled) organizations, the same scores are checked
against real accuracy. This tests whether consistency is a good proxy before
it is used as the yardstick.

## 15. Round-0 by panel, and model 0 (2026-12-13)

- **Round-0 labels whole timelines:** 200 organizations from the random
  stream, every year (1,560 filings), drawn by `36-label-round0.R`. A labeler
  reads one organization at a time across years. The labels may use the other
  years, as a careful human would. That makes them the truth both tracks
  (X and P) are scored against, not a P-track feature. Labelers do not see
  step 09's labels. Standard errors cluster by organization.
- **Model 0 = step 09, scored by `lab-eval-helpers.R`** (F-041). No CEO
  decision path reaches the 99% target, so the first modeling goal is to
  carve out 99%+ regions and prove them with labels.
