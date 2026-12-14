# Refinement lab framework: titleclassifier copy

*Copied 2026-12-13 from `npmatch/dev/REFINEMENT-LAB-FRAMEWORK.md`. The
titleclassifier-specific part is this header; everything after the divider is
the shared framework. Kept in `data-dev/` with the other plans (that folder is
already in `.Rbuildignore`).*

## Draft task registry for titleclassifier (verify before use)

Unverified sketch from the README and `data-dev/NEXT-PLAN.md`, to be checked
against the data in Prompt 0. One person-level feature table serves all tasks.

| Task | Group | Items | Choose | Abstain? |
|---|---|---|---|---|
| has-CEO | A filing | (the filing) | yes/no | no |
| pick-CEO | A filing | People in Part VII | 1, sometimes 2+ (co-CEOs, transitions) | yes (no CEO listed) |
| board | A filing | People in Part VII | any subset | yes |
| role | A person | Role labels (CEO, officer, board chair, ...) | exactly 1 | UNSURE |

**Labels:** the gold role sets (vocabulary in
`synthid/dev/GOLD-LABELING-GUIDE.md`; check where titleclassifier's own gold
files live) and the label disagreements listed in `NEXT-PLAN.md` section 1,
which should be settled before any model comparison (framework section 11).

**Features specific to this domain:**
- title tokens against role lexicons, with presence tri-states (CEO, PRESIDENT,
  EXECUTIVE DIRECTOR, INTERIM, FORMER, CO-, CHAIR, TREASURER, ...);
- the Part VII position checkboxes (trustee, officer, key employee, highest
  compensated, former);
- hours per week, reportable and related-organization compensation;
- competition within the filing: rank by compensation and hours, how many people
  carry CEO-like titles, the compensation gap to the next person;
- cross-year consistency (the same person's role last year, via synthid);
- filing context: 990 vs 990-EZ, org size, NTEE.

**The obvious slice to test first:** 990 vs 990-EZ. The README notes a separate
xgboost role model for 990-EZ (`R/09-role-model.R`), which is already a manual
"route" decision. Section 4's nested comparison (global vs. per-slice vs.
shrunk-toward-global) would say whether that split earns its keep, and whether
other slices (unpaid PRESIDENT, very small boards) need routes of their own.

## Canonical copy and reporting back (applies to every copy)

- **The canonical framework** is `npmatch/dev/REFINEMENT-LAB-FRAMEWORK.md`
  (sibling repository, `../npmatch`). The framework text below is a snapshot of
  it, copied on the date above. If the two differ, the npmatch copy wins: read
  it before starting a new experiment, and refresh this file from it.
- **Report every experiment back to the canonical note.** When an experiment
  run under this framework finishes (or is abandoned), add one row to the
  "Results from sibling projects" log (section 15) in
  `npmatch/dev/REFINEMENT-LAB-FRAMEWORK.md`, with:
  - date, project, task;
  - tier reached (1-4) and paradigms tried;
  - baseline vs. best result at the headline operating point;
  - the main problem-map finding (easy/hard split, dominant rules, failure shapes);
  - what generalized and what didn't (which prompts worked, which needed changes);
  - a pointer to this project's lab folder and report.
- **Framework changes also go back.** If a prompt, a stopping rule or a design
  choice had to change to work here, propose the change in the canonical note
  (section 15, "Proposed framework changes"), not only in this copy.
- **Writing into npmatch from another project's session:** only the canonical
  note is edited. No other npmatch files, no git commands in npmatch (other
  sessions may own its checkout); leave committing to the person.

---

*Below: snapshot of the canonical framework.*

# A lab framework for pick-from-candidates refinement problems

*Started 2026-12-13, generalizing the npmatch model lab (`data-dev/model-lab/`,
`dev/MODEL-FEATURES.md`). Written to be copied into sibling projects such as
titleclassifier / synthid and pfmatch. Part 1 is the method. Part 2 is the prompt
framework an LLM agent can follow to design and run one of these experiments
from scratch. Part 3 is a critical assessment, written after Parts 1–2, with a
slimmed, tiered version, a revised prompt architecture, and a proposed test of the
slim version against the genetic one. **Read Part 3 before using Part 2 as
written.***

---

# Part 1. The method

## 1. The problem shape

Many data-refinement tasks reduce to one shape:

> **A group, its candidate items, a label on each item, and a rule for how many items
> may be chosen.**

| Project | Group | Items | Choose | Abstain allowed? |
|---|---|---|---|---|
| npmatch | a SAM record | candidate EINs | at most one | yes ("not in BMF") |
| pfmatch | a 990-PF grant recipient | candidate EINs | at most one | yes |
| titleclassifier: has-CEO | a filing | (the filing itself) | yes/no | no |
| titleclassifier: pick CEO | a filing | people listed in Part VII | one or more | yes (no CEO listed) |
| titleclassifier: board | a filing | people listed | any subset | yes |
| synthid | a person-mention | candidate person IDs | at most one | yes (new person) |

Three properties decide the design:

- **Cardinality**: exactly 1, 0 or 1, or any subset. "0 or 1" needs a *none* option.
  "Any subset" is independent item decisions plus a group-level sanity check.
- **The decision has tiers**: accept, review, reject. The economics are set by the cost
  of a wrong accept, the cost of a review, and the cost of a miss. Write these down
  before modeling; they decide the operating point.
- **Competition matters.** An item's chance of being right depends on its rivals: a
  near-twin candidate, or two people both titled PRESIDENT. Features must describe
  the field, not just the item.

One feature table can serve several tasks on the same groups. Has-CEO, pick-CEO and
pick-board share every person-level feature. Each task is a row in a **task registry**:
label column, group key, cardinality, metric and costs. Each task may end up with a
different winning model, even a different paradigm.

## 2. Feature design: an expansive protocol

The aim is a large, systematic and *atomized* feature set. Each feature describes one
way the evidence agrees, disagrees or is missing. Models and rule-miners then decide
which ones matter. Feature families that recur in every project:

| Family | What it captures | npmatch example | titleclassifier example |
|---|---|---|---|
| **Item attributes** | Properties of the candidate alone | 501(c) subsection, revenue, ruling year | Hours per week, compensation, officer / director / key-employee checkboxes |
| **Comparison atoms** | Query vs candidate, one attribute at a time | House number equal / conflict / missing | Title tokens vs a role lexicon |
| **Presence tri-states** | Whether a marker is on both sides, neither, or only one | FOUNDATION in only the candidate name | "FORMER" in title; "CO-" prefix; "INTERIM" |
| **Graded similarity** | Continuous closeness | Jaro-Winkler, IDF-weighted token coverage | Fuzzy match of title to "chief executive officer" |
| **Rarity and frequency** | How informative a match is | How many EINs share the name; token IDF | How common the title string is across filings |
| **Provenance and quality** | Where the item's data came from | Legal vs DBA vs observed name; active vs inactive | Which schedule or part listed the person; amended return |
| **Structure and relations** | Clusters, hierarchies, roles | Group exemption, parent/chapter, co-tenants | The person's rank by compensation within the filing; list position |
| **Competition** | The field of rivals in the group | Count of exact-name EINs, score gap to the runner-up | Count of people with CEO-like titles; compensation gap to the next person |
| **Cross-source consistency** | Agreement with outside evidence | SAM URL domain vs org acronym | The same person was CEO in last year's filing |
| **Group context** | Properties of the group that may change which rules apply | Form type, state, data source | 990 vs 990-EZ, org size, NTEE |
| **Existing rule outputs** | The current system's own decisions, as inputs | Rule score, pass, veto flags | The current regex classifier's label |

**Encoding conventions** (from `dev/MODEL-FEATURES.md`):
- **Presence tri-states** take four levels: neither, both, query only, candidate
  only.
- **Agreement atoms** take five: equal, conflict, query missing, candidate missing,
  both missing. A conflict and a missing value are different evidence.
- Use `log1p` for counts.
- Fill missing values and add a `*_missing` flag.
- Record each feature's family, type and description in a dictionary.

### Context rules and veto rules

Domain knowledge enters as rules. Each rule is built **both** as a feature and as a
candidate action, and its reliability is *measured*, not assumed:

| Rule kind | Meaning | Action when it fires | Example |
|---|---|---|---|
| **Context (precondition)** | A condition that must hold for a pick to be valid | Not eligible without it | Same state for an exact-name pass; the person is on the filing being classified |
| **Hard veto** | Disqualifies the item | Remove from contention | Chapter 12 vs chapter 14; FIRST vs SECOND church |
| **Soft veto (demote)** | The item is plausible but needs a human | Cap at review | The candidate is a FOUNDATION and the query isn't |
| **Discount** | Weakens the item | Lower its score | A match made only on a DBA or alias |
| **Route (switch)** | A different rule set or model applies | Send the group to another pipeline | 990-EZ filings have no Part VII compensation table, so use a different CEO model |

Measure every rule's reliability on the labeled data: how often it fires, how often
it fires on the true item, and its precision. In npmatch, four vetoes had never been
wrong. Another (legal-form conflict) would have blocked 23 correct accepts, which is
the evidence for leaving it off by default. A rule that is right 100% of the time
stays hard. One that is right 95% of the time becomes soft or a feature.

### Leakage and label hygiene

- Never build a feature from the label, or from anything computed using the label.
- Competition features use candidate data only.
- **Labels that were confirmed from the old system's output echo that system.** Record
  how each label was made, and report results separately for independently labeled
  cases.
- **When a reliable rule "fails", check the label first.** In npmatch, 21 of the 37
  disputed picks turned out to be label errors.

## 3. The laboratory

### Phase 0: the foundation (one agent, run first)

The foundation agent builds the shared inputs every paradigm reads:

1. **Candidate table**: one row per (group, item). If the candidate set comes from a
   blocking step, keep a shortlist: every rule pick, plus top-k by the current score,
   plus loose matches. Report how many true items fall outside it.
2. **Feature dictionary** and the feature library (one function per family).
3. **Folds** split by *group*, stratified by sample type and outcome, with a fixed
   seed. A locked **final holdout** (about 15–20% of groups) that no agent sees until
   the end.
4. **Evaluator**: one function that takes out-of-fold scores (group, item, p) and
   computes group-level decisions and metrics:
   - operating points at matched precision, matched recall, and best utility;
   - a "demote only" mode, in which the model may only send the current system's
     accepts to review;
   - bootstrap confidence intervals resampled by group;
   - results appended to one `RESULTS.csv`.
5. **Baseline replay**: the current system's metrics on the same frame. The first
   row in `RESULTS.csv`, and a check that the evaluator agrees with existing reports.
6. **Rule reliability table** for every context and veto rule.

### Phase 1: paradigm agents (run in parallel)

Each agent owns one paradigm, reads only the shared inputs, writes only its own
folder, and produces the same five outputs:
1. run scripts;
2. out-of-fold predictions;
3. rows in `RESULTS.csv`;
4. `KEY-FEATURES.csv`, with features or rules in plain words;
5. a one-page report listing which of the baseline's errors it fixes and which new
   ones it creates.

| Paradigm | Use it for | What it tends to reveal |
|---|---|---|
| Penalized logit, plus family ablation | A linear baseline | Which feature families carry weight |
| Choice models (conditional logit with a "none" option), learning-to-rank | Groups with competition and an abstain option | Whether modeling rivals helps ambiguity |
| Gradient boosting, plus SHAP | An accuracy ceiling | Feature interactions, and how much depth matters |
| RuleFit, SIRUS | Compact weighted rules | Stable two- and three-condition rules |
| Residual trees, a logit per tree leaf, logic regression | Linear structure with exceptions | Where the linear model fails: candidate forks |
| Case-by-case rule mining | Ordered selection rules, failure patterns, disagreement | Demotion rules, and where rules disagree (ambiguity) |
| Fast-and-frugal trees, tallying | Small data, auditability | Whether simple beats fitted |
| Stacking of rule outputs, a label model over rules (Dawid–Skene) | Many weak rules, few labels | Each rule's accuracy, and how rules correlate |

### Phase 2: heterogeneity search (section 4) and cross-pollination (section 5)

### Phase 3: compile, referee, decide

A neutral **referee** agent (not one of the proposers) re-runs the best candidates
from their scripts. It checks the numbers against `RESULTS.csv`, scores them once on
the locked holdout, and writes the comparison. Agents report confidently, and their
mistakes look the same as their findings, so nothing is accepted on an agent's own
report.

## 4. Searching for heterogeneity: when a split beats one model

The question is whether splitting the data by an attribute S (990 vs 990-EZ, state,
data source, matched-via-DBA) and fitting each slice separately beats one global
model. Four tools, from cheapest to most principled:

1. **Error slicing.** Take the global model's out-of-fold errors. For each candidate
   attribute S (and pairs of them), compute the error rate per slice with confidence
   intervals. Rank slices by excess errors: the slice's error count minus what the
   overall rate predicts. This is cheap and finds where to look, but proves nothing.
2. **Instability tests** (model-based recursive partitioning, MOB). Fit the global
   logit. Each observation's score contribution, the gradient of the log-likelihood,
   should be unrelated to S if the coefficients are the same in every slice. A
   fluctuation or chi-square test of the score contributions against S is a formal
   test of "the coefficients differ by S". Choose the S with the strongest
   instability and split; recurse with a minimum slice size. This can be written by
   hand from a `glm` fit.
3. **Nested comparison per candidate split S**, all under group-split CV:
   - (a) one global model;
   - (b) global plus S × feature interactions (penalized);
   - (c) a separate model per slice;
   - (d) separate models *shrunk toward the global one*. This is partial pooling:
     fit the global model, then a slice model on the residual or with an offset and a
     strong penalty.

   Adopt the split only if (c) or (d) beats (a) by more than the bootstrap
   confidence interval, on both the random sample and the locked holdout. Small
   slices almost always prefer (d).
4. **Learned slices** (mixture of experts, latent classes), for when the splitting
   attribute isn't known. These are expensive and hard to explain, so use them only
   after 1–3 have failed and a gap remains.

**Guards:**
- Many candidate S means many tests. Correct for it (Holm, or a holdout used once).
- Require a minimum slice size (around 100 groups, and enough positives).
- Remember that a split also *routes*: every new record must be assigned to a slice
  at run time, from data available then.

A split is also the natural "route" veto: a slice where the general rules fail gets
its own pipeline. In the genome of section 5, it is a *fork gene*.

## 5. Cross-pollination: a genome of rules

### Representation

Holland's own design for this was the **learning classifier system**: a population of
condition → action rules, with a genetic algorithm discovering new rules and accuracy
deciding which ones survive (Holland 1986; Wilson's XCS, 1995). There are two
classic ways to organize it:

- **Michigan style**: each individual is one rule, and the population together is the
  solution.
- **Pittsburgh style**: each individual is a complete rule set.

For refinement problems the Pittsburgh style fits better, because the deliverable is
a complete, auditable decision procedure.

A **genome** is an ordered list of typed genes:

| Gene | Form | Compiles to |
|---|---|---|
| `rule` | Conditions (1–3 literals) → action (pick, accept, demote, veto, discount) | A binary feature: the product of its literals |
| `fork` | A slice predicate → a sub-genome for that slice | An indicator multiplied into every gene below it |
| `model` | A paradigm + feature subset + hyperparameters, scoped to a slice or tier | Its out-of-fold score as a feature |
| `threshold` | Accept and review cut points, margin | The decision layer |
| `order` | Precedence among rules | A decision list: rule k decides when b_k · Π_{j<k}(1 − b_j) = 1 |

The common currency is **the binary rule**. Every gene compiles to 0/1 indicators and
their products. So:
- a gene found by the rule miner can enter a logit or boosting model as a feature;
- a strong logit coefficient or a SHAP interaction can be turned back into a rule
  gene;
- a fork found by the heterogeneity scout becomes an interaction term in every
  other paradigm.

A tree is a sum of products of binary rules. A decision list is the same thing with
precedence built in. That is why translation between paradigms loses nothing
(`dev/MODEL-FEATURES.md`, "Can a tree be written as a linear combination of binary
rules?").

Example of a serialized genome (JSON):

```json
{"id": "g-0137", "parent": ["g-0102", "g-0119"], "task": "pick_match",
 "genes": [
  {"type": "rule",  "if": ["veto_number=1"], "then": "veto"},
  {"type": "rule",  "if": ["var_class in (dba,observed)", "q_other_legal_exact=1"], "then": "demote"},
  {"type": "fork",  "if": ["pass=token-state"], "genome": [
      {"type": "rule", "if": ["cmp_name<0.90", "stnum_state!=equal"], "then": "demote"},
      {"type": "model", "paradigm": "glmnet", "features": "family:A,G,J", "scope": "accept"}]},
  {"type": "threshold", "accept": 0.78, "review": 0.65, "margin": 0.05}],
 "fitness": {"precision": 0.992, "recall_auto": 0.857, "literals": 9, "fold_sd": 0.004}}
```

### Variation: mutations come from agents, not chance

| Operator | Proposed by | Example |
|---|---|---|
| Add a rule | The rule miner (failure patterns), RuleFit, logic regression | The alias-outranks-legal demotion |
| Remove a rule | Ablation by the logit agent; a veto with poor measured reliability | Drop the legal-form veto |
| Tighten or loosen a literal | The boosting agent's SHAP thresholds | Name sim 0.90 → 0.92 |
| Add a fork | The heterogeneity scout; residual-tree splits | Split 990 from 990-EZ |
| Swap the model in a slice | Paradigm agents competing within one slice | FFT inside the fork, boosting outside |
| Reorder | The case-by-case miner's set cover | Exact legal before exact alias |
| Crossover | The referee: swap whole forks or rule blocks between two good genomes | — |

Each paradigm agent acts as a **directed mutation operator**. It looks at the current
elite genomes' errors through its own lens and proposes a small diff. A neutral
evaluator scores every proposal under identical folds.

### Selection

- **Fitness has several objectives:**
  - precision at a fixed recall (or a utility: correct accepts − c_FP × wrong
    accepts − c_R × reviews);
  - complexity: total literals, an MDL-style penalty;
  - stability: the spread across folds.
- **Keep a Pareto front, not a single winner.** NSGA-II-style non-dominated sorting.
- **The danger is overfitting the folds.** Every evaluation is a peek at the
  validation data, and a genetic search makes thousands. Countermeasures:
  - re-draw the fold assignment every few generations;
  - score only on inner folds;
  - touch the locked holdout once, at the end;
  - cap the number of generations;
  - keep elites small and simple.

### Is a genetic search the right aggregator?

**For structure, partly.** It is a natural way to merge proposals from different
paradigms into one auditable procedure, and to explore forks. But it uses data
inefficiently, and with a thousand labeled groups it will overfit unless guarded.

In practice, a **(μ + λ) evolution strategy with agent-proposed mutations and greedy
acceptance** gets most of the benefit: keep the top μ genomes, apply λ proposed
diffs, keep a diff only if it improves the Pareto front beyond its confidence
interval. Full crossover adds little until there are several distinct good forks to
recombine.

**For combining predictions,** stacking or Bayesian model averaging of the
out-of-fold scores is simpler and better calibrated. Use the genome for the *decision
procedure* you ship, and stacking to measure how much accuracy the simple genome
leaves on the table.

## 6. How much labeled data, and how to grow it

### Minimum data

- **To certify precision.** With zero errors in n accepts, the 95% upper bound on the
  error rate is about 3/n (the "rule of three"). Certifying 99% precision with no
  errors needs about 300 auto-accepts in the labeled set; 99.5% needs about 600.
  With errors present, use a Beta posterior (Beta(errors + 1, correct + 1)) and read
  off its upper quantile.
- **To trust one rule.** The same arithmetic per rule. A rule needs about 150
  successes and no failures before its precision is credibly above 98%. This is why
  rule mining needs a minimum support.
- **To know when more data stops helping.** Fit a learning curve. Train on 10%,
  20%, … of the groups (split by group, several repeats), plot out-of-fold error
  against n, and fit an inverse power law, err(n) ≈ a + b·n^(−c). The asymptote a is
  the error data can't fix (feature or label limits). The slope at the current n is
  the marginal value of more labels.

### Growing the labels iteratively (stratified, adaptive)

Your proposal works, as long as each case's chance of being labeled is recorded.
Without that record the pooled set is biased and its metrics are wrong.

1. **Round 0.** Label a small simple random sample of groups (about 200). Fit the
   simplest rules: exact or near-certain picks. They will resolve most groups at
   near-perfect precision.
2. **Stratify.** Partition the unlabeled population by which rule resolves each group,
   plus an "unresolved" stratum. Each stratum is a sampling frame.
3. **Round k.** Allocate the labeling budget across strata:
   - *easy strata*: only enough to keep certifying the rule's precision (the 3/n
     logic);
   - *hard strata*: most of the budget;
   - within a stratum, sample by uncertainty or committee disagreement (which
     paradigms disagree on the pick).

   Record every labeled group's **inclusion probability**. Neyman allocation
   (proportional to stratum size × the standard deviation of the error) is the
   principled split.
4. **Refit, re-stratify, repeat.** As rules improve, the unresolved stratum shrinks
   and the hard cases change. Each round adds a different set of hard cases.
5. **Pooling.** Pool all rounds, and pooled runs from different seeds, weighting each
   labeled group by 1 / inclusion probability (Horvitz–Thompson) whenever estimating
   *population* metrics. Training can use the unweighted pool, since oversampling the
   hard cases is the point. Evaluation must be weighted.
6. **Always keep a pure random stream** (about 10% of each round's budget), never
   chosen by any model. It is the unbiased check that the weighting is right and that
   the rules haven't drifted.

The over-fitting you expect is real in each round's *rules*, and harmless in the
*data*, if inclusion probabilities are kept. Repeating with pooling is a good way to
grow a labeled set that is deep on hard cases and still able to estimate population
precision.

This is stratified active learning with design-based estimation. The machinery in
active learning, query-by-committee, and survey sampling all applies directly.

## 7. Is a swarm feasible?

**Yes**, with the structure above. The parts that made the npmatch lab work, and the
failure modes to design against:

- **One contract, one evaluator, fixed folds.** Without them, agents report numbers
  that can't be compared.
- **Verified facts in the brief.** Give agents the exact paths, column names, data
  quirks and environment pitfalls. Each one they must rediscover costs time and
  invites errors.
- **One owner per folder, nothing shared but read-only inputs and an append-only
  results file.** Agents that share a checkout must not run git or switch branches.
- **A referee who re-runs.** Agents' mistakes read like findings.
- **A compute budget.** Cap threads per agent. Seven agents with 2 threads each fit
  on a 16-core machine alongside other jobs.
- **The bottleneck is labels, not agents.** A swarm searches a model space thoroughly,
  but it cannot add information the labels don't contain. Expect the largest gains
  from label fixes and new features, then from paradigm choice.

## 8. Stopping rules

Stop a search, a round, or the whole project when any of these hold:

1. **No detectable gain.** The best Pareto improvement over the last k generations
   (k ≈ 3–5) is smaller than the bootstrap confidence-interval half-width of the
   headline metric. Continuing can only chase noise.
2. **The validation–holdout gap is growing.** Inner-fold fitness keeps rising while a
   re-drawn validation split stays flat: the search is fitting the folds.
3. **The residual errors are labels.** Review the remaining errors by hand. If more
   than half are label errors or genuinely ambiguous, fix labels and stop modeling.
4. **The residual errors need information the features lack.** If they share a
   reason no feature encodes, go back to feature design, not to more search.
5. **The learning curve is flat.** The fitted slope says another 500 labels would cut
   errors by less than one per 10,000 records.
6. **The economics.** Expected errors avoided per year × cost per error, minus review
   and maintenance cost, is below the cost of another round (compute plus labeling
   plus the complexity of shipping the result).

The order matters. Rules 3 and 4 usually fire before 1, and they say *what to do
instead* of searching.

---

# Part 2. A prompt framework for running one of these experiments

The prompts are templates. Text in `{{braces}}` is filled per project. Each prompt
names its inputs, its outputs, and the contract it must honor. Run them in order;
prompts 4–6 repeat by round.

## Prompt 0: problem card (you and the main agent, together)

```
Fill in this problem card for {{project}}. Ask the user only for what the code and
data can't answer.

- Task(s): for each, give the group key, the item key, the label column,
  cardinality (exactly-1 | 0-or-1 | subset), and whether "none" is a valid answer.
- Costs: the cost of a wrong accept, the cost of a review, the cost of a miss.
  Capacity: how many reviews per 1,000 groups are acceptable.
- Current system: where its decisions and scores live, and how to replay it.
- Labels: the file; how each label was made (independent, or confirmed from the
  system's output); the sample design (random vs hard-case oversample).
- Data sources: each table or file with its key, row count, and the columns that
  could describe a group, an item, or a group–item pair.
- Known slices: attributes that may change which rules apply (form type, source,
  era, region).
- Deployment constraints: interpretability, run time, which inputs exist at run
  time.
Write it as LAB-PLAN.md section 0. Verify every path and column you write by
reading the data; mark anything unverified.
```

## Prompt 1: feature design

```
You are designing the feature set for {{task registry}} on {{data sources}}.
Read the problem card and the domain notes {{paths}}. Produce FEATURES-DESIGN.md
and features.csv (feature, family, type, encoding, description, source, tasks).

1. Inventory: for every source column, decide whether it is an item attribute, a
   comparison input, a group-context attribute, or unusable at run time.
2. Generate features family by family (item attributes, comparison atoms,
   presence tri-states, graded similarity, rarity/frequency, provenance/quality,
   structure/relations, competition within group, cross-source consistency,
   group context, existing rule outputs). For each family list what you built
   and what you rejected, with the reason.
3. Encoding: tri-states (neither/both/x_only/y_only) for markers; agreement atoms
   (equal/conflict/x_missing/y_missing/both_missing) for comparable fields; log1p
   counts; fill missing values and add flags. Competition features are computed
   within each group from candidate data only.
4. Domain rules: write every context, veto, demote, discount and route rule you
   can justify, from the code, the docs, or error cases. Each rule becomes a binary
   feature AND an entry in RULES.csv (id, kind, condition, intended action,
   rationale). Don't decide severity yet; the foundation measures reliability.
5. Leakage audit: list every feature that could encode the label or the old
   system's decision, and how you prevented it.
Prefer many small, interpretable features over a few clever ones.
```

## Prompt 2: foundation builder (one agent; must finish before any paradigm agent)

```
Build the shared foundation in {{lab}}/00-foundation/ per LAB-PLAN.md:
candidate table (shortlist rule: {{rule}}), feature library (one function per
family), features.csv, folds.csv (K=5, split by group, stratified by
sample_type x outcome, seed {{seed}}), a locked holdout list (never read by
paradigm agents), eval.R (group-level decisions, accept/review/reject; operating
points matched_precision, matched_recall, best_utility; free and demote_only
modes; bootstrap CI by group; append to RESULTS.csv), the baseline replay, and
RULE-RELIABILITY.csv (fires, fires on the true item, precision, the groups where
it hit the truth).
Acceptance tests: the baseline replay reproduces {{reference metrics}}, or the
difference is explained; the number of true items outside the shortlist is
reported; no feature is NA; memory and run time are recorded.
Report under 400 words.
```

## Prompt 3: paradigm agent (one per paradigm; parameterized)

```
You are the {{paradigm}} agent in a model lab for {{project}}. Read LAB-PLAN.md,
00-foundation/README.md and FEATURES-DESIGN.md. Ground rules: write only in
{{lab}}/{{id}}/; never read the locked holdout; installed packages only; at most
{{threads}} threads; every number out of fold, with all tuning inside the training
folds; the random sample is the headline.
Task(s): {{task ids}}. Methods: {{paradigm-specific method list, variants, and
what to report, e.g. "RuleFit: 200-500 depth-2-3 trees on group bootstraps, lasso
over rules plus linear terms; report rules in plain English"}}.
Outputs: run.R, oof_predictions.csv, RESULTS.csv rows (via eval.R),
KEY-FEATURES.csv (feature|rule|split, weight, direction, support, precision,
plain-English description), REPORT.md (the best variant against the baseline;
the top 10 items; the baseline errors fixed and broken, by group id; what could
combine with others; an honest verdict).
Then propose up to 5 GENOME DIFFS (Prompt 5 format) that would move your best
insight into the shared genome.
Reply under 300 words.
```

## Prompt 4: heterogeneity scout

```
Search for slices where a different model or rule set would do better.
Inputs: oof predictions of the best global models, folds, the candidate split
attributes {{list}} (plus any from residual-tree splits).
1. Error slicing: excess errors per slice, with CIs.
2. Instability tests: score contributions of the global logit vs each attribute.
3. For the top 3 attributes: compare global, global x interactions, per-slice,
   and per-slice shrunk toward global, under group CV. Holm-correct across
   attributes. Minimum slice size {{n}}.
Output FORKS.csv (attribute, slices, gain, CI, recommended form) and fork genome
diffs. A fork is recommended only if its gain CI excludes 0.
```

## Prompt 5: mutation proposal format (all agents)

```
A genome diff is JSON:
{"op": "add_rule|remove_rule|edit_literal|add_fork|swap_model|reorder|crossover",
 "target": "<gene path, e.g. genes[3] or fork:pass=token-state>",
 "gene": {...new or edited gene...},
 "rationale": "<which errors it addresses, by group id>",
 "evidence": "<your oof numbers for this change in isolation>",
 "expected_effect": {"wrong_accepts": -k, "correct_accepts": -j, "reviews": +r}}
Propose only changes grounded in your paradigm's evidence. Never propose a change
you evaluated on the locked holdout.
```

## Prompt 6: referee / evolution step (neutral agent, each round)

```
You are the referee. You did not write any proposal. For round {{r}}:
1. Re-run the elite genomes and every proposed diff with the shared evaluator
   on inner folds. If {{r}} mod 3 == 0, re-draw the fold assignment first.
2. Keep a diff only if it improves the Pareto front (precision at fixed recall,
   literal count, fold stability) beyond the bootstrap CI half-width.
3. Keep at most {{mu}} elites. Record GENERATIONS.csv (round, genome id, parent,
   diff, fitness, accepted?).
4. Check the stopping rules (section 8). Report which fired and what to do
   instead (fix labels, add features, stop).
Never touch the locked holdout, except in the final round, once, for the elite
front.
```

## Prompt 7: label-growth planner (between rounds)

```
Plan the next labeling round of {{budget}} groups.
Strata: each group's resolving rule in the current elite genome, plus
"unresolved". For each stratum: size, current precision estimate with a Beta
posterior, and the labels needed to certify it at {{target}}.
Allocation: certification minimums for the easy strata, Neyman allocation of the
rest, and {{10%}} of the budget as a pure random stream. Within strata, sample
by committee disagreement across paradigms.
Output SAMPLE-ROUND-{{k}}.csv (group id, stratum, inclusion probability, reason)
and update INCLUSION-PROBS.csv. Every evaluation after this round must weight by
1 / inclusion probability.
```

## Prompt 8: compile and decide

```
Compile the lab: one comparison table (baseline, each paradigm's best, the elite
genomes, the stack); the Pareto chart; for the recommended genome, its rules in
plain English, the errors it still makes and why, its locked-holdout score, and
the cost of shipping it (code changes, new inputs, retraining needs). Recommend
one of: ship as rules, ship as model, ship as rules + demote-only model, or stop
and fix labels/features. Report the stopping rule that applies.
```

## Can a generic framework carry enough detail?

For the *structure*, yes. The prompts above fix the contract, the outputs, the
evaluation and the search discipline, and those are what keep a swarm honest. What
no generic prompt supplies is **domain truth**: which columns exist, what a CEO title
looks like in 990-EZ, which labels came from the old system. That has to enter
through the problem card (Prompt 0) and the verified-facts sections of each brief.

The npmatch lab confirmed both halves:
- Agents given exact paths, schemas and environment quirks worked without detours.
- The findings that mattered most came from looking at individual errors, not from
  the search: label errors, alias records, the dedup side effect. Every round should
  therefore end with a person (or the main agent) reading the residual errors.

---

# Part 3. Assessment, a tiered version, and a test of slim vs genetic

*Added 2026-12-13 after a critical review of Parts 1–2.*

## 9. Assessment

### Prior art: most pieces already exist

| Piece of this framework | Existing work |
|---|---|
| Try many classifiers, ensemble the best | AutoML: AutoGluon, auto-sklearn, H2O |
| Genetic search over pipelines | TPOT (genetic programming over scikit-learn pipelines) |
| Evolved match functions for record linkage | Genetic programming for deduplication (de Carvalho et al., 2006–2012) |
| Evolving rule sets (Holland) | Learning classifier systems: XCS, GAssist, BioHEL |
| LLM-proposed mutations in an evolutionary loop | Evolution through Large Models (2022), FunSearch (2023), AlphaEvolve (2025) |
| Agents searching over ML solutions | AIDE, MLE-bench agents |
| Active learning for entity resolution | ALIAS, dedupe.io |
| Unbiased metrics from adaptively chosen labels | OASIS (Marchant & Rubinstein, 2017) |
| Many noisy rules, few labels | Snorkel, Dawid–Skene label models |
| Finding slices where coefficients differ | Model-based recursive partitioning (`partykit::mob`) |
| Region-conditional confidence guarantees | Mondrian conformal prediction |
| Finding slices where a model underperforms | Slice discovery: SliceFinder, Domino |

### What is distinctive

1. **One problem shape for refinement tasks:** a group, candidate items, a choice
   cap, and an abstain option. Linkage, CEO picking and board picking are all the
   same problem.
2. **The binary rule as a common currency,** so findings move between paradigms in
   both directions.
3. **The target is an auditable decision procedure** with veto, demote and route
   actions plus a demote-only safety mode, not raw accuracy.
4. **Label growth and stopping rules are built in,** and the stopping rules send you
   to labels or features rather than more search.
5. **The deliverable includes an explanation of the problem space** (section 12),
   not only a model.

The combination is new. The parts are not.

### Does the genetic layer add value over "test a dozen classifiers" or an ensemble?

- **On accuracy, probably not.** A stacked ensemble of boosting plus a penalized logit
  should match or beat an evolved rule set. With about a thousand labeled groups, a
  genetic search makes thousands of evaluations on the same folds and will overfit
  them.
- **It helps only when the deliverable is constrained:** it must ship as readable
  rules, run without a model, be audited by a reviewer, or route slices to different
  procedures. An ensemble can't represent that space.
- **Even then, distillation is a strong simpler competitor.** Fit the best ensemble,
  score a large *unlabeled* pool with it, and fit a compact rule list that imitates it
  on that pool. That sidesteps the small-labeled-data problem.
- **The cross-paradigm diversity is smaller than it looks.** All agents read the same
  features and labels. In the npmatch lab, the frugal-heuristics agent's best tree
  mostly re-expressed the existing rule score. The findings that mattered most came
  from reading errors (21 label mistakes, alias records, a dedup side effect), and
  three hand-written rules cut wrong auto-accepts from 16 to 4 before any model ran.

### Weaknesses of Part 2 as written

- **Heavy.** Nine prompts and a swarm, even for problems with a handful of residual
  errors.
- **Untested.** Prompts 4–7 have not been run.
- **The genome needs an executor that doesn't exist** (section 10).
- **It can optimize a metric that label noise already dominates** (section 11).
- **Token cost** scales with agents × rounds.

## 10. The executor problem

A genome is useless unless something runs it identically in the lab and in
production. Options, from least to most infrastructure:

1. **Don't ship the genome; compile it to code.** The genome stays a lab artifact.
   The winning genome is translated, by an agent and then a person, into ordinary
   package code: veto functions, a demotion step, a config threshold. That is what
   the npmatch targeted rules already are. A round-trip test then checks that the
   package code reproduces the lab's out-of-fold decisions exactly on the labeled
   set. No interpreter needs maintaining. **Recommended default.**
2. **A tiny rules-as-data interpreter** if rules change often or differ per client.
   - Restrict the language to literals `feature op value` (op ∈ `==, !=, <, <=, >,
     >=, in`), joined by AND, with ordered actions (veto, demote, discount, accept,
     route) and forks as a condition plus a nested rule list.
   - Store rule sets as YAML or CSV, with one evaluator function of about 200 lines
     over the feature table, e.g. `apply_rules(features, ruleset) → actions`.
   - Model genes reference saved model objects by id, and the interpreter calls
     `predict()`.
   - The interpreter validates every feature name against the feature dictionary,
     and refuses a rule set that names a feature the run-time library doesn't
     compute.
   - Golden tests: each saved genome ships with its expected decisions on a fixed
     fixture.
3. **Reuse an existing format.** PMML and ONNX represent trees and rule sets, but
   are heavy for this purpose. The `tidypredict` / `orbital` route (compile models to
   SQL or R expressions) suits linear and tree genes.

The key constraint for any option: **the features must come from one library** used
by both the lab and the package, or the executor will silently disagree with the
lab. In npmatch that means lab features the package will use move into `R/` before
any rule that uses them ships.

## 11. The label-noise problem

When residual errors are a few dozen, a handful of wrong labels decide which model
"wins". In npmatch, 21 of 37 disputed picks were label errors. Safeguards:

1. **Measure the noise floor.** Double-label a random sample (about 100–200 groups)
   independently. The disagreement rate is the floor. A claimed improvement smaller
   than the number of errors the floor implies is not evidence.
2. **Confident disagreement goes to adjudication before it counts.** When most
   paradigms confidently pick an item other than the labeled one (confident
   learning, as in cleanlab), the case goes to a label-audit queue. It counts as
   neither a fix nor an error until a person decides.
3. **Report on clean subsets.** Every metric is computed on all labels, on
   independently made labels only, and on adjudicated labels only. A model that wins
   only on labels made from the old system's output is echoing that system.
4. **Check that the ranking holds.** Flip the suspected labels and recompute. If the
   ranking of the top models changes, the comparison is undecided.
5. **Count fixes in inspected units.** Every error a new model claims to fix, and
   every new error it creates, is listed by id and spot-checked, as the npmatch lab
   briefs required.
6. **Budget labels, not just compute.** Each round reserves part of the labeling
   budget for adjudication; that is often the best use of a label.

## 12. The main deliverable is a map of the problem

For most users the most valuable output is not the model. It is an understanding of
the problem's shape, which is also the goal of fast-and-frugal models. Moderately
hard problems usually decompose into easy cases, where a simple rule is almost always
right, and hard cases, which fail in a few recognizable ways. The lab should say this
plainly.

A **problem map** has seven parts:

1. **Routing in plain words.** The few attributes that sort cases into easy and hard,
   with shares. Method: a depth-2–3 tree fitted on "is the out-of-fold decision
   correct", or on "do the paradigms agree", plus the coverage-ordered rule list
   from the rule miner. Each leaf is a region.
   - Example: "Exact legal name, one EIN in the state: 68% of queries, 99.9%
     precision."
   - Example: "Matched only through an alias or observed name: 6% of queries, where
     most errors live."
2. **Which rules dominate where.** For each region: the rule that decides most cases,
   its support and precision, and whether the models agree with it.
3. **The shapes of failure.** The hard-region errors grouped into named archetypes
   (alias outranks legal name, numbered chapters, inactive twin, parent vs
   affiliate, label error), each with counts, two or three example cases, and the
   feature or rule that addresses it, or "nothing we have encodes this".
4. **Confidence by context, not overall fit.** Precision and recall per region with
   Beta intervals, calibration within each region, and the region's review load.
   Mondrian conformal prediction can give region-conditional error guarantees. The
   output is a lookup table: "a YES in region R is wrong about 1 time in N".
5. **Where the paradigms disagree.** Regions where models and rules split. These are
   the true ambiguity zones and the best places to spend labels.
6. **What is missing.** Errors that no feature explains, translated into data
   requests ("we'd need the parent EIN for group exemptions").
7. **Label debt.** Suspected label errors per region and the adjudication queue.

Other useful ways to package what the lab learned:
- **A case atlas.** Two or three prototype cases per region and failure archetype,
  like case law, for reviewers and new team members.
- **A reviewer checklist** derived from the failure shapes: what to look at first
  when a case lands in review.
- **A confidence table shipped with the package,** so each output row carries its
  region and that region's measured error rate.
- **Counterfactuals per archetype:** what would have to be different for the
  decision to flip ("if the candidate were the legal name rather than an alias, it
  would be accepted").
- **A drift watch list:** the region shares to monitor in production. If the hard
  regions grow, the accuracy estimate is stale.
- **A learning log:** one paragraph per round on what changed in the map and why.

## 13. A tiered version and a revised prompt architecture

Use the lightest tier that answers the question. Move up only when the stopping rules
(section 8) say the current tier stalled for a reason more search can fix.

| Tier | When | Steps | Prompts |
|---|---|---|---|
| **1. Always** | Every project | Problem card, features, foundation, baseline replay, label audit, first problem map from the baseline's errors | P0, P1, P2, PL, P9 |
| **2. Usually** | When the baseline has errors worth reducing | Three paradigms (penalized logit, boosting with SHAP, case-by-case rule miner), a stacked ensemble as ceiling, a cheap heterogeneity scout, a refreshed map | P3 ×3, P4-lite, P9, P8 |
| **3. When rules must ship** | The deliverable must be rules or a demote-only layer | Distill the ensemble into a rule list using unlabeled data; compile to package code with a round-trip test | P10, P8 |
| **4. Rarely** | Large labeled set, structured deliverable, tiers 1–3 stalled | Evolutionary loop with agent-proposed mutations | P5, P6, P8 |

Label growth (P7) applies at any tier, whenever the map shows a region with too few
labels to certify.

### Changes to Part 2

- **New PL (label audit), runs every round:**

  ```
  Build the label-audit queue: cases where the labeled item disagrees with a
  confident consensus of the paradigms (or the baseline's most reliable rules),
  plus a random double-label sample for the noise floor. For each case, write the
  evidence for each option and a proposed verdict with confidence. Never edit the
  label file; output LABEL-AUDIT.csv for a person to decide. Report the noise
  floor and the number of metric-changing cases.
  ```

- **New P9 (problem map), runs after every round, not only at the end:**

  ```
  Synthesize what the lab has learned about the SHAPE of the problem, for a
  person who will run or review this process. Inputs: RESULTS.csv, every
  paradigm's KEY-FEATURES.csv and REPORT.md, oof predictions, FORKS.csv,
  LABEL-AUDIT.csv, the rule reliability table.
  1. Fit a depth-2-3 tree on "is the out-of-fold decision correct" (and one on
     "do the paradigms agree"). Name each leaf as a region in plain words, with
     its share of cases.
  2. Per region: the dominant rule, its support and precision with Beta
     intervals, calibration, review load, and whether paradigms agree.
  3. Group the errors in the hard regions into named failure archetypes, with
     counts, 2-3 example ids, and what addresses each (a feature, a rule, more
     labels, or "missing information: ...").
  4. List the disagreement zones, the suspected label errors, and the data that
     would fix unexplained errors.
  5. Write PROBLEM-MAP.md (under two pages, plain words, no jargon without a
     gloss), CONFIDENCE-TABLE.csv (region, rule, n, precision, CI), and
     CASE-ATLAS.csv (region or archetype, example ids, one-line explanation).
  Say what changed since the last map, and which claims rest on fewer than 30
  cases.
  ```

- **New P10 (distill to rules):**

  ```
  Fit the best ensemble on all labeled groups. Score {{unlabeled pool}} with it.
  Fit a compact rule list (depth-limited tree, RuleFit with a strong penalty, or
  the rule miner's set cover) that imitates the ensemble on the pool, at
  {{max literals}}. Evaluate the rule list out of fold on the labeled data,
  against the ensemble and the baseline. Output the rule list in plain English
  and as a rules-as-data file, and a round-trip test fixture.
  ```

- **P4 (heterogeneity scout) gets a lite mode for tier 2:** error slicing and the
  instability test only, without per-slice refits.
- **P3 asks each paradigm for its view of the map:** which regions it handles well
  and badly, so P9 can combine them.
- **P6 (referee) adds the label-noise checks** of section 11 before accepting any
  diff.
- **P8 (compile) reads PROBLEM-MAP.md first** and leads with it.

## 14. Proposal: test the slim version against the genetic version

**The question.** At equal budget, does a genetic loop with agent-proposed mutations
(tier 4) beat the slim pipeline (tiers 1–3) on the shipped decision procedure, and is
any gain worth its cost?

**Problems.** At least two, so the answer isn't one dataset's quirk:
- npmatch on matchdb (about 1,500 labeled queries);
- one titleclassifier task (has-CEO or pick-CEO).

**Arms**, all starting from the same tier-1 foundation:

| Arm | What it is | Why it is there |
|---|---|---|
| A. Baseline | The current system | Reference |
| B. Slim | Tiers 2–3: three paradigms, stack, distilled rule list | The proposal |
| C. Genetic, agent-directed | Tier 4 seeded from B's outputs | The idea under test |
| D. Genetic, random mutations | The same loop, mutations drawn at random from the rule pool | Tests whether agents add value as mutation operators |
| E. Ensemble ceiling | The stack, unconstrained | The accuracy ceiling for any rule list |

**Controls.**
- **Equal budgets:** the same token budget, wall-clock cap and number of evaluator
  calls for B, C and D. Record actual spend.
- **A locked holdout** of about 20% of groups, scored once per arm at the end.
- **Three fold seeds.** C and D re-draw folds every three generations.
- **A learning-curve slice.** Run B and C at 25%, 50% and 100% of the labeled
  training set. This shows whether the genetic arm overfits most when data is small.
- **Label audit first.** Both arms use the same adjudicated labels, and results are
  also reported on independent labels only.

**Measures.**
- **Accuracy:** holdout wrong accepts and precision at matched recall, and recall at
  matched precision, with bootstrap intervals by group.
- **Overfitting:** the gap between inner-fold and holdout fitness.
- **Complexity:** literal count and the number of forks.
- **Stability:** rule recurrence across the three seeds.
- **Cost:** tokens, wall time, human review hours.
- **Shipping cost:** lines of package code after compiling to code (section 10).
- **Explanatory value:** a blinded reviewer reads each arm's problem map and predicts,
  for 40 held-out cases, which will be errors or go to review. Score the prediction
  accuracy. This measures whether the arm's explanation is true, not just
  persuasive.

**Decision rule, fixed before running.** Adopt the genetic loop only if, on the
holdout:
- C beats B by more than the bootstrap interval at equal budget; **or**
- C matches B with at least 30% fewer literals and no larger overfitting gap;

**and** C beats D, meaning agent direction matters. Otherwise keep the slim version,
and record what C found that B missed (if anything) as new mutations for B's
paradigms to propose.

**What to expect.** B within noise of C on accuracy at a fraction of the cost; C
possibly more compact; D clearly worse than C. If so, the genetic loop is a
compression tool for rule-set deliverables, not a search for accuracy.
