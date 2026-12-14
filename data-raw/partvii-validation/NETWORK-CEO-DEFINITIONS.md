# Proposal: CEO definitions for organizations in networks (2026-12-14)

Status: **proposal, for a labeling decision.** The evidence is in FINDINGS
F-046, F-050, F-054 and F-055.

## The problem

Step 09, and the labels, have one chief-executive role per filing: the
person who runs the filing entity. In a network the roster mixes three kinds
of executives:

- the filer's own head;
- the parent or system head;
- the heads of subsidiaries, sites or markets.

Each case below is labeled one way and is easy to read the other way.

| Case | Example | Label today | Step 09 today |
|---|---|---|---|
| System CEO on a subsidiary's filing | "BOARD MEMBER/CEO CHI HEALTH" on a local hospital | CEO if no local head is listed, else DUAL or board | often named CEO (swap) |
| Subsidiary heads on a parent's filing | "SVP - CEO OF NORTH", "MARKET PRESIDENT" | OFFICER | named co-CEO (extra) |
| Program or site directors in one entity | several "EXECUTIVE DIRECTOR" lines | one CEO, others MANAGER | co-CEO (extra) |
| Parent filing whose CEO is paid by the system | own pay $0, related pay $1.8M | CEO | missed when another person is top on own pay |

Network filings are 101 of 360 lab organizations and 1,138 of 3,737
filings. They hold most of the swaps and extras: the parent stratum alone
loses 107 per 100 filings, against 30 for filings with no Schedule R.

## Proposed definitions

Keep one **filer CEO** per filing, `role.final = "CEO"`, as today. Add a
network tag, `role.network`, for the other executives, so they are named
rather than counted as errors.

1. **Filer CEO** (`role.final = CEO`): the person who runs this filing
   entity.
   - The top executive title held for this entity, with no qualifier naming
     another entity, site or market, or with a qualifier naming the filer.
   - In a parent's filing, the parent's own chief executive, whoever pays
     them; pay from related organizations counts.
   - If no local head is listed, the system CEO is the filer CEO (the
     2026-12-14 rule stays).
2. **System CEO** (`role.network = "system"`): the chief executive of a
   parent or apex organization, listed on a subsidiary's or sibling's
   filing. Signals:
   - the title names the parent (a Schedule R related organization);
   - pay comes mostly from related organizations;
   - few hours at the filer;
   - networked990's `apex_top` or `sys_top`.
   Their role is DUAL or BOARD, as today.
3. **Affiliate CEO** (`role.network = "affiliate"`): the head of a
   subsidiary, site, market or region, listed on the parent's filing or on a
   sibling's filing. Signal: a CEO-level title qualified by another entity's
   name ("CEO OF NORTH", "PRESIDENT, X HOSPITAL"). Their role is OFFICER.
4. **Program head** (`role.network = "unit"`): one of several executive
   directors of programs or sites inside one entity, with no co- title.
   Their role is MANAGER. A titled CO-CEO or CO-EXECUTIVE DIRECTOR stays a
   co-CEO.

Two per-filing columns carry the context:
- `org.network.position`: parent, subsidiary, related or none, from
  Schedule R Part II (all years) or networked990 (2022-23).
- `org.network.shared`: the count of paid people shared with related
  organizations.

## What the change would buy

- **Extras.** In round 0 and round 1 development network filings, 147 of
  the 256 people step 09 wrongly names CEO are extras. With the tags, a
  correctly tagged affiliate or unit head is no longer an extra.
- **Swaps.** A system CEO on a subsidiary's filing becomes a labeled
  distinction rather than a judgment call. The 109 swaps in network filings
  become measurable as system vs local.
- **Scores.** Scores would report the filer CEO, which keeps today's
  meaning, plus tag accuracy for system, affiliate and unit heads.

## What it takes

1. **Decisions** (yours): the four definitions above, and whether the
   tags belong in step 09's output or in a panel step.
2. **Relabeling.** The network organizations in rounds 0 and 1 (about 100
   organizations, 1,100 filings) get the tags: one pass, then a human check
   of a sample.
3. **Features.** The entity match: the title qualifier against the filer's
   name and its Schedule R related-organization names; Schedule R Part II
   for all years is on disk. Shared pay and people are in
   `51-network-features.R`.
4. **Rules.**
   - Write and test them in the lab against the relabeled organizations.
   - The holdout's network organizations are relabeled but scored once, at
     the end.
