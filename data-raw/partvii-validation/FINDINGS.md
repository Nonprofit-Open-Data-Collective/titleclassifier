# Part VII title review: findings log

Findings from running the classifier on every Part VII Section A title,
TY2009-2024, and from the title review. Each finding has an id (F-nnn), the
evidence, and its status: **open** (to decide or fix), **fixed** (the commit
or crosswalk change that fixed it), or **won't fix** (with the reason). The
process is in [REVIEW-PROCESS.md](REVIEW-PROCESS.md).

## Round 0: baseline (2026-10-08)

Run: `01-build-panel.R` through `04-write-review-files.R`, with the crosswalk
snapshots at commit 8ec313f.

- **Source:** efile_v2_3 `F9-P07-T01-COMPENSATION`, TY2009-2024, 990 and
  990-EZ. That's 58,675,305 person-rows from about 6.0 million filings, with
  1,630,208 distinct raw titles.
- **Classified:** 61,281,441 person-title rows after splitting multi-title
  entries. They contain 618,164 distinct standardized titles (`TitleTxt7`,
  the title matched to the crosswalk).
- **Shortcut check:** `00-check-equivalence.R` confirms that running steps
  1-6 once per distinct raw title, and step 7 per (raw title x officer box x
  paid x 40+ hours), gives the same `TitleTxt7` and `title.standard` as the
  full pipeline on the 2023 demo data (4,137 person-title rows).

| Tier | Rule | Titles | Person-title rows | Share of rows | Rows with no `title.standard` |
|---|---|---|---|---|---|
| 1 | 1,000+ rows | 923 | 56,930,624 | 92.9% | 0.61% |
| 2 | 100-999 rows | 6,046 | 1,628,889 | 2.7% | 56.9% |
| 3 | under 100 rows, 5+ filings | 123,630 | 1,769,490 | 2.9% | 94.1% |
| 4 | the rest | 487,565 | 952,438 | 1.6% | 99.8% |
| all | | 618,164 | 61,281,441 | 100% | **6.35%** |

| Queue | Tier 1 | Tier 2 | Tier 3 | Tier 4 |
|---|---|---|---|---|
| ADD (not in crosswalk) | 129 | 3,913 | 121,537 | 487,386 |
| INSPECT (check raised) | 102 | 270 | 189 | 13 |
| CONFIRM | 692 | 1,863 | 1,904 | 166 |

The crosswalk covers the head of the distribution well and the tail barely.
Tiers 1-2 (6,969 titles) are where one-by-one review pays off. Tiers 3-4 need
cleaning fixes and pattern rules more than crosswalk rows.

## Findings

### F-001 Duplicate taxonomy row for COMPTROLLER (fixed)

`xwalk-title-taxonomy.csv` had two rows for `COMPTROLLER` (lines 130-131):
one with SOC codes, one without. `categorize_titles()` merges on
`title.standard`, so every COMPTROLLER and CONTROLLER person-row came out
twice. That's about 42,000 people counted twice in this panel.

**Fixed 2026-10-08:** deleted the row without SOC codes from
`inst/extdata/crosswalks/xwalk-title-taxonomy.csv`. Tests and the regression
check pass.
- The regression baseline uses its own frozen copy (`data-raw/demo/`), which
  keeps the duplicate on purpose, so the baseline did not change.
- The sheet is retired (F-019), so the duplicate cannot come back from it.
  `build-crosswalks.R` refuses to build with a duplicate standard, and the
  tests check for one.

`03-title-profiles.R` also keeps only the first row of any duplicated
standard, as a guard.

### F-002 Standards with no taxonomy row (fixed)

Five `title.standard` values have no taxonomy row, so their holders get no
category:
- `CHIEF _X_ OFFICER` (135 crosswalk variants)
- `CHEIF _X_ OFFICER`
- `MEMBERSHIP AND PUBLIC RELATIONS`
- `MUSEUM GUIDE`
- `SCHED O`

`CHIEF _X_ OFFICER` is a placeholder, and the second spelling is a typo of it.
Together they affect 139 standardized titles, including:
- CHIEF COMPLIANCE OFFICER (2,634 rows)
- CHIEF PEOPLE OFFICER (2,179)
- CCO (1,913)
- CHIEF COMMUNICATIONS OFFICER (1,585)

**Decision needed:** give each chief-officer title its own standard (and
taxonomy row), or add one taxonomy row for a generic chief officer.

**Fixed:**
- The CHIEF _X_ OFFICER variants map to the generic CHIEF OFFICER (P1, round 1).
- On 2026-10-08:
  - SCHED O and ATTACHED (see the attached schedule) map to NO TITLE (P4);
  - MEMBERSHIP AND PR maps to MEMBERSHIP;
  - MUSEUM GUIDE gets a taxonomy row (STAFF, SOC 39-7011).

  `applied-log.csv` records these, with id F-002.
- Every standard now has a taxonomy row, and `test-crosswalks.R` allows no
  exceptions.

### F-003 BOARD MEMBER used as a default for unrelated titles (open)

`BOARD MEMBER` is the standard for 1,531 crosswalk variants. Some of them are
paid, full-time professional titles. The `BOARD_BUT_PAID_FT` check flags 127
titles where more than half the holders are paid and the median is 35+ hours
a week. Examples:

| Title | Rows | Paid | Median hours |
|---|---|---|---|
| PEDIATRICIAN | 2,142 | 100% | 40 |
| CARDIOLOGIST | 1,590 | 99% | 43 |
| LINEMAN | 2,446 | 100% | 45 |
| PROVIDER | 2,359 | 92% | 40 |
| GOLF COURSE SUPERINTENDENT | 1,879 | 100% | 40 |
| SENIOR DIRECTOR | 7,019 | 71% | 40 |
| HEAD OF SCHO (truncated) | 3,063 | 89% | 40 |
| CPO | 2,223 | 92% | 40 |

**Action:** review every `BOARD_BUT_PAID_FT` title, and in tier 1-2 every
mapped title whose standard is BOARD MEMBER.

### F-004 Officer titles of lodges and fraternal orders mapped to BOARD MEMBER (open, policy)

Many tier 1 titles have 60-90% of holders ticking the officer box, but are
mapped to BOARD MEMBER. Examples:
- LEADING KNIGHT, LOYAL KNIGHT, LECTURING KNIGHT
- TILER, INSIDE GUARD, OUTSIDE GUARD
- SENIOR WARDEN, JUNIOR WARDEN, JUNIOR GOVERNOR
- SERGEANT AT ARMS, MASTER, GRAND MASTER, SENIOR VICE COMMITTEE

A few are mapped to executive standards: POTENTATE → CEO and WORSHIPFUL
MASTER → PASTOR. Those holders are unpaid and work a few hours a week, so the
`EXEC_BUT_UNPAID_PT` check flags them.

**Decision needed:** a standard for "officer of a membership organization"
(for example `BOARD OFFICER`, or the taxonomy's `mem` flag with an officer
flag), and a rule for presiding titles (POTENTATE, WORSHIPFUL MASTER, EXALTED
RULER) versus CEO.

### F-005 Mappings that look wrong among frequent titles (open)

These are in the CONFIRM or INSPECT queues and are listed here so they are
decided early:

| Title | Rows | Current standard | Evidence |
|---|---|---|---|
| UNION TRUSTEE | 32,141 | BOARD TREASURER | a Taft-Hartley fund trustee, not a treasurer |
| SECRETARY TREASURER | 50,443 | BOARD MEMBER | 90% officer box; a combined officer title |
| OFFICER | 156,838 | BOARD MEMBER | 64% officer box |
| EXECUTIVE | 19,842 | BOARD MEMBER | 54% paid, 20 hours a week median |
| ADJUTANT | 26,835 | CHIEF ADMINISTRATIVE OFFICER | 7% paid, 3 hours a week (a veterans-post officer) |
| REGIONAL | 22,054 | DIRECTOR | a fragment left by a split (see F-007) |

### F-006 Step 3 joins some multi-title entries instead of splitting them (open, code)

"PRESIDENT/CEO/EX-OFFICIO", "PRESIDENT & CEO - FORMER" and "PRESIDENT/CEO -
PART YEAR" come out of `standardize_conj()` as "PRESIDENT AND CEO AND
EX-OFFICIO". Here AND is treated as part of a title, not as a separator. After
the status words are removed, "PRESIDENT AND CEO" (1,516 rows) is left as one
title, which the crosswalk does not have. A plain "PRESIDENT/CEO" splits
correctly, so it is the extra element (a status word or a third title) that
changes the decision.

**Fix:** in `R/03-standardize-conj.R`, treat `/` and `&` between known titles
as separators regardless of what follows. Alternatively, run the status-word
step before the conjunction step. Check against the regression baseline.

### F-007 Status words and boilerplate left behind as titles (open, code)

Leftover fragments become titles of their own:

- **Date qualifiers after the date is removed:**
  - "DIRECTOR - THRU 6/16" → DIRECTOR + **THRU** (3,776 rows)
  - **UNTIL** (3,682)
  - **PAST** (2,633)
  - **PART YEAR** (2,965)
  - **PARTIAL YEAR** (1,892)

  Step 2 removes the date, step 3 splits on the dash, and the qualifier is
  then a title by itself. Step 6 does not remove it because it is the whole
  title.
- **Single letters:**
  - **S** (1,588 rows): "DIRECTOR & S", "DIRECTOR - S"
  - **P** (2,119)
  - **CO** (12,500)

  Some are abbreviations (S = secretary?), others truncations.
- **Boilerplate:**
  - "SEE SCHEDULE O - O & T TITLES" → **AND O AND TRUSTEE TITLES** (4,755 rows)
  - "DISCLOSURE - PGS 34 & 38" → **DISCLOSURE AND PGS** (1,725 rows)
- **Empty titles:** 102,524 rows have no title after cleaning:
  - 93,801 blank raw titles
  - "NA", "N A", "0", ".", "1" and similar
  - "FOUNDER AND FOUNDER AND", which ends up empty

**Fix:** in step 6 (or a new check after it), drop a split title that is only
a status word, date qualifier or single letter, and set the matching flag on
the person. Recognize "SEE SCHEDULE O" boilerplate as the whole entry
(`SCHED.O.X`) rather than removing only the phrase. Empty titles should stay
unmatched, but as an explicit `title.standard` (for example `NO TITLE`), so
they are not mixed up with unmapped titles.

### F-008 Truncated titles (open, code or crosswalk)

The e-file title field is often cut off. Step 5 completes some truncations
(MANAGEMENT T → MANAGEMENT TRUSTEE), but not others:
- HEAD OF SCHO
- LECTURING KN
- REAR COMMODO
- LEGAL COUNSE
- EXECUTIVE VICE PR
- SERGEANT AT ARM

**Fix:** a step 5 rule that completes a final partial word when exactly one
crosswalk title starts with that prefix. Or add the truncated forms to the
crosswalk where the rule would be ambiguous.

### F-009 Executive-director family missing from the crosswalk (open, crosswalk)

The largest tier 1 ADD titles are deputies and co-holders of the top job:

| Title | Rows |
|---|---|
| CO-EXECUTIVE DIRECTOR | 11,227 |
| EXECUTIVE OFFICER | 7,295 |
| ASSOCIATE EXECUTIVE DIRECTOR | 6,520 |
| ASSISTANT EXECUTIVE DIRECTOR | 6,310 |
| DEPUTY EXECUTIVE DIRECTOR | 5,061 |
| PRESIDENT AND CEO | 1,516 (see F-006) |

CO-EXECUTIVE DIRECTOR keeps its `CO-` prefix because step 6 flags `CO.X`
without removing it. The crosswalk has CO-PRESIDENT and CO-CHAIR, but not the
co- form of every title.

**Decision needed:** remove `CO-` in step 6 and keep `CO.X` (as the notes tab
already asks), or add each co- form to the crosswalk.

### F-010 The pending suggestion lists are not applied (open; board patch applied)

Two lists of proposed additions exist but are not in the snapshot:
- the `to-do` tab of `data-dev/title-taxonomy-map.xlsx` (757 variants)
- `data-dev/board_crosswalk_patch.csv` (37 variants)

The review files show them as `suggested_standard` where they match a
`TitleTxt7`, so they get confirmed or corrected in the normal review rather
than applied in bulk.

The board patch was applied on 2026-10-09 through `crosswalk-changes.csv`:
26 new BOARD MEMBER variants, and BOARD AND DIRECTOR moved from DIRECTOR to
BOARD MEMBER. 9 variants were already in the crosswalk. The patch's proposals
for WARDEN, JUNIOR GRAND WARDEN and SENIOR GRAND WARDEN (BOARD MEMBER) were
not taken: wardens are board vice officers under P2, so SENIOR GRAND WARDEN
moved from WARDEN to BOARD VICE PRESIDENT, like the other two.

The same day, `data-raw/crosswalks/04-taxonomy-orphans.R` removed the 75
taxonomy rows that no variant or pattern maps to (450 to 375 rows). 73 of them
are now variants of a broader standard (e.g. CFO of CHIEF FINANCIAL OFFICER);
BUSINESS GAENT and VICE CEO were not used anywhere.

### F-011 `missing_title_variants()` cannot run (open, code)

`R/identify-missing-titles.R` refers to an undefined `variant` (lines 114,
125 and others), so the helper for unmatched titles errors out. The review
files and `queue-add.csv` now cover its purpose. Fix it or remove it.

## Taxonomy review (2026-10-08)

A review of the `title-taxonomy` tab against the 2018 SOC table and the role
plans in `synthid/dev/` (`PLAN-title-role-refinement.md`). Counts are from the
2010-12 classified slice (35,930 rows). The full review and the phased plan
are in `data-dev/CROSSWALK-REVIEW.md`.

F-012 to F-015 are fixed by `07-taxonomy-fixes.R`, which logs every changed
cell in `taxonomy-edits-log.csv` (266 cells, 198 rows).
`tests/testthat/test-crosswalks.R` now checks for them. The edits were never
entered in the Google Sheet, which was retired the same day (F-019). The
regression baseline keeps its own frozen crosswalks, so it did not change. On
the 2023 demo data with the fixed taxonomy:
- rows with the ceo flag go from 42 to 137;
- filings with at least one CEO go from 10.6% to 31.9%;
- rows with a `soc.label` go from 3,709 to 560, because board rows no longer
  carry the label "board".

### F-012 CEO flag on the wrong titles (fixed)

`EXECUTIVE DIRECTOR` had `c.level` but not `ceo`, although the instructions
tab maps ED to ceo. ED is the most common title for the top staff job (673
rows in the slice, against 378 for CEO). Meanwhile `ASSISTANT CEO`,
`ASSOCIATE CEO`, `DEPUTY CEO`, `VICE CEO`, `PRESIDENT OF MEDICAL STAFF` and
`POLITICAL DIRECTOR` had `ceo`.

**Fixed:**
- ceo added to EXECUTIVE DIRECTOR and GENERAL DIRECTOR.
- The deputies moved to c.level.
- PRESIDENT OF MEDICAL STAFF moved to spec (a physician).
- POLITICAL DIRECTOR moved to emp + dir.vp.

**Left as is:**
- MANAGING DIRECTOR: holders are mixed (31% trustee box, median pay $21k,
  24 hours a week), so the step-09 cascade should decide.
- ORGANIZATION DIRECTOR: no holders in the slice.

### F-013 Support and editorial titles filed as managers (fixed)

EXECUTIVE ASSISTANT, EXECUTIVE SECRETARY, EDITOR and ORGANIZER had `mgr`.
Moved to `spec`.

### F-014 Employee level without the emp flag (fixed)

BUSINESS AGENT and BUSINESS REPRESENTATIVE had `spec` with `emp` blank, so
they counted in no group. Added `emp`. The test now requires every employee
level to have `emp` and every board level to have `board`.

### F-015 SOC codes and labels (fixed)

Fixed:
- **Codes that contradict the title:**
  - CHIEF CIVIC PROGRAMS OFFICER and CIVIC DIRECTOR had 11-9051 (Food
    Service Managers); changed to 11-9151.
  - ATHLETE, SPORTS, SPORTS DIRECTOR and VICE PRESIDENT OF SOFTBALL had
    27-2023 (Umpires). Now 27-2021, broad group only, 27-2022 and broad group
    only.
  - ARTIST had a detailed code from another broad group.
- **Placeholders and whitespace:**
  - the word "board" in every SOC column of 10 board rows;
  - "xxx" and "missing" labels;
  - trailing spaces in COMPTROLLER and WEBMASTER codes.
- **Labels:** `soc.label` was hand-typed, and 88 of 219 labels did not match
  an official title. It is now the official 2018 title of the most detailed
  code given. Labels on rows without a code are unchanged.

The codes are text. **Opening a crosswalk table in Excel turns them into
dates** (11-2033 becomes 48884), as did the sheet's .xlsx export.

### F-016 Board taxonomy: rows with no board level, and an ambiguous `mem` (fixed, see F-020)

99.8% of board rows land on five standards: BOARD MEMBER, BOARD PRESIDENT,
BOARD TREASURER, BOARD SECRETARY and BOARD VICE PRESIDENT. Of the 32 board
taxonomy rows, 21 have no board level, including BOARD CHAIR, VICE CHAIR,
COUNCIL CHAIR and PRESIDENT TREASURER. `mem` is "committee member" in the
instructions tab, but the sheet uses it for a regular board member.

**Proposal:** one `board.role` column (CHAIR / VICE CHAIR / SECRETARY /
TREASURER / MEMBER). Turn the long-tail board standards into
standardization-tab variants of the five, and move committee, advisory and
ex officio to the status flags.

**Done 2026-10-08 (F-020):**
- `board.role` replaces the board flags.
- 47 board standards are now variants of the five core standards.
- Committee, advisory and ex officio are not yet status flags: those titles
  map to BOARD MEMBER.

### F-017 Context-dependent titles fixed to one role (fixed in step 09, see F-022)

| Title | Rows | Hard-coded mapping |
|---|---|---|
| VICE PRESIDENT | 1,998 | emp / dir.vp, although many holders tick the trustee box |
| SECRETARY | 101 | emp / spec, with SOC "Secretaries and Administrative Assistants" |
| CORPORATE SECRETARY | | same as SECRETARY |
| DIRECTOR | 283 | emp / dir.vp |

The standardization tab also sends PRESIDENT, CHAIR, DIRECTOR and SECRETARY to
board standards. Together with F-005, these titles need an `ambiguous` marker
and a decision in step 09 from the checkboxes, pay and hours, not in the
crosswalk.

### F-018 Domain vocabulary (fixed, Phase 4)

74% of employee rows have the domain `operations / administration`, because
executives are filed there. The overview tab defines a "General Management"
domain that is not used. The labels are not a controlled list:
- 28 rows have no category;
- placeholders `xxx` and `industry-specific (operations?)`;
- both `religion` and `religious`;
- `marketing-pr`, `marketing-sales` and `comms-pr` side by side.

**Fixed 2026-10-08:** `data-raw/crosswalks/03-domains.R` writes
`domains.csv`, a vocabulary of 29 category/label pairs, and moves every row
onto it (115 titles, logged in `domains-log.csv`):
- **New categories:**
  - `executive / general management`: CEOs, plus officers in administration
    with a general-management SOC code or none.
  - `governance / board`: all board titles.
- **Merged labels:** `religious` into `religion`; `comms-pr`, `marketing-pr`
  and `marketing-sales` into `marketing and communications`.
- **New label:** `housing`, for the housing operations titles.
- **Assigned one by one:** the rows with blank or placeholder domains.
- **Checks:** `test-crosswalks.R` and `06-apply-decisions.R` reject a domain
  that is not in `domains.csv`.

Employee rows in the 2010-12 slice:

| Domain | Before | After |
|---|---|---|
| operations / administration | 74% | 12% |
| executive / general management | 0% | 62% |

Most of the executive share is VICE PRESIDENT (about 2,000 rows), the
ambiguous title F-017 will split.

### F-019 The crosswalks move from the Google Sheet to the repository (done)

The pipeline read its three crosswalks from the title-taxonomy-map Google
Sheet. The package bundled snapshots of them in `inst/extdata/crosswalks/`, and
`refresh = TRUE` overwrote the snapshots from the sheet. The sheet and the
snapshots had to be kept in step by hand. F-001 and F-012 to F-015 were fixed
in the snapshots but not in the sheet, so a refresh would have undone them.

**Done 2026-10-08:**
- **Archive:** every tab of the sheet is exported unchanged to
  `data-raw/crosswalks/archive/google-sheet-2026-10-08/` by
  `00-export-google-sheet.R`.
- **Source tables:** `data-raw/crosswalks/` holds `status-codes.csv`,
  `title-standardization.csv` and `title-taxonomy.csv`.
  - Their pipeline columns are identical to the snapshots.
  - The sheet's notes columns are kept.
- **Package data:** `build-crosswalks.R` builds the tables into package data
  (`status.codes`, `title.xwalk`, `title.taxonomy` in `data/`).
- **Loaders:**
  - `get_status_codes()`, `get_title_xwalk()` and `get_title_taxonomy()`
    return the package data.
  - The `get_googlesheets_*()` names still work, and `refresh = TRUE` now
    only warns.
- **Removed:**
  - the googlesheets4 dependency;
  - `inst/extdata/crosswalks/`;
  - the stale 2022 data objects `d.taxonomy`, `df.standard` and
    `status.mapping`.
- **Scripts:** 06 and 07 edit the tables and rebuild `data/`.

The regression check is unchanged.

`fread` misreads two variants that contain literal quote characters
(`DIRECTOR """"`), so 06 would have rewritten them wrongly. The tables are now
read with `read.csv` (`_crosswalk-io.R`).

### F-020 Employee levels and board roles replace the role flags (done)

Decided by the user on 2026-10-08:
- Five employee levels, with PROFESSIONAL kept: the 990's "highest
  compensated employee" group are people reported because of their pay, not
  a managerial role (doctors, lawyers, coaches). Counselors, chefs and
  teachers are STAFF.
- The board president is called CHAIR.

`data-raw/crosswalks/01-role-levels.R` converted `title-taxonomy.csv` from
the 12 flag columns to two columns:
- `emp.level`: CEO / OFFICER / MANAGER / PROFESSIONAL / STAFF;
- `board.role`: CHAIR / VICE CHAIR / SECRETARY / TREASURER / MEMBER.

`role-levels-log.csv` records the rule behind each row:
- `dir.vp` is retired. Vice presidents and deputies go to OFFICER, and
  directors to MANAGER, except four directors the August evidence routed up.
- `spec` splits into PROFESSIONAL and STAFF: the taxonomy now has 31
  PROFESSIONAL and 109 STAFF standards.
- Club, lodge and post officers become board roles (DECISIONS.md P2).
- A new COACH standard (PROFESSIONAL, SOC 27-2022) is added.
- Board standards other than the core five are collapsed into them
  (`board-collapse-log.csv`).

The script also brought PR #9's drafts along:
- Three drafts that targeted UNION REPRESENTATIVE now target BOARD MEMBER.
- `taxonomy-additions.csv` now gives a level name instead of flags, and
  `06-apply-decisions.R` reads that form.

`build-crosswalks.R` derives the legacy flags from the two columns, so the
pipeline's flag and count columns remain. `c.level` now includes every CEO,
`spec` is PROFESSIONAL or STAFF, and `dir.vp` is always blank.
`categorize_titles()` also outputs `emp.level` and `board.role`.

The regression reference was rebuilt on purpose:
`build-demo.R --reference-only` re-pins the crosswalks and keeps the demo
sample. The new reference has md5 `a0e82dd1f1f5a8dc7169759de1ddfe90` and
4,137 rows x 103 columns. Same rows and order; the changes are:

| Change | Rows | Source |
|---|---|---|
| `emp.level` and `board.role` added | all | F-020 |
| ceo on EXECUTIVE DIRECTOR | 97 | F-012, new to the frozen copy |
| board rows lose the `board` placeholder in their SOC columns | about 3,100 | F-015, new to the frozen copy |
| `dir.vp` retired; VICE PRESIDENT and DEPUTY DIRECTOR become c.level, DIRECTOR titles become mgr | 331 | F-020 |
| FINANCE OFFICER becomes mgr; FOUNDER becomes c.level | 8 | F-020 |
| SERGEANT AT ARMS, VICE COMMANDER and PRESIDENT TREASURER fold into the core board standards | 10 | F-016 |

Still open:
- Coach variants. `COACH` maps to BOARD MEMBER, which is right for youth
  leagues but not for paid coaches. The per-title review should decide which
  variants go to COACH.
- VICE PRESIDENT is OFFICER by default and is often a board vice president
  (F-017).
- The level of a few titles is a judgment call worth a look in review:
  - FIRE CHIEF (OFFICER)
  - FOUNDER (OFFICER)
  - LINEMAN (STAFF)
  - MANAGING DIRECTOR (OFFICER)
  - GENERAL MANAGER (MANAGER)

### F-021 SOC coverage (done, Phase 5)

Half the employee titles had no SOC code:
- 232 of 429 had no broad or detailed code;
- 82% of employee rows in the 2010-12 slice were coded;
- every functional chief officer had the generic 11-1021 (General and
  Operations Managers).

`data-raw/crosswalks/02-soc-codes.R` assigns codes by one rule: a SOC code
describes the title's function, not its rank, because `emp.level` carries the
rank.
- **Functional chief officers** take their function's code:
  - CHRO 11-3121
  - CIO, CTO and CDO-digital 11-3021
  - development, advancement and philanthropy 11-2033
  - CMO-marketing 11-2021
  - CLO 23-1011
  - COO 11-1011
- **Health, education, programs, finance, fundraising, HR, legal, museum,
  public safety, facilities and hospitality titles** take their occupation's
  code, at the most specific level that fits. For example, PROFESSOR gets the
  minor group 25-1000 and DOCTOR the broad group 29-1210.
- **Titles left uncoded:** those whose function the words don't settle,
  including DIRECTOR, STAFF, MILITARY, CAPTAIN, CMO (medical or marketing),
  CREATIVE DIRECTOR, PROGRAMMING and fraternal offices.

The script fills the parent groups and the official 2018 label from
`tidy-soc-codes.csv`, and stops on an unknown code. It changed 170 titles,
logged in `soc-codes-log.csv`.

| Coverage of employee titles and rows | Before | After |
|---|---|---|
| Titles with a minor-or-finer code | 46% | 81% |
| Rows with a minor-or-finer code | 82% | 92.5% |
| Rows with a broad-or-finer code | 82% | 92% |

### F-022 Step 09 resolves roles from checkboxes, pay and title (done, Phase 3)

The crosswalk gives a title one role. On Part VII the same title can be a
paid executive or a volunteer board seat (F-017). Step 09
(`conditional_logic()`, now `resolve_roles()`) used to be an unwired stub. It
now carries the August rules from `synthid/dev/06_role_cascade_prototype.R` and
`10_role_passes.R`:
- **Position:** the checkboxes come first, and a paid executive title outranks
  a missing officer box. 990-EZ returns, which have no checkboxes, use the
  title and pay.
- **Person:** split titles resolve to one role per person, and `role.primary`
  marks one row per person.
- **Leadership, per filing:**
  - a designated CEO comes from the title;
  - otherwise an imputed CEO is the highest-paid plausible leader;
  - otherwise the filing is `board_governed`.

Three changes from the prototype came out of testing on the 2023 demo:
- An imputed leader must work 15 or more hours a week or earn $25,000 or more.
  Without this, token pay such as $104 or $599 made a CEO.
- 990-EZ returns are recognized by `formtype`, because their checkbox columns
  hold 0, not NA.
- An unpaid EXECUTIVE DIRECTOR is still the designated CEO. Only unpaid
  OFFICER-level titles on a 990-EZ (VICE PRESIDENT, deputy) are read as board.

Step 09 adds seven columns: `role.final`, `role.board`, `role.ceo`,
`role.position`, `role.source`, `role.primary` and `org.leadership`. It changes
no existing column. `classify_titles()` and the regression pipeline now run it,
and `tests/testthat/test-roles.R` pins the rules on hand-built filings.

On the 2023 demo (4,000 people in 493 filings):

| Result | |
|---|---|
| Full-990 filings with paid staff that have a CEO | 90% |
| Paid 990-EZ filings that have a CEO | 76% |
| BOARD PRESIDENT holders who are the paid chief executive (CEO) | 34 |
| VICE PRESIDENT holders | split between board (vice chair) and officer |

The rest are `board_governed`.

The regression reference was rebuilt with `build-demo.R --reference-only`:
md5 `601c0de314e173b6f72b976a2d9f7caa`, 4,135 rows x 110 columns, same rows.
It adds the seven role columns, and re-pinning the crosswalks brings in F-002,
F-018 and F-021 (domain on 3,643 rows, SOC on 58).

**Not done:** a validation of step 09 against the hand-labeled gold sample.
That sample is keyed to the 2010-12 slice, whose raw input is not in the
repository, so the gold check has to run where the slice's raw rows are.

### F-023 Step 09 scored against the hand-labeled sample (done)

`09-gold-check.R` runs steps 01-09 on the raw 2010-12 rows of the role
sample: `synthid/dev/data/slice_2010_2012_1000eins.rds`, 34,321 rows in
3,027 filings. It matches the 158 labeled people on filing + raw title + pay,
because person ids are hashes that differ between runs, and scores
`role.final` against `gold_role`.

The August labels were drafted by a rule pass, and their planned human check
was never done. Two independent labeling agents relabeled the 22 people where
step 09 and the label disagreed. Each agent saw the guide and the whole filing,
but not the old label or step 09's answer.
- **Inputs and outputs** are in `gold-check/`:
  - `relabel-cases.md` (the cases) and `relabel-key.csv` (the answer key);
  - `relabel-A.csv` and `relabel-B.csv` (each agent's labels);
  - `relabel-consensus.csv` (where they agree).
- **The agents agreed on 20 of 22.** Ten of the agreed labels change the old
  role, and 9 of those now match step 09. Examples:
  - a yacht club's general manager and a trust fund's staff administrator,
    each the only full-time head, are CEOs;
  - a parent system's CEO sitting on this board is a board member;
  - two working-board leaders are DUAL.
- **They split on two cases, left for a person to decide:**
  - C07, an irrigation company president paid $7,140 for 20 hours a week:
    board chair or CEO?
  - C12, a youth orchestra's only paid staffer, the music director: manager or
    key employee?

The relabels showed one rule worth adding: a board title held under 10 hours
a week for under $25,000 is a board seat even with the officer box (a titular
president with a stipend). On the 2023 demo it moves 37 people from OFFICER to
BOARD. The regression reference was rebuilt, md5 `16dc096b...`.

| Agreement with the labels | Original labels | With the 20 relabels |
|---|---|---|
| Step 09 as merged in #18 | 85.8% | |
| Plus the board-seat rule | 87.1% | **92.9%** |

With the relabels and the rule, by role:

| Role | Precision | Recall |
|---|---|---|
| CEO | 0.73 | 0.95 |
| BOARD | 0.98 | 0.95 |
| OFFICER | 0.88 | 0.93 |
| MANAGER | 1.00 | 0.64 |

**Still open:** in a board-run filing, the imputed CEO is sometimes a
functional manager, such as a maintenance manager or a lodge manager, whom the
labelers call MANAGER. That case is 4 of the remaining 11 misses. A possible
next rule would leave a functional manager title (a specific department) out
of imputation.

**Update 2026-10-09.** The user decided the two split cases. Both are CEOs:
- **C07, the irrigation company president** (paid $7,140, 20 hours a week).
  Rule: a paid president is the CEO when no one else in the filing has a CEO
  title.
- **C12, the youth orchestra's music director** (the only paid staffer, 40
  hours a week). Here "director" means the organization's head, not a
  department head.

`relabel-consensus.csv` now records who decided each case: both agents, or
the user. `09-gold-check.R` applies all 22 relabels. Both decisions match
step 09, which raises agreement from 92.9% to **94.2%**:

| Role | Precision | Recall |
|---|---|---|
| CEO | 0.78 | 0.95 |
| BOARD | 0.98 | 0.97 |
| OFFICER | 0.88 | 0.93 |
| MANAGER | 1.00 | 0.69 |

Three CEO false positives remain. Each is a maintenance or lodge manager who is
the top-paid person in a board-run filing, and the agents agreed on MANAGER for
them. The user's rule for C07 (no other CEO title, so CEO) may apply to them too.

### F-024 Role labels v2: refreshed to the current standard and doubled (done)

The August labels used the old vocabulary:
- CFO, COO and C_LEVEL_OTHER as separate roles;
- KEY_EMPLOYEE instead of PROFESSIONAL / STAFF;
- one BOARD_OFFICER covering vice chair, secretary and treasurer.

They also covered full-990, paid filings only, and two people appeared twice.
`gold-check/gold-v2.csv` replaces them with **316 people**, labeled in the role
standard and board roles of `gold-check/LABELING-GUIDE-v2.md`:
- **156 August people,** after removing the two duplicates.
  - 132 mapped mechanically (CEO -> CEO, CFO -> OFFICER,
    BOARD_CHAIR -> BOARD / CHAIR, ...).
  - 24 that needed judgment were relabeled. These were PROFESSIONAL vs STAFF,
    board posts the title doesn't name, and DUAL with no seat given.
  - Title columns are recomputed with the current pipeline.
- **160 new people** in 10 strata covering each part of step 09's decision,
  including 40 from 990-EZ filings. There is at most one person per filing.
  The strata are designated, imputed and board-governed leaders, board titles
  with the officer box, paid ambiguous titles, professional, staff, manager,
  990-EZ paid and 990-EZ unpaid. `10-gold-v2-build.R` builds them, seed 2026.

Labeling:
- Two blind agents labeled the 184 open cases. They agreed on 178 (97%).
- The six splits and the Elks lodge manager were settled at the user's
  request (`v2-user-decisions.csv`). The manager is CEO: a full-time paid role
  running the lodge, with no other staff.
- The guide adds the user's rules for:
  - a paid president with no other CEO title;
  - a "director" who heads the organization;
  - the top-paid person in a board-run organization (part-time with no
    staff, versus full-time with staff, versus head of one function);
  - unpaid full-time leaders, such as a religious order's president.
- `11-gold-v2-assemble.R` builds `gold-v2.csv`, and `09-gold-check.R` scores
  it into `gold-v2-results.csv`.

Step 09 against v2 (312 scored, 4 UNSURE): **86.5%**.

| Set | People | Agreement |
|---|---|---|
| August | 153 | 93.5% |
| New | 159 | 79.9% |
| Full 990 | 272 | 88.6% |
| 990-EZ | 40 | **72.5%** |

| Role | Precision | Recall |
|---|---|---|
| CEO | 0.73 | 0.96 |
| OFFICER | 0.80 | 0.67 |
| MANAGER | 0.95 | 0.64 |
| PROFESSIONAL | 0.86 | 0.95 |
| STAFF | 0.24 | 0.58 |
| BOARD | 0.95 | 0.89 |

Board seats get the right board role 97% of the time.

Weak spots to work on:
- **STAFF is over-assigned.** Eight managers and six board members are called
  STAFF.
- **990-EZ.**
- **No unpaid CEO.** Step 09 never makes an unpaid full-time officer the CEO
  (the Little Sisters of the Poor case, guide rule 7). That rule is pending,
  until the round-2 cleaning work in R/05 and R/06 merges.

The labelers also found gaps in the guide:
- when a paid executive who also ticks the trustee box should be DUAL rather
  than CEO;
- stipends for officers other than the president;
- related-organization executives.

### F-025 A 2019-2023 sample for calibrating step 09 at scale (sample drawn)

The labeled set (F-024) is for measuring accuracy, not for training. The
synthid plan calls for something else: **silver labels** from full-990 filers.
These are the step 09 roles in strata where the checkboxes, pay and title
agree. They come first, by stratum, and the lessons then carry over to 990-EZ
filers, which have no checkboxes. `12-panel-sample.R` draws the sample.

**Source:** NCCS `efile_v2_3` Parquet tables for tax years 2019-2023:
- Part I summary, with total expenses for 990 and 990-EZ returns;
- Part VII compensation.

Files are stored in `~/Documents/PARTVII/efile` (about 880 MB). Tax year 2024
was left out because it is still incomplete: its Part I file is 246 MB,
against 305 MB for 2023.

**Frame:** 2,538,408 filings from 647,098 organizations, keeping one filing
per organization-year (the latest submission). 355,674 organizations (55%)
file in all five years.

**Size strata, by total expenses.** $0 is its own bin.

| Share of filings with any paid person | $0 | $1-150k |
|---|---|---|
| 990 | 2.9% | 16% |
| 990-EZ | 0.9% | 15% |

- $0 filers are 1.2% of filings. Their median board is smaller: 4 people,
  against 6, on the 990.
- 43% of $0 organizations report expenses in another year, so many are
  dormant years rather than dormant organizations.
- The 256 negative-expense filings are put in $0.
- 990-EZ returns with no expense figure (19,037) get a "missing" bin.

**Other strata:**
- paid people on Part VII: 0, 1, 2-4, 5+;
- form: 990 or 990-EZ.

**Sample:** 60,520 filings from 35,396 organizations.
- **Panel:** 6,027 organizations that file all five years, stratified by their
  2019 cell and kept in every year. That gives 30,135 filings and supports the
  cross-time consistency check.
- **Fresh:** 30,385 filings, about 6,000 a year from organizations outside the
  panel.
- **Allocation:** proportional to the square root of each cell's population,
  with a floor of 25 per cell. Each filing carries a weight (cell population /
  sample).
- **Large organizations are well represented:** 2,134 filings over $100m and
  5,679 at $10m-100m. The 990-EZ part has about 17,000 filings.

`panel-sample-cells.csv` gives the counts by cell.

**Next:** run steps 01-09 on the sampled filings, then:
- calibrate by stratum: how often the checkboxes, title and pay agree;
- check roles across time in the panel;
- build the silver label set.

### F-027 990-EZ: paid board titles were read as staff (fixed)

On a 990-EZ there are no checkboxes. A board-titled person paid a small fee,
for example a treasurer with a $6,000 stipend, landed in the `staff` position
and resolved to STAFF. In the 2019-2023 sample (F-026), step 09 overrode the
title for 73% of people in 990-EZ filings with 5+ paid people.

`resolve_roles()` now applies the stipend rule from F-023 to 990-EZ returns:
a board title paid under $25,000 for under 10 hours a week is a board seat.

| Effect | Before | After |
|---|---|---|
| Labeled set v2, all | 86.5% | 87.8% |
| Labeled set v2, 990-EZ | 72.5% | 82.5% |
| Labeled set v2, full 990 | 88.6% | 88.6% (unchanged) |

Four 990-EZ board officers gained; none lost.

On the 2023 demo, 15 board-titled people move from STAFF to BOARD. The
regression reference is rebuilt: md5 `e74d1834...`, 4,135 x 111.

### F-026 Step 09 calibrated on the 2019-2023 sample (done)

Steps 01-09 ran on the 60,520-filing sample (F-025) with main at 1f06d84,
which includes F-027 and the PRESIDENT & CEO fix. The run gives 704,000
person-title rows, or 668,168 people.

The scripts, all under `data-raw/partvii-validation/`:
- `13-panel-run.R` runs the pipeline;
- `15-panel-synthid.R` links the panel's people across years;
- `14-panel-calibrate.R` produces the tables in `panel-results/`.

Rates are per person and weighted to the population with the design weights.
Large outputs stay in `~/Documents/PARTVII/sample/`.

**1. Calibration by stratum (full 990):**

| Size | Title mapped | Board title has trustee box | Trustee box has board title | Paid exec title has officer box | Filings with a CEO, if anyone is paid |
|---|---|---|---|---|---|
| $0 | 96.5% | 80% | 94% | 80% | 84% |
| $1-150k | 97.5% | 77% | 94% | 75% | 64% |
| $150k-1m | 97.1% | 86% | 94% | 77% | 89% |
| $1m-10m | 97.1% | 95% | 96% | 80% | 96% |
| $10m-100m | 93.0% | 90% | 96% | 65% | 98% |
| $100m+ | 86.2% | 91% | 92% | 53% | 98% |

- **Titles map well** except in the largest organizations, where specialized
  clinical and academic titles cluster.
- **The trustee box is reliable.** 92-96% of trustee boxes come with a board
  title. Small organizations often leave the box blank for board titles
  (77-80%).
- **Large organizations often report executives as highly compensated
  employees** rather than ticking the officer box: 53% at $100m+. That is why
  step 09 does not depend on the box alone.
- **Small organizations are often board-run.** CEO coverage rises with size,
  from 64% at $1-150k to 98%. The rest are `board_governed`.
- **Step 09 overrides the title-only default for 3-9% of people.**
- **The 990-EZ override for filings with 5+ paid people fell from 73% to 13%**
  after F-027.

**2. Cross-time consistency (panel, by synthid EMP_ID).** 343,127 person-years
link to 113,915 people, giving 226,821 consecutive-year pairs. synthid finds
4% more pairs than exact name matching (218,637).
- **96-98% of people keep their role from one year to the next.** By role:

  | Role | Same role next year |
  |---|---|
  | BOARD | 99.1% |
  | PROFESSIONAL | 93.5% |
  | CEO | 91.9% |
  | OFFICER | 90.5% |
  | STAFF | 87.3% |
  | MANAGER | 86.2% |

- **Flips are rare:** each type is at most 0.3% of pairs. The most common are
  BOARD <-> CEO, BOARD <-> OFFICER and BOARD <-> STAFF. These are the
  working-board and stipend boundary cases.
- **The CEO is the same person the next year in 88-92% of organization-year
  pairs.** That fits typical nonprofit executive turnover of about 10% a year.
  With exact names the rate was 2-4 points lower.
- **The CEO rarely disappears and reappears.** 2.7% of filings have a CEO one
  year and none the next; 2.4% have none and then one.

**3. Silver labels:** 443,093 of 557,360 full-990 people (79.5%) have a title,
checkboxes and pay that all agree with their step 09 role. They are saved in
`silver-labels.rds`.

| Role | Silver labels |
|---|---|
| BOARD | 401,095 |
| CEO | 15,690 |
| OFFICER | 11,581 |
| MANAGER | 6,963 |
| PROFESSIONAL | 5,349 |
| STAFF | 2,415 |

Every size stratum has hundreds to thousands of non-board labels. This is the
training base for the no-checkbox model the synthid plan proposes for 990-EZ
filers (P4).

**Run-to-run effect of the fixes.** Earlier runs are archived in
`run1-pre-patterns/` and `run2-pre-28/`.
- **The PRESIDENT & CEO fix raised designated CEOs at $100m+ from 60% to 65%,**
  and imputed CEOs fell from 35% to 30%.
- **Pattern matching raised title coverage** by about 1 point in most strata.

### F-028 A no-checkbox role model for 990-EZ filers (P4, first model)

**Training.** An xgboost classifier with six classes (BOARD, CEO, OFFICER,
MANAGER, PROFESSIONAL, STAFF), trained on the full-990 people in the
2019-2023 sample. The teacher is step 09's role, which uses the Part VII
boxes. The model sees only what a 990-EZ also has:
- title keyword flags, crosswalk level, board role, domain, SOC group and
  match type;
- pay and hours;
- the person's pay and hours rank and share within the filing;
- the filing's make-up: people, paid people, other CEO-level and board titles,
  people sharing the title;
- status flags and expense size.

Training and test are split by organization (80/20). The features live in
`_nobox-features.R`, and `16-nobox-model.R` trains the model; it takes under
a minute. The strongest features are pay, crosswalk level, pay share within
the filing, and hours.

**Test (held-out organizations, 109,643 people).** Agreement is with step 09
using the boxes.

| | Model, no boxes | Step 09, boxes hidden |
|---|---|---|
| All people | **97.2%** | 92.6% |
| Non-board people | **87.1%** | 80.3% |
| $100m+ organizations | **95.7%** | 80.0% |

Without the boxes, step 09 loses most OFFICER and STAFF calls (OFFICER recall
0.55, STAFF precision 0.31). The model keeps most of them (0.76 and 0.83).

**Labeled set** (`17-nobox-gold.R`, 309 scored people from 2010-12).
Expense size comes from the 2010-2012 Part I tables.

| Group | People | Model, no boxes | Step 09 | Step 09, boxes hidden |
|---|---|---|---|---|
| 990-EZ | 40 | **92.5%** | 82.5% | 82.5% |
| Full 990 | 269 | 86.2% | **88.8%** | 78.8% |
| All | 309 | 87.1% | 88.0% | 79.3% |

**Reading:**
- On 990-EZ filings the model beats the rules by 10 points (37 of 40 against
  33 of 40). That is a small sample.
- On full 990 filings it comes within 3 points of step 09 with boxes, without
  seeing them. The boxes still help where they exist.
- **Direction:** use step 09's rules for full 990 filers and the model for
  990-EZ filers.

**Next:**
- **More 990-EZ test data.** The 990-EZ estimate needs more labeled people.
  The form switchers are an independent source: 47,110 organizations switch
  from 990-EZ to 990 at least once in 2019-2023, and 25,610 org-year pairs go
  the other way. Linking their people with synthid would give checkbox-based
  labels for real 990-EZ filers.
- **How to ship the model** in the package: a dependency, a saved model, and a
  step 09 option. That needs a decision.

### F-029 990-EZ labels from form switchers; the role model ships in step 09 (done)

**A large 990-EZ test set** (`18-switch-labels.R`).
- 4,500 consecutive-year pairs where an organization switches between the
  990-EZ and the full 990, none of them in the training sample.
- After steps 01-09, synthid links each organization's people across the
  switch. Each 990-EZ-year person is labeled with step 09's role in the
  full-990 year, where the boxes are available.
- That gives 23,931 labeled 990-EZ people in 4,398 organizations. The strict
  subset, with the same title in both years, has 20,817.

| Subset | People | Step 09 rules | Model |
|---|---|---|---|
| All linked | 23,931 | 92.0% | 95.0% |
| Strict | 20,817 | 95.1% | 96.6% |
| Strict, non-board label | 1,602 | 63.7% | 73.9% |
| Strict, paid in the 990-EZ year | 1,427 | 74.6% | 83.4% |

The model wins in both switch directions and every size bin. The largest gain
is officers: without boxes the rules recover 7% of officers, the model 51%.

**Training on switchers** (`19-nobox-model-v2.R`). Half the switching
organizations' 990-EZ people were added to training (weight 3), and the model
was scored on the other half. It barely helps: 96.5% -> 96.6%, and non-board
74.2% -> 74.8%. The full-990 teacher data carries most of the signal.

**The shipped model** (`20-role-model-ship.R`).
- The package sees only Part VII, so the shipped model drops the expense-size
  feature. That costs nothing: 96.7% on the held-out switchers, and on the
  labeled set 92.5% for 990-EZ and 87.0% for full 990.
- It is trained on all 557,360 full-990 people and 20,817 990-EZ switchers,
  with 100 features, and saved as `inst/extdata/role-model/role-model.ubj`
  (4.9 MB).
- The features come from the package's own `role_model_features()`, so
  training and prediction share one definition.

**In step 09:**
- `resolve_roles()` uses `predict_roles()` for 990-EZ filings when xgboost is
  installed (Suggests). Otherwise the rules decide, as they do with
  `use_model = FALSE`.
- New column `role.method`: "rules" or "model".
- `role.ceo` gains "model" and `org.leadership` gains "model", for 990-EZ CEOs
  named by the model.
- Full-990 filings are unchanged.

**Effect:**
- Labeled set v2: 88.1% -> **89.4%**. 990-EZ: 82.5% -> **92.5%**. Full 990:
  89.0%, unchanged.
- On the demo, 113 990-EZ people change role. Most move from STAFF or MANAGER
  to BOARD (78), or to OFFICER (34). The regression reference is rebuilt:
  md5 `92d22d7b...`, 4,126 x 112.
- R CMD check: 0 errors. The warning and the code-problems note are
  pre-existing.

### F-030 Crosswalk review: odd mappings, rank words, pattern rules, status words (done)

The review in `data-dev/CROSSWALK-ODDITIES.md`, section 6. The evidence is
the 2019-2023 calibration sample (F-025), run on main at 3dd87b3. For each
crosswalk variant it counts the people who hold it, the share who tick each
Part VII box (full 990 only), and the share paid.
- `22-crosswalk-review.R` builds the evidence and the checks, and decides
  each flagged case. A case follows a rule unless
  `crosswalk-review/manual-decisions.csv` overrides it.
- `23-apply-crosswalk-review.R` applies the decisions and logs each change in
  `crosswalk-review/applied-log.csv`. It also updates the 31 rows of
  `crosswalk-changes.csv` (draft consensus votes) it supersedes, so a re-run of
  06 does not undo them.
- **`crosswalk-review/review-table.csv` has one row per flagged variant,
  with its evidence, decision and reason.** It has 1,503 rows, of which 189
  change the crosswalk. A variant flagged by several checks is one row, and
  is counted under each of its checks below.

**Why the boxes limit the stakes.** On full 990 returns the boxes settle step
09's role for all but 1.3% of rows. The mapping still matters in three
places:
- in the title-level output (`title.standard`, `emp.level`, domain);
- on 990-EZ returns, through the role model's features;
- for officer-box holders, where a board title makes an unpaid or token-paid
  officer a board seat.

So a board variant moves to a staff standard only when its holders behave like
staff. That means 40%+ of full-990 holders tick the key-employee box, or the
median pay is $10k+ with few trustee boxes. Variants with few holders are
judged by their pooled family.

**Decisions:**

| Check | Flagged | Changed | Decision |
|---|---|---|---|
| 1. Board standard, job word | 973 | 50 | Most are seats. VOLUNTEER COORDINATOR: trustee box 62%, 23% paid. The COORDINATOR family: trustee box 71%, key box 13%. The COACH, LIAISON, ADVISOR and REPRESENTATIVE families also hold seats. The PHYSICIAN and PROGRAMS families, and paid key-employee variants, move to staff standards: AGENT -> BUSINESS AGENT, ASSISTANT HEAD COACH -> COACH, BOARD ASSISTANT -> ASSISTANT. |
| 2. Staff standard, seat evidence | 19 | 15 | Seat names mapped to DIRECTOR (MANAGER) move to BOARD MEMBER: CORPORATE, INSTITUTIONAL, LABOR and LIFE DIRECTOR, with 93-100% trustee box. So do REGIONAL COORDINATOR and MEMBER MANAGER. Occupations stay: CONSULTANT, CANTEEN MANAGER, DEACON. |
| 3. Rank words | 285 | 27 | One rule: an assistant, deputy, associate or vice secretary or treasurer is ASSISTANT SECRETARY or the new ASSISTANT TREASURER (STAFF, strata subordinate). The evidence: ASSISTANT SECRETARY holders tick the trustee box 33% of the time and the officer box 90%; ASSISTANT TREASURER, 41% and 89%. For SECRETARY and TREASURER the trustee box is 73%. Deputy, associate and assistant chairs and presidents are vice chairs. ASSISTANT, ASSOCIATE and DEPUTY CEO map to their own standards. |
| 4. Pattern rules | 121 | 11 dropped | Topic prefixes with a board rule under 0.9 precision: AWARDS, BASEBALL, COMMUNITY, EVENTS, LEADERSHIP, MASTER, NEWSLETTER, PARENT, SOCIAL, TRAVEL, YOUTH. They coded MASTER TEACHER, COMMUNITY HEALTH WORKER and YOUTH SUPERVISOR as BOARD MEMBER. A job-noun suffix is not made to outrank a topic prefix: of the 21 crosswalk titles with that shape, 15 are board titles. |
| 5. Top 200 uncoded | 200 | 70 added | Clear titles only: EXECUTIVE OFFICER -> CHIEF OFFICER (officer box 92%, 61% paid); STAFF PHYSIATRIST, PCP -> DOCTOR; the RN titles -> NURSE; sector, age-group and student REPRESENTATIVE or MEMBER -> BOARD MEMBER. Places, acronyms and fragments stay uncoded; so does GENERAL (mixed). SENIOR RABBI and PARISH ADMINISTRATOR are added too. |
| 6. Spelled like another standard | 63 | 30 | A variant spelled exactly like a standard maps to it: YOUTH DIRECTOR, COACH, EXECUTIVE SECRETARY, ASSOCIATE DIRECTOR, the DIRECTOR OF / VICE PRESIDENT OF titles. Exceptions are deliberate: DIRECTOR, PRESIDENT, SECRETARY. Post offices with seat evidence (HISTORIAN, CHAPLAIN, SURGEON) also stay. |

**Code:**
- **Step 06, NEW.** A trailing NEW was recoded as FORMER (110 sample rows,
  e.g. TRUSTEE - NEW). It now means INCOMING (FUTURE), as does NEW before an
  office (NEW TRUSTEE). NEW is no longer a status variant, so it is not
  stripped inside names: 76 rows had lost it, and NEW JERSEY had become
  JERSEY with a FUTURE flag. 14 variants keep the code they had with NEW
  stripped, e.g. NEW MEMBER EDUCATOR.
- **Step 06, PRESENT.** PRESENT is now a CURRENT variant, removed without a
  flag. Before, it set INTERIM on 60 rows such as BOARD MEMBER (JAN-PRESENT).
- **Step 02.** A year next to a time word (SINCE 2019, UNTIL 2023,
  2019 - PRESENT) sets the date flag. A year alone does not, because LOCAL
  2001 is a union local.
- **Step 09.** An ASSISTANT SECRETARY or ASSISTANT TREASURER board seat gets
  `role.board` MEMBER. The board keeps one secretary and one treasurer.
- **Kept as intended:**
  - PROGRAM -> PROGRAMS (step 05) stays: it is one token for PROG, PRGM and
    PROGRAM. Renaming the standards is a vocabulary decision.
  - CHAPTER -> REGIONAL stays: chapter, district and local all name a unit.
  - EX$ -> FORMER never fires, since step 05 has already expanded EX.
  - END$ -> FORMER is right.

**Before and after.** Main at 3dd87b3, then this branch, on the same 60,520
filings. Cross-time links are synthid's EMP_ID, re-attached to each run.

| Measure | Before | After |
|---|---|---|
| Labeled set v1 (`09-gold-check.R`, 155 people) | 94.2% | 94.2% |
| Labeled set v2 (312 people) | 89.4% | **89.7%** |
| v2, full 990 / 990-EZ | 89.0% / 92.5% | 89.3% / 92.5% |
| v2 board seats with the right board role | 105 of 109 | 105 of 109 |
| Title rows uncoded (sample / weighted) | 5.0% / 3.8% | 4.9% / 3.7% |
| Rows coded exactly | 93.7% | 93.8% |
| Full 990: BOARD role with trustee box | 91.26% | 91.30% |
| Full 990: trustee box read as BOARD | 97.51% | 97.52% |
| Silver labels: title, boxes and pay agree (`14-panel-calibrate.R`) | 443,224 (79.5%) | **444,010 (79.7%)** |
| Same role next year: BOARD / CEO / OFFICER | 99.2 / 91.7 / 89.8% | 99.2 / 91.7 / 89.8% |
| Same role next year: STAFF | 89.8% | 89.4% |
| Same CEO next year, by stratum | 87.7-97.1% | unchanged |
| Rows flagged FORMER / FUTURE / INTERIM / date | 14,018 / 7,983 / 1,478 / 16,170 | 13,904 / 7,916 / 1,418 / 16,277 |

**What changed:**
- 976 of 668,168 people (0.15%) change role. The main moves:
  - BOARD -> OFFICER (327): assistant treasurers and secretaries with only the
    officer box;
  - STAFF -> PROFESSIONAL (302): the physician and other occupation titles
    added or moved;
  - STAFF -> MANAGER or OFFICER (156): unit heads and VPs now coded;
  - OFFICER -> BOARD (80): union board titles and ASSOCIATE DIRECTOR seats.
- 1,202 board roles change. Most are assistant offices: TREASURER -> MEMBER
  539, SECRETARY -> MEMBER 440.
- 963 title rows gain a code. 165 lose one: 160 of them through the dropped
  topic rules.
- The v2 gain is one CEO: EXEC SECY, paid $38k, was a board secretary title and is now EXECUTIVE SECRETARY, so step 09 can impute the CEO.
- STAFF stability falls 0.4 points because STAFF loses its best-defined
  members (physicians, unit heads) to other levels.

**Regression reference.** It is rebuilt with `build-demo.R --reference-only`:
4,125 x 112, md5 `651745a4...`. Main had already drifted from the old
reference after PR #35 (4,126 rows). Against main rebuilt the same way, this
branch changes 24 titles and 10 roles on the demo, all of them assistant
treasurers, executive secretaries and EXECUTIVE OFFICER. 237 tests pass.

**Run outputs.** The before and after runs are in
`~/Documents/PARTVII-before/` and `~/Documents/PARTVII-after/`. The canonical
`~/Documents/PARTVII/sample/` (2026-10-09 run) is unchanged. Refresh it from
the after run once this is merged.

### F-031 CEO and board labels: 150 organizations, 2019-2023 (labeled; 193 rows await a decision)

**Why.** The labeled sets v1 and v2 (F-023, F-024) are small and come from
2010-12. A cross-tab of CEO cases on the 2019-2023 sample, by NTEE code and
501(c) subsection from the NCCS BMF, showed that step 09 finds the chief
executive far less often in some organization types. With anyone paid, the
title names the CEO for 64% of c3 filings, but only 0-13% of c5 unions, c8/c10
lodges, c9 trusts, c13 cemeteries and c19 veterans posts.

**Sample** (`24-ceo-sample.R`):
- 150 organizations that filed Part VII in every year 2019-2023 (750 filings,
  9,297 rows), drawn from all e-filers.
- 14 strata: museums, universities, lodges, ministries, orchestras, fire
  departments, veterinary associations, unions, trade associations, clubs and
  co-ops, benefit trusts and cemeteries, veterans posts, multi-CEO systems,
  and control charities.
- 10 organizations per stratum and 20 controls. Half are drawn from
  organizations that pay someone $25k+ for 20+ h/wk.
- Stratum assignment comes from the NTEE code, the subsection and the name.
  It is approximate: for example, an orchestra musicians' union is under
  orchestras and a student singing group under universities.

**Labels** (`25-ceo-cases.R`, `ceo-sample/LABELING-GUIDE-ceo.md`):
- Two independent agents, A and B, labeled every row of all five years of
  each organization, without seeing step 09's output.
- The guide is the v2 guide plus a `ceo` column marking each filing's chief
  executive, and a rule to follow people across years.
- **Agreement:**
  - role: 98.4% (kappa 0.95);
  - board role: 99.4%;
  - the filing's chief executive: 98.4% of filings.
- Both labelers are instances of the same model, so agreement overstates
  independence.
- **193 rows in 144 filings disagree.** They are in
  `ceo-sample/disagreements.csv` for a person to decide; `26-ceo-score.R`
  applies the decisions on its next run. The scores below use the 9,104 rows
  both agreed on.

**Step 09 against the labels** (`26-ceo-score.R`, main at 3e9d1cc):

| Stratum | People | Role | Board role | Right chief executive |
|---|---|---|---|---|
| All | 9,098 | 94.4% | 96.4% | 80.9% of 750 filings |
| University | 889 | 92.9% | 95.9% | 54% |
| Veterans post | 761 | 94.2% | 94.9% | 54% |
| Club or co-op | 566 | 89.9% | 100% | 74% |
| Multi-CEO system | 890 | 91.1% | 98.7% | 78% |
| Union | 416 | 86.1% | 96.1% | 78% |
| Benefit trust or cemetery | 291 | 94.5% | 98.8% | 84% |
| Fire department | 431 | 91.4% | 100% | 84% |
| Control charity | 1,158 | 96.6% | 98.0% | 85% |
| Lodge | 471 | 96.4% | 90.7% | 86% |
| Ministry | 247 | 94.7% | 99.4% | 88% |
| Veterinary association | 721 | 95.4% | 85.9% | 88% |
| Orchestra | 1,030 | 97.3% | 99.2% | 90% |
| Museum | 681 | 98.4% | 98.4% | 92% |
| Trade association | 546 | 97.8% | 96.5% | 94% |

Role accuracy is high because most rows are board seats. The chief-executive
column is the CEO measure.

**Where the CEO goes wrong (143 filings):**
- **A CEO named where the board runs the organization (49).** A treasurer,
  secretary, pool or orchestra manager paid a stipend is named CEO: inferred
  from pay (29), by the 990-EZ model (13), or by title (7). These cases
  concentrate in veterans posts, colleges' student associations, clubs and
  lodges.
- **The wrong person (42).** Most of these come from pay inference picking
  the top-paid person. Examples:
  - a golf course superintendent over the club's general manager;
  - a Legion treasurer over the department adjutant;
  - a chancellor or VP over the university president;
  - a fire company's secretary-treasurer over its paid chief.
- **No CEO found (39).**
  - Unpaid or barely paid full-time leaders: president, commander, director
    (guide rule 7).
  - Executive titles step 09 doesn't read as CEO: a trust ADMINISTRATOR, a
    general pastor, a foundation director.
- **An extra CEO (13).** A former CEO still on the payroll, or a second
  pastor or interim ED, named as a co-CEO.

**What this says about a type-specific CEO thesaurus.**
- It addresses part of "wrong person" and "no CEO found": the general manager
  in clubs, the adjutant in veterans posts, the administrator in benefit
  trusts, the president in universities and unions, the business manager in
  unions.
- That is roughly a quarter of the CEO errors.
- The larger share is rules, not vocabulary:
  - the pay threshold that makes a stipend-paid officer the CEO of a board-run
    organization;
  - the rule for unpaid full-time leaders;
  - the treatment of former CEOs.
- Both can be scored on this set by re-running `26-ceo-score.R` with
  `CLASSIFIED=` pointing at new output.

**Board seats.** The board role is right for 96.4% of board seats. The
errors are concentrated in three patterns:
- **Presidents-elect and past presidents are made CHAIR.** Step 06 strips
  ELECT and PAST as status words, leaving PRESIDENT, so a filing gets two or
  three chairs. This is most of the veterinary associations' 86%; it also
  occurs in veterans posts and lodges. The labelers did not settle
  president-elect either: MEMBER or VICE CHAIR.
- **Lodge offices.** Junior warden, assistant rabban and the knight offices
  are read as VICE CHAIR; the labels have MEMBER (91%).
- **Veterans posts.** The department commander and senior vice commander are
  read as MEMBER; the labels have CHAIR and VICE CHAIR. COMMANDER is another
  type-specific term.

### F-032 Step 09 rules fixed against the CEO / board labels (done)

Each change was scored on its own against the F-031 labels, re-running the
whole pipeline on the 750 filings (`27-ceo-rerun.R`, then `26-ceo-score.R`).
Only changes that improved the score were kept. A fifth rule was dropped:
"a former CEO is not a current CEO when another is named" cost 0.1 point
alone, because the labels count an outgoing CEO who served part of the year.

**Board roles** (`resolve_roles()`, and `28-ceo-crosswalk.R` with
`ceo-sample/crosswalk-decisions.csv`):
- **Past and elect.** A seat flagged FORMER (PAST, IMMEDIATE PAST) or FUTURE
  (ELECT, INCOMING) by step 06 is board role MEMBER. The exception is a flag
  that came with a removed date: CHAIR THRU 6/20 or TREASURER SINCE 3/21 is a
  change during the year, so that person held the office.
  - Flags without the date exception score 97.6%; with it, 97.7%.
- **Office read from the standard title.** For an employee title that turned
  out to be a board seat, the office now comes from the standard title. An
  uncoded title counts only when it starts with the office (TREASURER &
  TRUSTREE). So SGA PRESIDENT, CHAPTER PRESIDENT and MEDICAL STAFF PRESIDENT
  (another body's officer on this board) are MEMBER.
- **Crosswalk.**
  - Junior warden, assistant rabban, and the lecturing and loyal knights
    become BOARD MEMBER.
  - DEPARTMENT COMMANDER becomes BOARD PRESIDENT; DEPARTMENT SENIOR [VICE
    COMMANDER] becomes BOARD VICE PRESIDENT.
  - 11 variants in all; 6 rows of `crosswalk-changes.csv` are superseded.

**CEO rules** (`resolve_roles()`):
- **R1, a seat held an hour a week.** A pay-inferred CEO must report at least
  5 hours a week; 0 hours counts as not reported. Paid presidents are exempt:
  in 2010-12 filings they often report 0.1 hours.
- **R2, the 990-EZ model's CEO.** If the model names a CEO with no CEO-level
  title who works under 20 hours a week for under $50k, the person keeps the
  role the rules give instead (BOARD, MANAGER or STAFF).
- **R3, an unpaid full-time leader (guide rule 7).** When no one else is the
  CEO, an unpaid person with a leader or chair title, 35+ hours a week and
  the officer box is the CEO, with `role.ceo` = "imputed".

**Effect on the labels:**

| Measure | main (3e9d1cc) | this branch |
|---|---|---|
| F-031 set: right chief executive (750 filings) | 80.9% | **85.1%** |
| F-031: CEO precision / recall (people) | 80.7 / 83.8% | 84.7 / 85.3% |
| F-031: board role right (board seats) | 96.4% | **98.7%** |
| F-031: role | 94.4% | 94.7% |
| Labeled set v1 (2010-12, 155 people) | 94.2% | **95.5%** |
| Labeled set v2 (2010-12, 312 people) | 89.7% | **90.4%** |
| v2 board seats with the right board role | 105 of 109 | 108 of 110 |

On the F-031 set, each rule adds about this much alone: R1 +1.8, R2 +1.4,
R3 +1.1. The board changes add +2.2. Chief executive by stratum:

| Stratum | main | this branch |
|---|---|---|
| University | 54% | 78% |
| Club or co-op | 74% | 84% |
| Veterans post | 54% | 60% |
| Fire department | 84% | 90% |
| Orchestra | 90% | 96% |
| Union | 78% | 82% |
| Multi-CEO system | 78% | 82% |

**On the 2019-2023 sample** (60,520 filings, run in
`~/Documents/PARTVII-rules/`):
- **Role.** 1,770 of 668,168 people (0.26%) change role:
  - CEO -> BOARD 568: board directors, secretaries and treasurers paid $25k+
    at under 5 h/wk, and small 990-EZ presidents;
  - BOARD -> CEO 541: unpaid presidents, chairs and commanders at 35-60 h/wk
    with the officer box;
  - CEO -> OFFICER 305.
- **Board role.** 11,699 board roles change. About 6,600 are past presidents
  and presidents-elect going from CHAIR to MEMBER.
- **CEO named.** Filings that pay anyone and name a CEO fall from 84.5% to
  82.5%: stipend holders are no longer called CEOs. The fall is largest for
  c9 trusts (40.1% to 35.4%) and c7 clubs (70.3% to 68.0%).

**Secretary-treasurer is its own office** (user decision, 2026-10-23).
- Before, the crosswalk filed SECRETARY TREASURER under BOARD TREASURER but
  BOARD SECRETARY TREASURER under BOARD SECRETARY, and the guide said "the
  first office named".
- Now there is a sixth board standard, BOARD SECRETARY TREASURER, with board
  role SECRETARY TREASURER. 13 variants map to it. A person whose title was
  split into a secretary row and a treasurer row also gets SECRETARY
  TREASURER.
- The legacy flags set both `sec` and `treas`. The 990-EZ role model still
  sees it as TREASURER, as it was trained.
- The scorers (`26-ceo-score.R`, `09-gold-check.R`, `21-performance.R`)
  accept it for a label of SECRETARY or TREASURER, since the labels predate
  it. The guide now has it as a board role.
- F-031 board role: 98.6% -> 98.7%.

**Regression and tests.** The reference is rebuilt: md5 `0769408f...`, 4,125
x 112. On the demo, the role and board-role changes match the patterns above.
245 tests pass, 8 of them new for these rules.

**Open:**
- **The rest of the CEO errors.** Of the remaining 112 wrong filings, about 30
  are type-specific titles (`data-dev/CEO-THESAURUS-PLAN.md`). The rest are:
  - stipend officers at 5+ hours;
  - unpaid presidents with no officer box;
  - former and interim CEOs, which need the tax period's dates.

### F-033 CEO thesaurus by organization type, with a held-out check (done)

The plan is `data-dev/CEO-THESAURUS-PLAN.md`. The org type comes from both
routes (user decision, 2026-10-23).

**What was built.**
- **`data-raw/crosswalks/ceo-thesaurus.csv`** (`ceo.thesaurus`): 13 rows over
  11 org types. Each row is a title pattern with an effect:
  - **ceo**: the holder runs that kind of organization when paid and working
    enough: a post or department adjutant, a club or co-op general manager,
    a trust's fund administrator, a union's business manager, a university's
    president, a senior pastor, a fire chief. `outranks` lists titles it wins
    over even when a CEO is already named: the GM over a better-paid golf
    superintendent or chef, the business manager over a paid president, the
    university president over a chancellor or vice president.
  - **not_ceo**: a holder paid under `min_pay` who works under `min_hours`
    is never made the CEO from pay: lodge secretaries, recorders and
    treasurers, post officers, fire-company secretary-treasurers on a
    stipend. A full-time paid holder is still eligible.
- **`R/09-org-type.R`.** `org_types()` gives one type per filing from, in
  order:
  1. an `org.type` column the user supplies;
  2. BMF NTEE code and 501(c) subsection columns (`ntee_code_clean`,
     `subsection_code`, or `ntee`, `subsection`), via
     `org_type_from_codes()`;
  3. the name and the filing's titles, via `org_type_from_name()`.

  With codes, the name may only add university, fire, orchestra or ministry
  (types the NTEE code can miss), never a membership type: a 501(c)(3) "Union
  Rescue Mission" is not a union. Step 08 now carries these columns through
  when they are supplied. The output gains `org.type` and `org.type.source`.
- **Step 09.** A thesaurus CEO (`role.ceo` "thesaurus") is named when the
  filing has no CEO, when its CEO was only inferred from pay or the 990-EZ
  model, or when its CEO's title is in `outranks`. On 990-EZ filings it
  applies after the model.
- **Rule 7 ties.** Rule 7 (an unpaid full-time leader, F-032) no longer picks
  arbitrarily among people tied for the most hours: a student group whose 27
  members all report 50 hours a week has no imputed CEO.

**In-sample (the F-031 labels; the entries were written from these):**

| Measure | step09-rules (F-032) | thesaurus |
|---|---|---|
| Right chief executive (750 filings) | 85.1% | **87.6%** |
| CEO precision / recall (people) | 84.7 / 85.3% | 88.3 / 88.1% |
| Role / board role | 94.7 / 98.7% | 95.0 / 98.7% |
| Veterans post | 60% | 66% |
| Club or co-op | 84% | 92% |
| Lodge | 86% | 92% |
| Ministry | 88% | 96% |
| Benefit trust or cemetery | 84% | 90% |
| University | 78% | 82% |

The labeled sets v1 (95.5%) and v2 (90.4%; board seats 108 of 110) do not
change.

**Held-out check (`ceo-holdout/`).** `CEO_SET=ceo-holdout` reruns
24-27 on a fresh sample:
- **Sample.** 8 organizations in each of the 8 strata the thesaurus covers
  (veterans, lodges, unions, clubs and co-ops, trusts and cemeteries,
  universities, ministries, fire departments). None of them is in the F-031
  sample. Seed 2027; the 2021 and 2023 filings only. That is 128 filings and
  1,389 rows.
- **Labels.** Two independent labelers, same guide and design as F-031.
  - They agree on role 97.3% of the time (kappa 0.91), board role 99.4%, and
    the filing's chief executive 96.9%.
  - The 45 rows where they disagree (30 filings) are undecided. The scores use
    the 1,344 consensus rows.

| Held-out measure | step09-rules | thesaurus as built | + stipend-hours fix |
|---|---|---|---|
| Right chief executive (126 filings) | 79.4% | 80.2% | **81.7%** |
| CEO precision / recall | 74.6 / 75.8% | 78.3 / 75.8% | 80.0 / 77.4% |
| Lodge | 68.8% | 81.2% | 87.5% |
| Veterans post | 93.8% | 87.5% | 93.8% |
| Others | unchanged | unchanged | unchanged |

The gain on new organizations is about the same as in-sample: +2.3 points
against +2.5. All of it is in lodges, where stipended secretaries were made
CEO (veterans posts end where they began).
- **Stipend-hours fix.** As first built, the veterans not_ceo row blocked the
  paid full-time secretary-treasurer (40 h/wk, sole employee) of an American
  Legion Auxiliary. The not_ceo rows now apply only under 35 h/wk. The fix
  also let a lodge's full-time paid officer be named. It was found on the
  held-out set, so the last column is no longer fully held out. The
  in-sample score is unchanged by it.
- **BMF codes.** Codes give the same held-out score as inference from the
  name. In-sample they raise CEO precision 87.8 -> 88.3%: a fire company
  whose name has no FIRE DEPARTMENT is typed by NTEE M24.
- **Remaining held-out errors.** These are mostly not type titles:
  - stipended club secretaries and newsletter editors at 20 h/wk named CEO
    (base rule);
  - an unpaid Benedictine college president;
  - a $268k president reporting 1 h/wk, losing to an unpaid chancellor;
  - an IBEW "BMFINSEC" (business manager / financial secretary) the union
    pattern does not match;
  - two-leader ministries.

  None was added to the thesaurus, so the held-out check stays honest.

**On the 2019-2023 sample** (60,520 filings, BMF codes joined; run in
`~/Documents/PARTVII-thes/`, compared with `PARTVII-rules/`):
- **Org type.** 13,393 filings (22%) get a type: 11,712 from codes and 1,681
  inferred. Ministry 3,328, union 3,046, trust 1,379, club 1,351, fraternal
  961, fire 806, university 683, coop 540, veterans 521, cemetery 401,
  orchestra 377.
- **CEO person.** 417 filings (0.7%) change who is the CEO, and 112 get a
  thesaurus CEO:
  - among filings that pay anyone, by type: university presidents 45, club
    general managers 28, union business managers 20, fire chiefs 5, co-op
    general managers 3, pastors 2, adjutants 1;
  - the rest are unpaid pastors and chiefs.
- **Role.** 611 of 668,168 people change role. Most go CEO -> OFFICER (204)
  or CEO -> BOARD (163).
  - Lodge secretaries, treasurers and recorders lose the CEO: about 140.
  - Others lose the CEO to the type's leader: a university's CIO and football
    coaches give way to the president, a club's superintendent and COO to
    the general manager.
- **CEO named, filings that pay anyone:**
  - fraternal 43.4% -> 19.0%;
  - veterans 48.5% -> 38.6%;
  - fire 30.3% -> 28.9%;
  - other types and untyped filings unchanged.

**Regression and tests.** The reference is rebuilt: md5 `54100c86...`, 4,125
x 114 (adds `org.type` and `org.type.source`). On the demo, 3 CEO picks
change:
- a temple's vice president no longer wins a rule 7 tie;
- a pension fund's administrator replaces a pay-imputed real-estate manager.

279 tests pass, 34 of them new (`test-org-type.R`).

**Open:**
- the 45 held-out disagreements await a decision, like the 193 of F-031;
- union abbreviations (BM/FS, BMFINSEC);
- unpaid religious presidents of colleges;
- a minimum gap for pay ties in rule 4.

### F-034 A university president outranks a paid chancellor (done)

**The bug.** The university entry of the CEO thesaurus (F-033) outranks
CHANCELLOR, but step 07's `replace_ceo()` rewrites a paid CHANCELLOR to the
title CEO before step 09 runs. The outranks check read `title.v7`, so it
never saw CHANCELLOR: a paid chancellor stayed the designated CEO over a
paid president. Found while writing the Identifying CEOs article.

**The fix** (`resolve_roles()`, `th_apply()`). The outranks check also reads
the title before the C-suite fixes (`title.v6`). Because the rewrite rests on
pay, a title matched only there is outranked only by a holder paid at least
as much. As first written, without the pay condition, the fix also made a
campus president outrank a system chancellor paid $595k (Ottawa University)
and changed Life University's CEO; the pay condition keeps both chancellors.

**Effect:**

| Measure | F-033 | F-034 |
|---|---|---|
| F-031 set: right chief executive (750 filings) | 87.6% | **88.1%** |
| F-031: CEO precision / recall (people) | 88.3 / 88.1% | 89.1 / 88.9% |
| F-031: university | 82% | 90% |
| Held-out set (126 filings) | 81.7% | 81.7% |

- The gain is one organization, Waynesburg University, in four years: the
  president ($355-367k) is the CEO, not the chancellor ($262-268k).
- On the 2019-2023 sample, 7 filings have a paid chancellor rewritten to CEO,
  4 of them typed university. One changes: Abilene Christian University,
  where a $620k president replaces a $23k chancellor.
- The demo regression reference is unchanged (md5 `54100c86...`). 285 tests
  pass, 1 new (`test-org-type.R`).

### F-035 Which Claude model labels the CEO / board panel well enough? (done)

**Question.** How well do Claude models of different sizes label board
members, CEOs and CEO transitions, and what is the cheapest one before
quality drops? (`data-dev/NEXT-PLAN.md` item 4.)

**Design** (`29-model-eval.R`):
- **Task.** The F-031 panel: 150 organizations x 2019-2023, 750 filings,
  9,297 rows in the 25 blind batches.
- **Models.** Haiku 5.5, Sonnet 5.5, Opus 5.5 and Fable 5.1. Each labeled
  every batch as a subagent with the same guide and prompt as the F-031
  labelers, three batches per agent. They worked from a copy of the guide and
  case files outside the repository, so they could not see any labels.
- **Reference.** The consensus labels: 9,104 rows both F-031 labelers agreed
  on. Filing-level and transition measures use the 606 "clean" filings with
  no undecided disagreement.
- **Overlap rule.** An outgoing and an incoming CEO on the same return both
  count as the CEO (guide rule 9, NEXT-PLAN.md).
- **Baseline.** Step 09, at no model cost.

| Measure | Step 09 | Haiku 5.5 | Sonnet 5.5 | Opus 5.5 | Fable 5.1 |
|---|---|---|---|---|---|
| Role accuracy (rows) | 95.0 | 94.9 | 98.2 | **99.7** | 98.8 |
| Board seats: precision / recall | 99.3 / 97.2 | 99.9 / 94.9 | 99.9 / 98.7 | 99.8 / **99.9** | 99.0 / 99.6 |
| Board role right | 98.7 | 98.8 | **99.4** | 99.3 | 99.3 |
| CEO flag: precision / recall | 89.1 / 88.9 | 92.3 / 92.3 | 94.1 / 97.4 | **97.6** / 97.2 | 96.5 / **98.8** |
| Filings with the right set of CEOs (606) | 88.0 | 89.9 | 94.6 | 96.2 | **97.7** |
| ... of which no CEO, right | 93.6 | 90.1 | 91.6 | 96.1 | **96.6** |
| Transition filings with both CEOs (26) | 76.9 | 92.3 | 92.3 | 92.3 | 92.3 |
| CEO transitions (75 of 469 year pairs): precision / recall | 70.5 / 89.3 | 87.8 / 86.7 | 91.8 / 89.3 | **97.3 / 96.0** | **97.3 / 96.0** |
| Year pairs fully right | 84.2 | 88.1 | 93.6 | 95.9 | **97.2** |

**Cost.** Each model processed 1.6-2.1 million tokens across 9 agents.

| Model | Price per million tokens, input / output | Estimated cost, 750 filings | Per 1,000 filings | Wall time, agent-minutes |
|---|---|---|---|---|
| Haiku 5.5 | $0.10 / $0.50 | $0.25 | $0.33 | 54 |
| Sonnet 5.5 | $2 / $10 | $4.09 | $5.45 | 39 |
| Opus 5.5 | $4 / $20 | $8.05 | $10.73 | 44 |
| Fable 5.1 | $10 / $50 | $21.02 | $28.03 | 66 |

Costs are rough. Output is estimated from the CSVs written (about 4
characters a token); hidden thinking tokens are billed as output but not
counted, and cache reads are billed lower. The ratios between models hold
better than the levels.

**Reading.**
- **Haiku is no better than step 09.** CEOs per filing: 89.9 against 88.0.
  It finds fewer board seats (recall 94.9) and is weakest in veterans posts
  (74%) and lodges (77%). Not usable unsupervised for board and CEO labels.
- **Sonnet is the cheapest acceptable model.**
  - It gets 94.6% of filings and catches transitions at 92 / 89.
  - It is weak where judgment matters: multi-CEO systems 82%, lodges 77%,
    veterans posts 84%.
- **Opus is the best value.**
  - It is twice Sonnet's price and closes most of the gap to Fable: 96.2% of
    filings, transitions 97 / 96.
  - It has the highest role accuracy, 99.7%.
- **Fable is the most accurate on CEOs** (97.7%), at 2.6 times Opus's cost.
  - It ties Opus on transitions.
  - It is the only model at 100% in multi-CEO systems.

**Caveats.**
- **The reference labels came from two agents of a single model family.**
  This may favor that family, Opus in particular.
- **The 193 undecided disagreement rows are excluded.** They are the hardest
  cases, so every score here is optimistic.
- **Some misses may be label errors.**
  - In lodge O054, all four models make the paid lodge secretary the CEO
    every year, where the labels (and step 09) name none.
  - In trade association O107, Opus and Fable name no CEO in any year, where
    the labels have two (a 2021 transition).

  Both belong in the disagreement review (NEXT-PLAN.md item 1).
- **Some agents listed their own output folder** (one Haiku agent, two Sonnet
  agents) despite the instruction. No agent opened another model's or the
  reference labels.

Raw labels: `PARTVII_DIR/model-eval/<model>/batch-NN.csv`. Results:
`panel-results/model-eval-{summary,by-stratum,usage,cost}.csv`.

### F-036 Roles across 15 years: the full synthid panel, TY2010-2024 (done)

**Why.** The cross-time checks in F-026 cover 6,027 organizations over
2019-2023. The synthid build of efile v3.1 links every Part VII filer's
people across TY2010-2024 (`s3://nccs-efile/dev/synthid/partvii-v3_1/`,
readable without credentials). This repeats the F-026 checks on all of it and
saves the inconsistent cases for triangulation.

**Data** (`31-longpanel-crosstime.R`, 18 min on 10 workers):
- 98 of 100 EIN buckets: 57.2 million person-years, 775,266 organizations,
  15.0 million people linked within an organization by synthid `EMP_ID`.
- Buckets 14 and 97 are not linked. Each holds one group return too large for
  the linker (Hadassah; Kappa Kappa Gamma), about 2% of organizations.
- The roles are those stored in the build: titleclassifier `1ffb8af`. Step 09
  has changed once since then (F-034, a narrow university rule).

**Coverage.**
- 86,828 organizations file all 15 years; 291,300 file 10 or more.
- 3.3 million people are seen in more than 5 years, and 660,000 people were
  ever CEO.

**1. Role stability.** The 2019-2023 numbers reproduce F-026, and the rates
hardly move across the 15 years. Year-to-year agreement is 98.0-98.4% in
every year.

| Role | Pairs | Same role next year | 2019-23 only |
|---|---|---|---|
| BOARD | 35.7M | 99.3% | 99.3% |
| CEO | 2.04M | 92.9% | 92.8% |
| OFFICER | 1.69M | 88.2% | 88.0% |
| STAFF | 597k | 87.5% | 87.5% |
| MANAGER | 263k | 86.7% | 86.4% |
| PROFESSIONAL | 186k | 93.8% | 93.2% |

- **A form switch costs about 3 points:** 95.0-95.3% across a 990-EZ <-> 990
  switch, against 98.2-98.6% within a form.
- **Most flips keep the title.** BOARD <-> OFFICER, BOARD <-> CEO and
  CEO -> BOARD are each about 0.2-0.3% of pairs, and 50-66% of them have the
  same standardized title in both years. The role changed but the title did
  not: the checkboxes, the pay or the field of rivals moved the call.

**2. CEO continuity.** The same CEO the next year in 90.8-92.1% of
organization-year pairs, steady over 2010-2024. About 2.5% of pairs have a
CEO one year and none the next, and the same share the reverse.

**Successions** (year pairs where no CEO carries over: 176,705 incoming and
177,950 outgoing CEOs):

| Incoming CEO, the year before | Share | Outgoing CEO, the year after | Share |
|---|---|---|---|
| new to the filing | 51% | gone from the filing | 58% |
| BOARD | 21% | BOARD | 17% |
| OFFICER | 19% | OFFICER | 15% |
| returning after a gap | 4% | back in a later year | 4% |

A fifth of new CEOs were on the board the year before, and a sixth of
outgoing CEOs stay on it. Some of these are real (a board chair steps in), and
some are the BOARD <-> CEO misreads below.

**3. Cases for triangulation** (`PARTVII_DIR/longpanel/`):
- **Blips:** a role that changes for one year and changes back
  (A -> B -> A in three consecutive years). 94,627 cases in all. The CEO ones:
  - BOARD -> CEO -> BOARD: 17,629, 66% with the same title all three years;
  - CEO -> BOARD -> CEO: 13,710, 74% same title;
  - OFFICER -> CEO -> OFFICER: 6,759, 76% same title.

  A one-year role change under an unchanged title is the strongest single sign
  of a classifier error.
- **Dissent:** people seen in 3+ years who hold one role in at least two
  thirds of them. Share of their person-years that disagree:

  | Role in the year | Dissent |
  |---|---|
  | BOARD | 0.3% |
  | CEO, designated by title | 2.1% |
  | CEO, thesaurus | 6.3% |
  | CEO, co-CEO | 6.0% |
  | CEO, imputed (top paid) | 10.1% |
  | CEO, model (990-EZ) | 11.9% |
  | CEO, interim | 36.5% |
  | OFFICER / MANAGER / STAFF | 9.0% / 9.8% / 13.4% |

  Inferred CEOs (imputed or model) disagree with the person's long-run role
  five times as often as designated ones. That is where CEO precision is lost
  (F-031, F-035). Interim CEOs are expected to disagree.
- **Skips:** 969,565 person-pairs seen in t-1 and t+1 but not t. In 59%
  the organization did not file in t. Where it did (334k board pairs, 6,195
  CEO pairs), either the filer left the person off or the linker missed the
  match.

Results: `panel-results/longpanel-*.csv`. Cases:
`PARTVII_DIR/longpanel/{blips,dissent,persons}/bucket=NN.parquet`.

### F-037 A 15-year testing panel for the refinement lab (built)

**Why.** The refinement lab (`data-dev/REFINEMENT-LAB-FRAMEWORK.md`, design in
`data-dev/refinement-lab/`) needs a fixed set of organizations followed over
time. It also needs a recorded sample design, so population metrics can be
re-weighted, and folds and a holdout split by organization. This extends the
2019-2023 calibration sample (F-025) to TY2010-2024 on the synthid build
(F-036).

**Build** (`32-lab-panel.R`, 10 min on 10 workers).
- **Frame:** 775,266 organizations in the 98 linked buckets. 39,414 are
  excluded because they trained or labeled the current rules: the
  calibration sample (34,705), the switch set (4,313), the CEO sample (145),
  the CEO holdout (61) and gold v2 (238). That leaves 735,852.
- **Components** (seed 2026):

  | Component | Orgs | Eligible | Design |
  |---|---|---|---|
  | core | 2,092 | 266,828 filing 10+ years | form profile x median expense size x median paid people (55 cells), sqrt allocation, floor 10 |
  | orgtype | 330 | 79,121 filing 5+ years | 30 per CEO-thesaurus type |
  | unstable | 300 | 102,805 filing 5+ years | 150 with a CEO A-B-A blip, 150 with a CEO-related dissent (F-036) |
  | archetype | 200 | 17,127 filing 5+ years, not 990-EZ only | 40 each: hospital, clinic, college / university, performing arts, museum (F-038) |
  | ceoregime | 200 | 85,723 filing 5+ years | 50 each: multiple CEOs in half the years or more (3,898 in the frame), in 3+ years (10,761), sustained one -> zero (30,881), sustained zero -> one (40,183) |
  | random | 400 | 735,852 | simple random sample: the pure random stream |
  | legacy | 443 | the labeled sets | taken whole, purposive, no weight (labels option c) |

  Each probability component records the organization's inclusion
  probability, combined across components as pi = 1 - prod(1 - p_k), with
  weight 1 / pi. The weights sum to 719,587, against a frame of 735,852.
  The 2% gap comes from treating overlapping stratified draws as
  independent.
- **Split by organization:**
  - a locked holdout of 832 organizations (9,937 filings), which includes
    the 61 F-031 held-out organizations;
  - 5 folds of 615-637 organizations each;
  - no organization's years fall on both sides.
- **Round-0 labels:** 200 filings, one per organization, from the random
  component, 40 of them in the holdout. Each carries its labeling probability
  (`label-round0.csv`).

**The panel:**
- 3,957 organizations, 47,538 filings, 595,839 person-years and 623,703
  person-title rows, with every titleclassifier column.
- 135,408 people linked by EMP_ID (every row linked); in the first draw,
  37% were seen in 5+ years.
- 3,298 organizations span 10-15 years.
- Form profile: 2,424 file only the 990, 664 only the 990-EZ, and 869
  switch.
- Step 09 roles in the first draw (3,560 organizations; one row per person): BOARD 437,945, OFFICER 31,347, CEO
  25,095, STAFF 14,492, MANAGER 5,576, PROFESSIONAL 4,582.

**Not yet in the panel:** labels for the round-0 draw. (The archetype and
CEO-regime oversamples were added in a second draw; the first draw's log is
`PARTVII_DIR/lab-panel-run-v1.log`.)

Files: `PARTVII_DIR/lab-panel/{orgs.csv, filings.parquet, people.parquet,
classified.parquet, label-round0.csv}`; allocation in `lab-panel-cells.csv`.

### F-038 Where the chief executive is not the top earner (done)

**Question.** Step 09 imputes a CEO from pay when no title names one. That
assumption fails in some organizations: universities, hospitals, orchestras.
How often, and who out-earns the CEO?

**Data** (`33-ceo-pay-rank.R`, full synthid panel TY2010-2024):
- 1,263,784 full-990 filings where step 09 names a paid CEO *from the title*
  (designated or co-CEO).
- Imputed CEOs are left out, because they are top paid by construction.
- The archetype comes from the NTEE code; 24% of these filings have none
  usable.

| Archetype | Filings | CEO not top paid | Pay ratio, top / CEO (median) | People above the CEO (median) |
|---|---|---|---|---|
| hospital | 34,243 | **56.4%** | 2.36 | 5 |
| clinic / health service | 23,564 | 40.7% | 1.56 | 3 |
| college / university | 5,607 | 30.5% | 1.94 | 2 |
| other health | 108,858 | 20.3% | 1.71 | 2 |
| performing arts | 17,890 | 15.0% | 1.34 | 1 |
| religious | 24,618 | 11.8% | 1.51 | 1 |
| foundation | 18,747 | 10.5% | 1.61 | 1 |
| human services | 178,738 | 9.3% | 1.45 | 1 |
| school | 61,033 | 9.1% | 1.32 | 1 |
| museum | 14,868 | **5.2%** | 1.62 | 1 |

**Who out-earns the CEO** (`panel-results/ceo-pay-rank-outearners.csv`):
- **Hospitals:** DOCTOR 41%, unmapped titles 17% (mostly clinical),
  BOARD MEMBER 11%, MEDICAL DIRECTOR 3%.
- **Clinics:** DOCTOR 38%, MEDICAL DIRECTOR 15%, CMO 6%.
- **Universities:** unmapped 23%, **BOARD PRESIDENT 21%**, BOARD MEMBER 18%,
  CFO 4%, DEAN 3%, COACH 2%. A paid "board president" out-earning the
  designated CEO at a university is most likely the university's president,
  its chief executive, read as a board seat (compare F-034).
- **Performing arts:** ARTISTIC DIRECTOR 42%, MUSIC DIRECTOR 17%.
- **Religious:** BOARD PRESIDENT 22%, BOARD MEMBER 15%.
- **Board titles appear among the out-earners almost everywhere**
  (12-21% outside health). These are working boards or exec titles
  misread as board seats, and are worth a review flag.

**Reading.**
- **Pay is a poor CEO signal in health care and higher education.** There
  the imputation rule needs to rank among administrators (leaving out
  clinical, academic and artistic titles), or the organization type needs
  its own route.
- **Museums are not hard on pay.** Their difficulty, if any, is title
  meaning (the museum's director vs a director of collections). That calls
  for title features, not pay features.
- These rates feed the refinement lab's archetype features and candidate
  rules R34-R39 (`data-dev/refinement-lab/`).

Results: `panel-results/ceo-pay-rank-{archetype,ntee,outearners}.csv`.

### F-039 Calibrating on the organization's timeline (done)

**Why.** Section 14 of the lab design makes consistency within each
organization's timeline the main measure of the labeling system, for as long
as labels are few. `34-timeline-consistency.R` scores the lab panel (F-037) on
several dimensions:
- the CEO regime;
- CEO and board agreement with each person's long-run role, taken from their
  other years;
- title stability;
- churn;
- pay volatility.

It then checks those scores against the hand labels of the legacy
organizations. Roles are step 09's, from the synthid build.

**CEO regimes** (probability components, weighted to the population):

| Regime | Orgs | Weighted % | Years with a CEO | Same CEO next year |
|---|---|---|---|---|
| zero | 1,161 | 55.6 | 0.5% | - |
| one (transition years allowed) | 965 | 23.1 | 99.2% | 93.8% |
| zero -> one | 327 | 7.9 | 55.7% | 86.4% |
| one -> zero | 244 | 6.1 | 48.1% | 84.4% |
| unstable | 317 | 6.0 | 55.2% | 91.6% |
| one -> multiple, multiple -> one | 48 | 0.6 | 99% | 90-96% |

Most of the weighted population has no CEO in any year: small, board-run
organizations. Unstable timelines (three or more regime changes) have 2.6
extra-CEO years per 100, against 0.16 in the stable "one" regime. Each
regime's timeline goes to review as a unit.

**Dimensions** (weighted):

| Measure | % |
|---|---|
| Same CEO next year | 91.3 |
| CEO-years that agree with the person's long-run role | 74.3 |
| Board seats kept the next year | 98.5 |
| Board seats that agree with the long-run role | 97.3 |
| Board seats likely missed / likely spurious | 0.73 / 0.56 |
| New people each year (churn) | 15.7 |

- **CEO agreement is lowest for form switchers** (43-65% across size bands,
  against 67-86% for 990-only filers). The 990-EZ years flip the label,
  which matches F-036.
- **Titles.** For each title, how often it is kept the next year, and how
  often the role stays the same when it is:

  | Title | Title kept | Role kept when title kept |
  |---|---|---|
  | CEO | 94.3% | 99.5% |
  | EXECUTIVE DIRECTOR | 95.5% | 97.6% |
  | BOARD PRESIDENT | 88.3% | 96.8% |
  | CFO | 92.4% | 97.2% |

  The worst roles under an unchanged title:

  | Title | Role kept when title kept |
  |---|---|
  | BUSINESS MANAGER | 86.7% |
  | ADMINISTRATOR | 87.9% |
  | FIRE CHIEF | 90.1% |
  | ASSISTANT SECRETARY | 91.4% |
  | GENERAL MANAGER | 91.3% |

  These are where step 09 is most unstable for the same title, and where the
  role classifier should look next.
- **Pay volatility.** A doubled or halved pay, or a move between paid and
  unpaid, comes with a role change far more often than steady pay does:

  | Role | Role change with a pay jump | Role change with steady pay |
  |---|---|---|
  | CEO | 27.8% | 5.5% |
  | OFFICER | 24.6% | 7.9% |
  | STAFF | 34.3% | 10.1% |

  The pay jump is a strong cross-time feature.

**Is consistency a good proxy for accuracy?**
- **Coverage of the check:** 10,448 labeled rows, 94.6% matched to the panel
  by filing and name, covering 205 labeled organizations.
- **By organization: yes.**

  | Consistency tertile | CEO right | Board recall | Board precision |
  |---|---|---|---|
  | least consistent | 71.9% | 89.5% | 95.1% |
  | middle | 92.9% | 97.1% | 99.5% |
  | most consistent | 95.9% | 96.5% | 98.0% |

  Spearman correlations: 0.39 with CEO accuracy and 0.46 with board recall.
  Ranking organizations by consistency puts most of the errors in the bottom
  third.
- **By filing: the error signatures catch the mild errors more than the bad
  ones.**

  | Error type | Labeled filings | Flagged by a signature |
  |---|---|---|
  | extra CEO | 12 | 33% |
  | swap | 23 | 22% |
  | miss | 39 | 8% |
  | correct | 743 | 1-3.4% |

  Most swaps are consistent across years: the wrong person is named every
  year. A timeline check cannot see a steady mistake. This is the
  hard-to-detect error ranked worst in section 14. The timeline protects
  against blips and transitions, not swaps. Swaps need the cross-section
  evidence (pay rank, title against archetype, F-038), plus review sampled on
  swap risk.

**Names that are not people.** peopleparser 0.2.8 `classify_names()` (trained
on Part VII names) labels the lab panel's 519,037 person-years:
- **organisation:** 613 rows in 78 organizations. 27 are labeled CEO, for
  example `Mighty Consulting LLC` and `VA VETERINARY MEDICAL ASSOC`.
- **placeholder:** 245 rows (VACANT, NONE, SEE SCHEDULE O). None are labeled
  CEO; 209 are labeled BOARD.
- **several people:** 19; **organisation followed by a person:** 10.

These are features `name_type`, `org_score` and `is_placeholder`, with rule
R41 (never CEO). **Data note:** in 209 lab-panel organizations (6,946 rows,
mostly 2014-2023), `name.raw` is blank while `name` and the first and last
names are filled. Use `name` when `name.raw` is blank.

Rerun on the second draw (3,957 organizations, F-037), the weighted dimensions
move by 0.5 points or less; the pure "multiple" regime appears (6
organizations, 0.1% weighted).

Outputs: `panel-results/timeline-{regimes, dimensions,
dimensions-by-stratum, titles, pay-volatility, proxy-catch,
proxy-tertiles}.csv`, and `PARTVII_DIR/lab-panel/timeline-orgs.csv` (one row
per organization, worst first: a review queue).

### F-040 One -> zero timelines, multiple CEOs, and three cross-time signals (done)

`35-regime-diagnostics.R`, on the second lab-panel draw (F-037). Roles are
step 09's.

**How far to trust one -> zero.** 351 organizations (310 outside legacy).
The median timeline has 4 CEO-less years after the last CEO year. Each case
gets the first explanation that fits:

| Explanation | Orgs | Weighted % | Read |
|---|---|---|---|
| last CEO still listed, same title | 111 | 36.3 | label flip, not a change |
| nobody paid | 89 | 28.7 | plausibly real: became volunteer-run |
| last CEO still listed, new title | 52 | 15.8 | plausible: moved to the board, emeritus |
| moved to the 990-EZ | 32 | 10.7 | suspect: the EZ years carry little CEO evidence |
| unlabeled paid executive title | 15 | 7.2 | likely a missed CEO |
| other | 11 | 1.2 | |

So about 45% are plausibly real and about 55% are suspect.
- **The biggest group is a BOARD PRESIDENT** labeled CEO in some years and
  BOARD in others, with the same person and title. That is 219 person-years
  in about 56 organizations, on both forms. Either the earlier CEO years
  impute a CEO to a board-run organization, or the later years miss one. The
  timeline says the same person did the same job.
- **EXECUTIVE DIRECTOR then labeled BOARD** (41 person-years, 7
  organizations) is almost surely a miss.
- **Bottom line:** treat one -> zero as a review regime, not a fact. Resolve
  same-person, same-title flips to one label across the timeline, which
  label to decide by pay and hours.

**Multiple CEOs.**
- **A stable multiple-CEO type exists but is rare.**
  - Frame, 5+ years: 3,898 organizations with 2+ CEOs in at least half
    their years, 0.6%.
  - Panel: 6 organizations with multiple CEOs in every year, 0.1% weighted.
  - Where it exists it is real co-leadership: the same pair the next year
    94% of the time.
- **Elsewhere, multiple CEOs are mostly transitions.** Inside a "one"
  timeline, the same pair recurs only 27% of the time.
- **By title pair:**

  | Pair | Org-years | Same pair next year | Read |
  |---|---|---|---|
  | CEO + EXECUTIVE DIRECTOR | 509 | 58% | a system CEO + program ED, or a retitling |
  | CEO + PRINCIPAL | 71 | 47% | schools: the extra-leader error (section 14 rank 3) |
  | BOARD PRESIDENT + EXECUTIVE DIRECTOR | 48 | 60% | 50% all paid: the chair is often unpaid, a swap / extra risk |
  | CEO + SVP, CEO + COO | 58 | 41-42% | 94-96% paid: officer promoted to CEO |

**Signal: an executive title disappears (R43).**
- Across org-years with a CEO the year before:
  - the CEO title is kept 94.4% of the time;
  - it is lost with the same CEO retitled 2.0%;
  - it is lost with a new CEO person 1.4%;
  - it is lost with no CEO named 2.1%.
- In successions (a new person named CEO), the old CEO title is gone 15.3%
  of the time, against 4.6% in other years.
- So the signal is three times as common at a succession, but most
  successions keep the title. Use it as a feature and a review trigger,
  not a veto.
- "Title lost, no CEO named" (507 org-years) is a direct miss candidate.

**Signal: pay or hours flip under a stable title (R44).** These are people
with the same single title for three years running. Pay or hours shift in
the third year. Step 09 then changes the role:

| Third year | Person-years | Role changes |
|---|---|---|
| nothing changes | 266,158 | 0.8% |
| pay flips only | 4,473 | 14.9% |
| hours cross full time (or 20+ h) only | 1,572 | 13.7-15.2% |
| pay and hours both | 238 | 51-52% |

- Most role changes on a pay flip run between CEO and BOARD: 177 CEO ->
  BOARD when pay stops, and 109 BOARD -> CEO when pay starts. The label
  follows pay while the title stays put.
- **R44 as designed** keeps the role on one signal and accepts a change
  when two agree. It would act on about 900 role changes per 270,000
  stable person-years in the panel.

**Schedule O does not reliably restore Part VII.**
- **The sample:** 200 lab-panel filings whose Part VII points elsewhere
  (`SO-P00-T99-SUPPLEMENTAL-INFO`).
  - All 200 have a Schedule O.
  - Only 24 have an entry referenced to Part VII.
- **Title pointers** ("TRUSTEE (SEE SCHEDULE O)", 117 filings) lose nothing.
  Their Schedule O explains hours or pay, for example that the ED is paid by
  a university, not by this organization.
- **Name pointers** (83 filings) leave people out of Part VII. About 1 in 6
  has the list in Schedule O. Most of those are one preparer's template:
  "See Supplemental Information", with names and titles run together and
  all unpaid. The rest point to PDF attachments that the e-file data does
  not hold:
  - "SEE ATTACHMENT 1";
  - "See Attached Sheet";
  - "SEE SCHEDULE JO SALARY DISCLOSURE - PGS 34 & 38".

  These are features `p7_pointer` and `p7_incomplete`, with rule R48:
  has-CEO not available, left out of the miss counts.

Outputs: `panel-results/regime-{one-to-zero, multiple-titles}.csv`,
`signal-{exec-title-lost, pay-onset, hours-shift}.csv`.

### F-041 Model 0: the baseline the lab must beat (done)

**What.** `lab-eval-helpers.R` is the lab's evaluator. Every model is scored
by the same code: the CEO task per filing with section-14 severity
weights, precision by decision path against the 99% auto-accept target,
board recall and precision, row-level role agreement, and the timeline
consistency of F-039. `37-baseline-eval.R` scores today's step 09 ("model 0")
on the **development folds only**. The locked holdout is scored only with
the `holdout` argument, for certification.

**The CEO task** (ceo-sample: 605 filings, 121 organizations in the folds;
all the ceo-holdout organizations sit in the locked holdout):

| Measure | Value |
|---|---|
| Filings with the CEO right | 88.1% (org-cluster bootstrap 83.1-92.6) |
| Swaps / misses / extras / CEO in a board-run org | 17 / 26 / 9 / 20 |
| Severity loss per 100 filings | 28.8 |

**Nothing auto-accepts yet.**

| Decision path | Named | Precision | Wilson lower bound |
|---|---|---|---|
| designated | 180 | 93.9% | 89.4% |
| imputed | 110 | 80.9% | 72.6% |
| co-ceo | 53 | 79.2% | 66.5% |
| thesaurus | 20 | 100% | 83.9% |
| model (990-EZ) | 18 | 77.8% | 54.8% |

No path reaches 99%, so at the 1-in-100 tolerance every CEO call would go
to review today. The thesaurus path is perfect on 20 calls, but proving 99%
takes about 300 clean calls. The lab's first job is to find regions where
precision is 99%+, for example designated CEOs with a matching pay rank,
and to grow the labels needed to prove them.

**Board and roles:**
- **Board** recall is 97.1% and precision 99.1%. A DUAL label (a board member
  who is also the CEO) counts as a board seat.
- **Role agreement** is 94.6% on the ceo-sample rows and 88.9% on gold-v2
  (217 rows).
- **The weakest class is MANAGER:**

  | Labeled | Rows | Called STAFF | Called OFFICER | Called MANAGER |
  |---|---|---|---|---|
  | MANAGER | 153 | 54 | 43 | 41 |

- **DUAL rows are split:** 63 called CEO, 47 called BOARD.

**Timeline consistency** (folds, weighted):

| Measure | % |
|---|---|
| Same CEO next year | 91.5 |
| CEO-years agreeing with the long-run role | 74.2 |
| Board seats kept the next year | 98.6 |
| Board seats agreeing with the long-run role | 97.3 |

Swaps run 1.9 per 100 CEO pairs, and CEO blips 0.83 per 100 org-years.

**Caveat.** The legacy labels cover 2019-2023 only. Model 0's accuracy on
2010-18 and on 990-EZ-only organizations is unknown until round-0 is
labeled.

**Also in this step:**
- **Round-0 is now drawn by panel** (`36-label-round0.R`): 200 random-stream
  organizations, 40 of them in the holdout. Every year is labeled: 1,560
  filings and 16,050 person-years. Estimates cluster by organization.
- **`resolve_roles(diagnostics = TRUE)`** adds step 09's intermediate CEO
  evidence and the role model's class probabilities as `diag.*` columns.
  `predict_roles(prob = TRUE)` returns the probabilities. The regression check
  passes, and the roles are identical with and without the switch.

### F-042 Round-0 labels: 200 whole timelines, and model 0 on them (done)

`38-round0-cases.R` writes blind case files for the 200 round-0 timelines
(F-041): one row per Part VII line, every year, 16,050 rows in 57 batches.
`39-round0-compare.R` runs the tiered review, and `40-round0-score.R` scores
a model against the result. The labeling workspace is
`PARTVII_DIR/round0-labeling/`, and the outputs are in `PARTVII_DIR/round0/`:
`consensus.csv`, `human-queue.csv` and `human-queue-by-org.csv`.

**Tiered review:**
- **Tier 1:** two blind labelers, A (Opus 5.5) and B (Sonnet 5.5), each
  label every row from the F-031 guide.
- **Tier 2:** an Opus adjudicator decides the rows where A and B differ, or
  where either was low-confidence. It sees both labels and the case file,
  never step 09.
- **Tier 3:** rows the adjudicator could not settle from the guide go to a
  human. The human's policy decisions are in `41-round0-human.R`, which
  writes `round0-labeling/adjudication/human-decisions.csv`; `assemble`
  applies it last.
- **Cost:** 34 tier-1 runs and 13 tier-2 runs, about 7M subagent tokens in all.
  Wall time was under an hour.

Before the human decisions, tier 1 held 15,524 rows (96.7%), tier 2 393
(2.4%) and tier 3 133 (0.8%). The decisions also relabel 51 settled rows that
the revised CEO rule changes (tier 4), so the final split is:

| | Rows | % |
|---|---|---|
| Tier 1: A and B agree on role, board role and CEO flag | 15,486 | 96.5 |
| Tier 2: settled by the adjudicator | 380 | 2.4 |
| Tier 3: settled by the human | 133 | 0.8 |
| Tier 4: tier 1-2 rows relabeled by the human's policy | 51 | 0.3 |

**Agreement between A and B:**
- 98.4% on role, 98.7% on board role and 99.4% on the CEO flag.
- 94.9% of filings have the same set of CEOs.
- The commonest splits are DUAL vs BOARD (87 rows), BOARD vs OFFICER (31),
  and DUAL vs CEO (28). Each is a boundary between a board seat and a paid
  job, not a disagreement about who leads.

**The 133 open rows came down to five policy questions.** The human
decided them on 2026-12-13:
- **A. Who is the CEO of a small organization (30 rows): by title, not
  hours.**
  - A person titled CEO, President & CEO or executive director is the CEO
    whatever their pay or hours, when no one else in the filing is the CEO.
    This excludes the head of another organization (rule 8) and a branch or
    function ED.
  - A treasurer, secretary or VP is not made CEO by hours or pay. Where the
    labels did that, the president is the CEO. The human's reasoning: in
    small nonprofits the founder or president often works unpaid and keeps
    leading strategy and fundraising. The first paid person is more like a
    COO or bookkeeper, paid for a skill rather than for being in charge.
  - This reverses rule 7's 35 h/wk bar for titled executives. It also
    reverses the guide's line that "a title alone is never enough".
  - **Rows changed:**
    - R093: the VP & treasurer loses the CEO flag, and the president is CEO
      for 2010-24.
    - R050 2017-21 and R129 2022-24: the paid treasurer loses the flag, and
      the president is CEO.
    - R059 and R192: the titled ED / CEO becomes CEO.
    - R170: the POA trustee is a board member.
    - R019 2024: the former ED gets no CEO flag.
  - **Settled rows relabeled (tier 4):** the unpaid "President & CEO" / "CEO"
    in R099, R111, R193 and R198. These were model 0's "CEO in a board-run
    organization" errors.
  - **Left out:** R051 2022, where the board president is titled "President
    & CEO" beside an ED who is CEO in the surrounding years.
- **B. A local head under a system CEO (R142, 19 rows):** the filing
  organization's own head is the CEO. The system CEO is OFFICER or BOARD.
- **C. Artistic director beside a managing director (R067, 7 rows):**
  co-CEOs.
- **D. Board role names (57 rows):**
  - A president-elect is VICE CHAIR.
  - A president listed beside a separate chairperson (R034) is MEMBER.
  - Otherwise the adjudicator's defaults stand:
    - fraternity No. III / IV = secretary / treasurer;
    - rear commodore = VICE CHAIR;
    - squad captain = CHAIR;
    - co-chairman = CHAIR.
- **E. Paid job vs board seat (20 rows):** the adjudicator's defaults.

**Known label gaps:**
- **R062 2019-20:** Treece is listed twice in one filing. The adjudicator made
  his manager row DUAL with the CEO flag, but his VP row was not queued.
- **Same person listed twice in one filing (R104):** CEOs are scored as
  persons within a filing, so these rows do not create errors.

**Model 0 against round-0** (folds: 160 timelines, 1,236 filings; every row
matched by OBJECTID + TABLE_ID). Round-0 is an equal-probability draw from
the random stream, so the weighted and unweighted numbers are the same.

| | Final labels | Before the human decisions (open rows excluded) |
|---|---|---|
| CEO right | 89.2% (84.4-93.2) | 90.1% (85.9-93.5) |
| Swaps | 32 | 20 |
| Misses | 69 | 49 |
| Extras | 23 | 19 |
| CEO in a board-run organization | 10 | 31 |
| Loss per 100 filings | 31.6 | 22.4 |

The 89.2% is close to the legacy estimate (88.1%, F-041), but the errors are
a different mix.
- **The title rule shifts the loss.** It turns 24 low-weight board-run errors
  into labeled CEOs that model 0 does find. But it also adds misses and swaps
  where model 0 names the paid treasurer and not the president (R050, R093,
  R129). Loss rises from 28.1 to 31.6, because a miss weighs 30 times a
  board-run error.
- **Errors cluster:** 36 of 160 timelines have an error, and 10 timelines
  hold 57% of the 134 error filings. The worst are R093 (15), R104 (11) and
  R142 (9).

| Labeled timeline | Timelines | Filings | CEO right | Loss / 100 |
|---|---|---|---|---|
| zero CEOs | 83 | 508 | 98.4% | 0.2 |
| one CEO | 56 | 500 | 80.8% | 58.0 |
| zero -> one | 16 | 172 | 83.1% | 56.4 |
| one -> zero | 5 | 56 | 98.2% | 5.4 |

**One decision drives most of the loss: President vs board chair.**
- **Misses and swaps:** in these filings, 83 of the 92 labeled CEO rows are
  called BOARD by model 0. They are mostly "President", "Pres/Director" and
  small-organization "Executive Director" rows that the labelers made CEO
  under rule 7 (an unpaid full-time leader) or as the paid president.
- **Board-run errors:** before the human decisions, the same call went the
  other way (R099, R111, R198). An unpaid "President & CEO" at a few hours a
  week was labeled board chair, but model 0 named a CEO. Decision A makes
  these CEOs, so model 0 now gets them right.
- **Zero -> one timelines** are where this bites hardest. The founding
  president runs the organization before any staff title exists.

**By decision path** (precision of a named CEO, as persons):

| Path | Named | Precision | Wilson lower bound |
|---|---|---|---|
| designated | 395 | 97.0% | 94.8% |
| imputed | 105 | 82.9% | 74.5% |
| co-ceo | 71 | 63.4% | 51.8% |
| model (990-EZ) | 44 | 72.7% | 58.2% |

Under the title rule the designated path (an explicit CEO title) is close to
auto-accept, but its lower bound is still below 99%. Before the decisions it
was 91.1%. The co-ceo path is the weakest: 26 of its 71 second CEOs are
wrong. The 990-EZ model path falls from 86.4% to 72.7%, because its
hours-based picks now miss the titled president.

**Board and roles:**
- Board seat recall is 95.4% and precision 99.3%. Board role agreement is
  98.2% where both call the row board.
- Role agreement is 96.9% on tier-1 rows, 65.5% on adjudicated rows and 53.8%
  on human-decided rows. Model 0 struggles exactly where the labelers did.
- **DUAL rows:** of 353, model 0 calls 219 CEO and 122 BOARD.

**Next:**
- **Rules to test first:**
  - President vs chair under the title rule. When no one holds a CEO or ED
    title, who leads: the president, or the paid finance officer? Use
    officer titles, a separate chair in the same filing, and timeline
    continuity (R10/R17 family, rule 7).
  - The co-ceo path.
- **Guide:** the round-0 guide now ends with "Revisions after round 0", which
  states decisions A-D for round 1.

### F-043 Part-time leadership flags (round-0 labels, and in step 09)

`42-round0-flags.R` computes four filing-level flags from the final round-0
labels. It writes `PARTVII_DIR/round0/filing-flags.csv` and
`panel-results/round0-flags.csv`. Definitions are in the script header:
- **`ceo_part_time`:** the CEO works under 35 h/wk and is not the top-paid
  person in the filing.
- **`volunteer_org`:** most staff are unpaid, and most board seats work under
  20 h/wk.
- **`pt_leader`:** either of the above, for the top position (the CEO, or
  else the chair).
- **`board_part_time`:** no one with a board seat, other than the CEO, works
  over 20 h/wk.

| Flag | All 1,560 filings | Filings with a labeled CEO |
|---|---|---|
| ceo_part_time | — | 28.0% |
| volunteer_org | 78.1% | 65.0% |
| pt_leader | 59.6% | 33.8% |
| board_part_time | 91.5% | 86.4% |

**Model 0's CEO accuracy splits sharply on these flags** (folds, filings with
a labeled CEO):

| Flag | Value | Filings | CEO right |
|---|---|---|---|
| board_part_time | FALSE: a non-CEO board member works over 20 h | 81 | 43.2% |
| board_part_time | TRUE | 555 | 85.9% |
| ceo_part_time | TRUE | 173 | 69.9% |
| ceo_part_time | FALSE | 463 | 84.4% |

- **A working board member is the strongest marker.** Most of model 0's
  president-vs-treasurer errors (R050, R093, R129) sit in the 81 filings
  where a board member other than the CEO works over 20 h/wk.
- **Caveat:** `volunteer_org` sees only the staff that Part VII lists.
- **In step 09 (done).** `resolve_roles()` now outputs the four flags as
  `org.ceo.parttime`, `org.volunteer`, `org.leader.parttime` and
  `org.board.parttime`. They are computed from step 09's own roles, pay and
  hours, and no role changes.
  - The regression gate's old 114 columns are cell-for-cell unchanged; the
    reference was re-baselined for the 4 new columns (md5 `90179244...`).
  - Rerun on the 1,560 round-0 filings, step 09's flags agree with the label
    flags in 94-97% of filings
    (`panel-results/round0-flags-step09.csv`):

| Flag | Labels | Step 09 | Agree |
|---|---|---|---|
| ceo_part_time | 14.8% | 10.5% | 94.3% |
| volunteer_org | 78.1% | 75.1% | 94.8% |
| pt_leader | 59.6% | 56.2% | 94.2% |
| board_part_time | 91.5% | 89.5% | 96.6% |

  Step 09 flags fewer part-time CEOs because it misses some of the unpaid
  titled presidents that decision A makes CEO.
- **Next:** test the flags as inputs to the president-vs-chair rule.

### F-044 A staffed-organization threshold for reporting CEO accuracy

In a volunteer-run organization, "CEO" does not mean the same thing. Whether
the president leads or the board runs it together often cannot be told from
the data. These filings are still labeled, trained on and scored. But
`40-round0-score.R` now also reports every CEO figure for **staffed**
filings only.

**Definition** (per filing, from the filing data, so it can be computed at
prediction time):
- **Employees:** the filing reports at least 3, on Part I line 5
  (`F9_01_ACT_GVRN_EMPL_TOT`). A 990-EZ reports no count, so the paid Part
  VII people are counted instead.
- **Full-time:** at least one Part VII person is paid by this organization
  and works 35+ h/wk. Part VII lists only officers and the best paid, so a
  full-time employee below them is not seen.
- **Cache:** the Part I counts are stored in
  `PARTVII_DIR/round0/filing-part1.csv`.

Only 313 of 1,236 fold filings (38 of 160 timelines) are staffed: round-0 is
an equal-probability draw, and most filers are small.

| Model 0, folds | Filings | CEO right | Swaps | Misses | Extras | Board-run | Loss / 100 |
|---|---|---|---|---|---|---|---|
| All | 1,236 | 89.2% (84.4-93.2) | 32 | 69 | 23 | 10 | 31.6 |
| Staffed | 313 | 88.2% (79.3-95.6) | 14 | 1 | 19 | 3 | 29.5 |
| Below the threshold | 923 | 89.5% (84.6-93.5) | 18 | 68 | 4 | 7 | 32.4 |

**The accuracy is about the same, but the errors differ:**
- **Below the threshold**, the errors are misses (68 of 69). They are the
  president-vs-chair calls, where the right answer is often not knowable.
- **In staffed filings**, the errors are extras and swaps. Most extras come
  from the co-ceo path, which names a second CEO beside the real one (61.0%
  precision on staffed filings). Staffed "one CEO" timelines are 91.3% right;
  "zero -> one" timelines are 77.4%.
- **Designated path, staffed filings:** 97.2% precision (213 named), with a
  lower bound of 94.0%.

**Next:** for staffed organizations, tighten the co-ceo path. For the
others, decide how much to invest, given that the answer is often not in
the data.

### F-045 Round-1 draw: 200 timelines weighted toward staffed organizations (drawn; labeled in F-046)

Round-0 has only 38 staffed development timelines (F-044). That is too few
to measure the fixable staffed-organization errors, or to prove a path at
99%. `43-label-round1.R` (seed 2037) draws 200 more organizations, each
labeled in every year it filed, from the lab panel.

**Frame:** 2,657 organizations, excluding the locked holdout, excluded
organizations and round-0.
- **Likely staffed:** $1M+ in expenses, or a median of 3+ paid Part VII
  people (1,065 organizations). 150 drawn, p = 0.141.
- **Other:** 50 drawn, p = 0.031.
- **Weights:** each organization's weight is 1 / (panel pi x p_pick), so
  weighted estimates still describe the panel's population. Scoring uses the
  per-filing staffed rule of F-044, not these strata.

| | Round-0 | Round-1 |
|---|---|---|
| Organizations | 200 (40 holdout) | 200 (folds 1-5 only) |
| Filings | 1,560 | 2,501 |
| Part VII rows | 16,050 | about 38,800 |
| $1M+ in expenses | 37 | 114 |

- **Where the rows come from:** $1M-10M organizations hold 30% of the rows,
  $10M-100M 26% and $100M+ 17%. The largest filing lists 94 people.
- **Expected cost:** about 2.4 times round-0, roughly 17M subagent tokens,
  using the same tiered review. That is about 2-3 hours of wall time at
  round-0's pace.
- **Files:** `PARTVII_DIR/lab-panel/label-round1-orgs.csv` and
  `label-round1-filings.csv`.

### F-046 Round-1 labels, human decisions, and model 0 on them (done)

**Labels.** The 2,501 filings (38,778 rows) of F-045 were labeled with the
round-0 tiered review: two blind labelers (Opus A, Sonnet B, 37 chunks
each), Opus adjudicators on the disagreements, then human policy decisions
(`45-round1-human.R`).
- **Tier 1:** the labelers agreed on 97.2% of rows on all three of role,
  board role and CEO flag. They named the same CEO set in 95.7% of filings.
- **Tier 2:** 14 adjudicators decided 1,271 of the 1,344 disputed rows.
- **Tiers 3 and 4:** the human decided the 73 rows left open. Policy
  relabeled 237 settled rows. No rows are open.

Final tiers: 37,304 rows agreed, 1,164 adjudicated, 73 human, 237 policy.

**Human decisions (2026-12-14), on top of round-0's A to E (F-042):**
- **Parent-system CEO.** When the filer lists no head of its own, the parent
  system's CEO or president listed in the filing is the filer's CEO, even
  when the parent pays them.
  - Rule 8 (head of another organization) applies only when the filer has
    its own head.
  - Rule R in `45` applies this to 7 rows in S184 and S191 that both
    labelers had left without a CEO.
  - S072 2023-24: a system COO who is the only executive listed is the CEO.
- **U: paid officer of a membership organization.** In a union local,
  veterans post, lodge or fair, a paid secretary, treasurer, financial
  secretary, adjutant or business manager who runs the organization is the
  CEO. The unpaid or stipended president beside them is BOARD CHAIR.
  - Applies to S030, S078, S103, S140, S144 and S176.
  - Not applied to S046 and S071, whose presidents are paid comparably.
  - This reverses guide rule 2 ("a treasurer or secretary is never CEO by
    pay") for membership organizations only.
  - It matches how these organizations work. In the building trades the
    financial secretary-treasurer is often also the business manager. The
    Legion's adjutant is the post's administrative officer. Fair statutes
    (Idaho) vest the paid secretary with managerial powers. Union presidents
    are often paid by their employer on release time, which never shows on
    the 990.
- **P.** Executives of the filer or its parent system who hold a board seat
  are DUAL, even when the parent pays them (63 rows).
- **T.** Paid staff with the trustee box are DUAL. Staff can sit on the board
  and may be listed only because of the seat (105 rows; 20+ h/wk). This
  replaces the round-1 convention that paid physicians and teachers with a
  seat are BOARD.
- **F.** Former board officers listed only for continuing pay are board
  MEMBERs, not their old office (49 rows).

**Model 0 on round 1** (`LAB_ROUND=1 40-round0-score.R`):

| | All filings | Staffed (F-044) | Below threshold |
|---|---|---|---|
| Filings (orgs) | 2,501 (200) | 1,071 (104) | 1,430 (150) |
| CEO right | 83.4% (79.6-87.0) | 84.1% (78.5-89.3) | 82.9% |
| CEO right, weighted | 93.0% | 90.9% | 93.5% |
| Swap / miss / extra / board-run | 144 / 148 / 94 / 28 | 97 / 11 / 59 / 3 | 47 / 137 / 35 / 25 |

- **Errors by kind.** In staffed filings the error is mostly swaps, often a
  parent-system CEO versus a local or campus head. Below the threshold it is
  mostly misses.
- **Paths.** Precision by step-09 path:
  - designated 95.4%
  - imputed 79.4%
  - co-ceo 57.6%
  - model 77.3%

  None reaches the 99% auto-accept bound.
- **Board seats.** Recall 96.8%, precision 99.1%.

**Schedule R pilot** (`44-schedr-pilot.R`, 10 organizations, 134
filing-years). For each filing the script pools the Part VII of every
related tax-exempt organization on Schedule R Part II, in both directions,
for the same year. The SR-P02 tables are public at
s3://nccs-efile/public/efile_v2_3/.
- **Unified network** (half or more of the filer's roster also appears at a
  sibling): 91 filing-years. In 69 of them the label gives the seat to the
  network CEO. Examples: S027, S098, S121, S191, with 80-100% overlap.
- **Distinct roster:** 28 filing-years, of which 22 have a CEO paid by the
  filer. Examples: S053, S193, with 14-29% overlap.
- **Officer on loan** (partial overlap, system CEO in the seat): 11, mostly
  S113.
- **The decision does not need adjudication.** Whether the filer lists its
  own head is already in Part VII. Schedule R confirms that the person in the
  seat heads the network. It adds two features: network size and roster
  overlap.
- **Caveat.** In the CommonSpirit/CHI network (S010, S184, S188), about 190
  related organizations share one system board, so overlap there measures
  the board, not the executives.
- **Data note.** Some 2014-18 Part VII rows hold the name in
  `F9_07_COMP_DTK_EXPL_NAME_PERS` or `..._NAME_ORG_L1`, not `..._NAME_PERS`.
  Names are matched on first initial plus surname.

Files: `PARTVII_DIR/round1/consensus.csv`,
`round1-labeling/adjudication/human-decisions.csv`, and
`PARTVII_DIR/schedr/pilot-{network,people,verdict}.csv`.

**Accuracy target, revised (2026-12-14).** A decision path can be
auto-accepted when the Wilson lower bound of its precision is at least
**96%**. Keep working toward 99%. The 96% bar is a working target so the lab
can move on if 99% turns out to be unreachable.

**Staffed swaps.** The 97 staffed swaps come from 23 organizations
(`round1/staffed-swaps.csv`).
- **Schedule R flags them.** The swap rate is:
  - 17.9% for staffed filings that another filer lists on Schedule R (74 of
    97 swaps);
  - 5.8% for filings that only list related organizations;
  - 3.1% for filings with no Schedule R ties.
- **The labeled CEO is usually titled "President", without "CEO"** (64 of 97
  swaps).
  - Hospital and system subsidiaries title the local head "PRESIDENT, EASTERN
    REGION", "PRESIDENT - NWH", "SR ADMINISTRATOR/PRESIDENT" or
    "ADMINISTRATOR".
  - Step 09 does not designate these titles. It falls back to a pay-ranked
    imputation, which picks a physician, a VP or a former officer: 57 swaps
    are on the imputed path.
- **The DUAL decisions do not change the CEO score.** The score counts only
  the CEO flag, not the role or board labels.
- **Candidate rules** (precision on staffed round-1 filings):
  - **A paid full-time president is the CEO.**
    - 98.7% precision on 153 filings with no Schedule R ties.
    - 72-80% inside networks, where "MARKET PRESIDENT", "SVP - PRESIDENT
      GERMANTOWN" and "PRESIDENT OF CHILDREN'S HOSPITAL" are unit heads under
      the system CEO.
    - So it can run outside networks. Inside them the unit qualifier has to
      be parsed, which is a Schedule R gated rule.
  - **Never impute a clinical title as CEO:** the 11 such picks are all
    wrong. **Former officers:** 77% (26 picks).

### F-047 Candidate CEO rules over model 0 (tested; R1 + R2 worth keeping)

`46-ceo-rules-test.R` applies each rule as a layer over model 0's CEO picks
on the round-1 development labels. Scoring follows `40` (staffed filings, n =
1,071). Loss uses the severity weights: swap 5, miss 3, extra 1.

| Rules | CEO right | Swap | Miss | Extra | Loss / 100 |
|---|---|---|---|---|---|
| model 0 | 84.1% | 97 | 11 | 59 | 53.9 |
| R1: paid full-time president, no Schedule R ties | 84.8% | 95 | 11 | 54 | 52.5 |
| R2: never impute a clinical title | 84.4% | 90 | 16 | 59 | 52.0 |
| **R1 + R2** | **85.1%** | **88** | **16** | **54** | **50.6** |
| R3: never impute a former officer | 83.2% | 95 | 23 | 59 | 56.3 |
| R1n: R1 inside networks, unqualified title | 85.0% | 107 | 11 | 40 | 56.8 |
| R4: network, best-paid full-time exec title, else unpaid system CEO | 86.4% | 115 | 10 | 18 | 58.2 |
| R1 + R2 + R4 | 87.1% | 110 | 13 | 13 | 56.2 |

- **R1 + R2 is the only combination that lowers loss** (53.9 to 50.6).
  - The R1 path is 97.9% precise (94 of 96 named), but its lower bound is
    92.7%, still short of 96%.
  - Replacing a clinical pick usually finds no good substitute: re-imputed
    picks are right 2 times in 6. So R2 turns swaps into misses, which still
    lowers loss.
- **R3 hurts.** A "former" officer picked by pay is often the outgoing CEO,
  who is a labeled CEO.
- **R1n and R4 raise accuracy but raise loss.** Inside networks they turn
  extras (two picks, one right) into swaps. S071 is an example: a union
  local whose paid full-time president is not the labeled CEO, because the
  business manager is.
- **What is left.** The remaining staffed error is network swaps: a system
  CEO versus a unit head titled "PRESIDENT, <unit>". The title alone cannot
  separate them. The next step is to match the unit qualifier against the
  filer's own name, and to use Schedule R roster overlap (F-046) to tell the
  network head from the local head.

Output: `panel-results/eval-ceo-rules-round1.csv`.

### F-048 Never-CEO title families, and unit-name matching in networks

**Never-CEO families** (`47-never-ceo-families.R`). The data are the paid
people in the round-0 and round-1 development labels, one row per person per
filing. Step 09 had no such exclusion: a paid person with the officer box or a
leadership title could be imputed CEO whatever the job.

| Family (no chief-executive word in the title) | Paid people | Labeled CEO | Top-paid in filing |
|---|---|---|---|
| Physician | 503 | 0 | 72 |
| Medical director / CMO / chief of staff | 194 | 0 | 20 |
| Nursing | 141 | 0 | 5 |
| Other clinical (pharmacy, dental, therapy, ...) | 97 | 0 | 14 |
| HR, marketing, communications | 195 | 0 | 0 |
| Counsel | 86 | 0 | 0 |
| Academic (professor, dean, research) | 57 | 0 | 4 |
| IT / engineering | 53 | 0 | 2 |
| Development / fundraising | 102 | 1 | 9 |
| Finance (CFO, controller, treasurer) | 768 | 18 | 68 |
| Operations (COO) | 300 | 9 | 24 |

- **Finance and operations.** Every finance and operations CEO is either a
  membership-organization treasurer under rule U (F-046), or a COO or
  director of operations who is the only executive listed (S072, S055).
- **Artistic titles are excluded from the list.** Rule C (F-042) can make an
  artistic director a co-CEO.

**Rule X** (in `46-ceo-rules-test.R`):
- An imputed pick in a never-CEO family is replaced by the best-paid officer
  outside those families.
- Finance and operations picks are replaced only when another candidate
  exists.

| Rules (staffed, n = 1,071) | CEO right | Swap | Miss | Extra | Loss / 100 |
|---|---|---|---|---|---|
| model 0 | 84.1% | 97 | 11 | 59 | 53.9 |
| X | 85.2% | 82 | 16 | 59 | 48.3 |
| **R1 + X** | **85.7%** | **81** | **16** | **54** | **47.4** |

- X changes 15 picks, 13 of them correctly.
- R1 + X is the best set so far. It replaces R1 + R2 of F-047.

**Unit-name matching in networks (rule N): rejected.**
- The method: a title qualifier is matched against the filer's name (words
  or acronym) and against its Schedule R related-organization names.
- It rarely applies. Only 45 of 1,532 executive rows in network filings
  match the filer's name.
- It does not separate local from system heads:
  - 42% of filer-matched rows are the labeled CEO;
  - 36% of rows matching only a related organization are.
- It adds loss: R1 + X + N scores 48.4, against 47.4 for R1 + X.
- **Why it fails.** Supporting organizations carry their beneficiary's name.
  "CPMA PRESIDENT" at a CPMA foundation and "ATLANTIC CAPE PRESIDENT" at a
  college foundation name the beneficiary's head. "PRESIDENT - PHS" in a
  Presbyterian Healthcare filing is a unit president under the system CEO.
- **What may work instead.** Network swaps need relationship direction, not
  names. Useful signals:
  - whether the filer is a supporting organization or foundation;
  - who controls whom on Schedule R (controlling-organization name);
  - roster overlap (F-046).

### F-049 Never-CEO filter and paid-president rule in step 09

`R/09-conditional-logic.R` changes:

- **Never-CEO families.** A title in a never-CEO family (F-048;
  `never_ceo_pattern()`), with no chief-executive word, is never imputed CEO
  from pay. A "vice president" does not count as a chief-executive word.
- **Finance and operations titles.** These are imputed only when no other
  person is eligible.
- **Paid-president rule (optional `network.x` input).**
  - For a filing with `network.x = 0`, the best-paid full-time president is
    the one imputed.
  - Filings with no `network.x` column are unchanged.

**Regression check.** One demo filing changed. "HEAD OF APPLIED RESEARCH,
BOARD MEMBER" was replaced as CEO by the "EXECUTIVE DIRECTOR". The reference
was re-based (md5 `c720ec9a…`), and the unit tests pass.

**Round-1 labels, step 09 rerun on the same 2,501 filings.** The network flag
comes from Schedule R ties; 1,069 filings are in a network.

| Run (staffed, n = 1,071) | CEO right | Swap | Miss | Extra |
|---|---|---|---|---|
| Before | 84.2% | 96 | 11 | 59 |
| Never-CEO filter | 84.5% | 93 | 11 | 59 |
| + paid-president rule (`network.x`) | 84.6% | 92 | 11 | 59 |

The gain is about a third of the lab estimate (F-048: 81 swaps). There are
two reasons:

1. **Wrong replacement picks.** All 13 specialist picks are dropped, but the
   next imputed person is often wrong too. In S133 (2012–16), the
   president/director is paid $550k–$1M at 20 hours with the trustee box, so
   the chair pattern (a trustee president under 25 hours) excludes them.
   The pick moves to a CFO or another executive instead. The lab layer
   re-imputed without that exclusion.
2. **The president rule only reaches pay-imputed picks in step 09.** The lab
   version also replaced thesaurus picks and co-CEO extras. This is why extras
   fell 59 → 54 in the lab but not here.

**Follow-up fixes (tested 2026-12-14):**

- **Chair-pattern pay exemption: adopted.** A trustee president working
  under 25 hours is treated as a board chair unless they are the filing's
  best-paid person at $100k or more.
  - Round 1, staffed filings: 85.0% CEO right; 88 swaps, 11 misses, 59 extras.
  - Round 1, all filings: 134 swaps (was 139) and 139 misses (was 148).
  - CEO-in-board-run errors rise from 28 to 35. These carry a weight of 0.1,
    so the net weighted loss still falls.
  - A 10-hour floor on the exemption left the demo unchanged, but it gave
    back 9 of the misses and added 2 swaps, so it was dropped.
  - **Demo change:** one demo filing changed. A "CHAIRMAN/ PRESIDENT" paid
    $110k at 1 hour a week is now the imputed CEO. The demo was re-based (md5
    `3e3316bc…`).
- **Paid-president rule outranking a thesaurus pick: rejected.** It made no
  change on round 1. The one remaining case is a school (S134): the labeled
  CEO is the paid president, while the principals and superintendent hold
  CEO titles.

### F-050 networked990 pilot and the network-position review flag

**Pilot.** `48-networked990-pilot.R` built networked990 for 2022–23, covering
the labeled organizations and every organization within two Schedule R or
Schedule A ties. It is not a national build. It was scored on 597 labeled
filings; notes are in `PARTVII/n990-pilot/NOTES.md`.

| Network position | Filings | Model 0 loss / 100 filings |
|---|---|---|
| Member or intermediate | 131 | 94.9 (CI 58–138) |
| All other filings | 466 | about 32 |

- **Schedule R alone cannot make this split.** Among filings with a Schedule
  R tie, member filings lose 103.8 per 100 and network heads (apex) 34.4.
- **Routing rules.**
  - Rules that drop executives found at another member, or pick the apex's
    CEO, did not help. The local CEO is usually listed at the parent or
    foundation too.
  - Pay-based variants lowered loss by 3.5 per 100, but they were tuned on
    the same sample.
- **Separate network classifier: not built.** The group that needs it has 131
  filings and 16 swaps, too few.

**Step 09: `network.role` input, `org.network.review` output.**
- **Input.** An optional per-filing column, `network.role`: apex,
  intermediate, member, peer or singleton (from networked990).
- **Output.** `org.network.review` is TRUE for member and intermediate
  filings, FALSE for any other role, and NA when the column is absent.
- **Roles.** The flag changes no roles. When `network.x` is absent,
  `network.role` also sets it: singleton is 0, any other role is 1.
- **Check, round-1 pilot filings** (380; simplified per-filing scoring):

| `org.network.review` | Filings | CEO right | Swaps | Misses | Extras |
|---|---|---|---|---|---|
| TRUE | 113 | 65% | 13 | 7 | 19 |
| FALSE | 267 | 88% | 10 | 10 | 13 |

- **Regression check.** The demo reference gains the column, which is NA
  throughout; the 118 existing columns are unchanged (md5 `6cffa501…`).

### F-051 CEO confidence bands and the review queue

**Bands.** Step 09 now rates each filing's CEO pick in
`org.ceo.confidence` and says why in `org.ceo.review`. The bands are
measured on the 2,501 round-1 filings; `49-review-pilot.R`, file
`panel-results/eval-ceo-confidence-round1.csv`.

| Band | Rule | Filings | CEO right (lo95) | Share of errors |
|---|---|---|---|---|
| high | One person holds a CEO title and is the best paid. The filing is not a network member. | 604 (24%) | 98.0% (96.6; org-cluster 95.8–99.4) | 3% |
| medium | No paid people; a clear pay-based pick outside a network; or a CEO title not best paid, outside a network | 790 (32%) | 93.2% (91.2) | 12% |
| low | Everything else: several CEOs, pay-based picks in a network or with a close second, paid staff but no CEO found, 990-EZ model picks, network members | 1,107 (44%) | 65.8% (62.9) | 85% |

- **The high band meets the 96% bar.** It is the first group to reach the
  working target of a 96% lower bound.
- **Tuned on the same labels.** The bands were set on the same round-1 labels
  they are measured on; the holdout has not been scored.

**Review queue.** The new functions are in `R/10-ceo-review.R`:
- `ceo_review_queue()` writes one text case per filing (roster, title, hours,
  pay, boxes, current role).
- `ceo_review_prompt()` gives the reviewer instructions, condensed from the
  labeling guide.
- `apply_ceo_review()` reads back the reviewer's answers
  (`object.id,ceo_person_ids,confidence,note`).
- The package calls no model itself.

**Pilot.** Two LLM reviewer agents reviewed 60 low-band round-1 filings,
spread across the band's 7 reasons. They saw only the cases, not the labels.

| | Right | Loss / 100 filings |
|---|---|---|
| Step 09 | 39 of 60 (65%) | 68.3 |
| After review | 53 of 60 (88%) | 28.3 |

- **Changes:** 17 filings were fixed, and 3 that were right were broken.
- **Reviewer confidence:** answers marked high were right 23 of 23 times;
  medium 25 of 29; low 4 of 7.
- **By reason:**
  - The review fixed every "several CEOs" and "network member" filing in the
    sample.
  - It did not help the 990-EZ model picks (6 of 10 before and after).
- **Bad id:** one answer gave a wrong `object.id`. It was skipped with a
  warning, and the filing kept step 09's pick.

**Caveat on the pilot.** The labels were made by LLM labelers who saw each
organization's whole 15-year timeline. The reviewers saw one year, and they
were the same family of model. Agreement can therefore partly reflect shared
judgment rather than correctness. A human check of a sample of the reviewed
filings would settle this.

### F-052 Holdout score, CEOs per organization, and CEOs by tenure and status

**Script.** `50-panel-rescore.R` reruns the current step 09 on a labeling
round (`run`). It then scores two things:
- `distinct`: every CEO an organization had, ignoring years;
- `breakdown`: each true CEO by how long they served and by status.

Results are in `panel-results/eval-step09-*`, `eval-distinct-ceo-*` and
`eval-ceo-tenure-status-*`.

**A fix found on the way.** The never-CEO filter read both the raw title and
the crosswalk's standard title. The crosswalk maps "FUND MANAGER" to
DEVELOPMENT, so the filter dropped R014's fund manager, who is the labeled
CEO in 14 years. The families now read only the raw title, as script 47
measured them.
- Round-0 development, per filing: 88.4% before the fix, 89.5% after (model
  0: 89.2%).
- The fix does not change round 1 or the demo.

**Holdout (40 organizations, 324 filings; round-0 labels), scored once.**

| | Model 0 | Step 09 now |
|---|---|---|
| CEO right, per filing | 89.2% (CI 79.4–97.6) | 89.2% |
| Staffed filings (107) | 96.3% | 96.3% |
| Swaps / misses / extras | 12 / 23 / 0 | 12 / 23 / 0 |
| CEO path "designated" (122) | 100% | 100% |
| CEO path "imputed" (35) | 65.7% | 65.7% |

- **No change from the round-1 rules.** None of them touch these 40
  organizations' filings, so the gains on the development labels are neither
  confirmed nor contradicted.
- **Not an overfit warning.** The holdout's 89.2% is above the round-1
  development figure (83.9%). Round 1 was weighted toward staffed and harder
  organizations.
- **Label policy.** The holdout labels follow the round-0 guide, not the
  2026-12-14 decisions (membership treasurers, DUAL).

**Distinct CEOs per organization.** Each person labeled CEO in any year is one
true CEO, and each person step 09 names in any year is one named CEO. People
are matched across years by synthid's `EMP_ID`, and years are ignored.
- Recall is the share of true CEOs found.
- Precision is the share of named CEOs who are true CEOs.

| Set (step 09 now) | Organizations | True CEOs | Named | Found | Recall | Precision | All CEOs found | Exact set |
|---|---|---|---|---|---|---|---|---|
| Round 1, development | 200 | 386 | 446 | 340 | 88.1% (84.0–92.0) | 76.2% (70.1–82.4) | 81.0% of orgs | 64.5% |
| Round 0, development | 160 | 133 | 141 | 118 | 88.7% | 83.7% | 83.1% | 83.8% |
| Round 0, holdout | 40 | 42 | 40 | 37 | 88.1% (77.1–97.1) | 92.5% (82.0–100) | 75.0% | 87.5% |

- **Recall is stable** at 88% across all three sets.
- **Precision is the weak side in round 1.** Step 09 names 106 people as CEO
  who never were (446 named, 340 of them true CEOs). This is the person-level
  view of the swaps and extras in network and co-CEO filings.

**By tenure and status** (round 1, development, step 09 now)

| True CEOs | CEOs | CEO-years | Found at least once | Years named |
|---|---|---|---|---|
| All | 386 | 1,908 | 86.5% | 82.2% |
| Tenure 1 year | 68 | 68 | 69.1% | 69.1% |
| 2–3 years | 119 | 291 | 84.0% | 74.6% |
| 4–6 years | 92 | 445 | 89.1% | 77.3% |
| 7–10 years | 61 | 507 | 96.7% | 85.2% |
| 11+ years | 46 | 597 | 100% | 88.4% |
| Status: regular year | 300 | 1,515 | 89.0% | 84.5% |
| Incoming (first year, after another CEO) | 223 | 223 | 69.5% | 69.5% |
| Outgoing | 136 | 141 | 72.1% | 72.3% |
| Interim / acting | 29 | 38 | 65.5% | 65.8% |
| Co-CEO | 11 | 37 | 81.8% | 94.6% |

- **Status definitions.**
  - Interim: the `interim` note or INTERIM / ACTING in the title.
  - Outgoing and co: the label's note.
  - Incoming: the person's first CEO year when an earlier panel year had
    another CEO.
  - A year can carry several statuses. FOUNDER titles are almost absent
    (1 CEO), so there is no founder row.
- **Two "found" measures.** "Found at least once" counts a person only in
  the years they were CEO, so it is 86.5% here, against the per-organization
  recall of 88.1%, which credits a CEO named in any year.
- **Interim CEOs are the hardest:** 65% are found. But every transition is
  hard: incoming years 70%, outgoing 72%, one-year CEOs 69%.
- **Long-tenure CEOs** are almost always found, though step 09 misses them in
  about 1 year in 8.
- **The other sets agree.** Round-0 development: incoming 68.5%, outgoing
  73.1%, 1-year tenure 68.2%. On the holdout the groups are too small (2 or
  fewer interim and co-CEOs).
- **Where to look next.** The transition years. A filing that lists both an
  outgoing and an incoming chief executive is labeled with both, and step 09
  usually names one.

### F-053 Rules for CEO transition years

**Data.** The data are rounds 0 and 1 together, development organizations
only, with step 09 as of F-052.
- **Transition filings:** 298 filings carry an incoming, outgoing or interim
  CEO. Step 09 gets 55% of them right, against 84% elsewhere.
- **Policy:** in a changeover year the labels name both the outgoing and the
  incoming CEO.
- **Evidence:** the step 06 status flags (`former.x`, `future.x`,
  `outgoing.x`, `interim.x`, `partial.x`, `date.x`) and the Part VII former
  box (`dtk.former.x`). They mark 76% of labeled outgoing CEOs, 98% of
  interim CEOs and 26% of incoming CEOs.

**Candidates tested** (label counts, no rerun):

| Rule | Who it touches | Labeled CEO | Verdict |
|---|---|---|---|
| T1. A former title or the former box with 0 hours is never CEO | 65 people now named CEO | 6 (9%) | **Adopt.** 59 wrong picks removed. They are 34 co-CEO extras, 22 pay-based picks and 9 title picks ("FORMER CEO", "FORMER OFFICER (END 6/2020)") |
| T2. Dated pair: same CEO-level title, one ending ("THRU 6/28/10", "TERMED"), one starting or undated, so both are CEO | 46 people beside a named partner | 39 (85%) | **Low value.** Step 09 already names both in most pairs; only 8 would be added (5 right) |
| T3. Timeline: a neighbor year's designated CEO, listed here, fills a filing with no CEO | 27 filings | 16 (59%) | **No** as a rule; a review signal instead |
| T3b. The same, replacing the current pick | 102 people | 24 (24%) | **No** |
| T4. A transition mark on a CEO-level title lowers the confidence band one step | 298 filings | high-band marked 93% right (98% unmarked); medium-band marked 83% (93%) | **Adopt.** It feeds the review queue |

**Remaining transition errors** are mostly organizational, not about dates:
- a regional or system president beside the local head (S053, S184);
- a membership organization's officer (R050, R100, S176);
- an unpaid incoming head at few hours (S010, S191).
F-047 and F-050 cover these.

**Implemented in step 09** (T1 and T4).

*T1: a former officer at 0 hours is never CEO.* A FORMER title or the
former box, with 0 hours, rules a person out of every CEO path:
designated, thesaurus, imputed and the 990-EZ model.

| | Before | After |
|---|---|---|
| Round 1, development: CEO right | 83.9% | **84.8%** (CI 81.0–88.2) |
| Round 1, development: swaps / misses / extras | 134 / 139 / 94 | 119 / 148 / 82 |
| Round 1, staffed filings | 85.0% | 85.9% |
| Round 0, development | 89.5% | 90.0% (extras 23 → 16) |
| Holdout (40 organizations) | 89.2% | 89.2% (unchanged) |
| Demo roles | | unchanged |

- Precision by CEO path:
  - co-ceo: 57.6% → 60.4%;
  - imputed: 80.6% → 82.3%.
- Per organization, round 1:
  - recall 88.1% → 87.3%: 3 real CEOs are now found in no year;
  - precision 76.2% → 76.6%.
- The cost, as estimated: outgoing CEOs found 72.1% → 68.4%. These are
  people still labeled CEO while listed as former with 0 hours.

*T4: transition mark lowers the confidence band.* As first written, the
mark fired on unpaid board titles ("PAST PRESIDENT", "CHAIR ELECT"). That
moved 134 high filings that were 98% right. It now counts only when the
named CEO, or a paid person, holds the marked title.

| Band (round 1) | Before | After |
|---|---|---|
| High | 604 filings, 98.0% right (lo95 96.6) | 582 filings, 98.1% (lo95 96.6) |
| Medium | 790, 93.2% | 804, 93.7% |
| Low | 1,107, 65.8%, 85% of errors | 1,115, 67.1%, 86% of errors |

The 26 filings moved from high to medium are 88.5% right. The 15 moved from
medium to low are 53% right.

Demo: CEO picks are unchanged; only confidence bands and their reasons
shift. Reference md5 `fbc691ecbdc56d238e6df1150a4a4b5d`.

### F-054 What the low-confidence filings need (diagnosis, no rule changes)

**Data.** Round 1, development organizations, step 09 as of F-053.
- The low band has 1,115 filings, 367 errors and 82% of the weighted loss.
- By reason:

| Reason | Filings | Right | Loss | Error |
|---|---|---|---|---|
| Paid people, no CEO found | 316 | 65% | 330 | 110 misses |
| CEO inferred from pay, in a network | 284 | 72% | 308 | 57 swaps |
| Several CEOs | 147 | 48% | 89 | 74 extras |
| Network member | 113 | 67% | 91 | |
| CEO title not best paid, in a network | 134 | 82% | 92 | |

**Features probed.**
- **Related-organization pay and hours** (`dtk.comp.rltd`,
  `dtk.hours.rltd`, already in the data) barely separate a wrong pick from
  the true CEO in network swaps:
  - related pay above own pay: 45% of wrong picks, 58% of true CEOs;
  - the officer box: 51% of wrong picks, 75% of true CEOs.
  - In a health system the system executives and the local head are all
    paid mostly by related organizations.
- **Cross-year continuity** (EMP_ID) is the strongest new signal.
  - Coverage: 169 low filings list a person whom step 09 names CEO with high
    or medium confidence in an adjacent year.
  - Precision: that person is the labeled CEO in 92% of them.
  - Gain: of the 38 such filings step 09 gets wrong, 31 would be fixed.
- **The missed CEOs are paid presidents at board hours.**
  - 122 of the 127 work under 25 hours.
  - 112 of them earn under $100k, and 80 are the best paid in the filing.
  - Organization types: 501(c)(3) 74, (c)(5) 33.
  - The chair pattern's $100k exemption (F-049) keeps them on the board.
- **Several CEOs are mostly subsidiary heads on a parent's filing.** Examples
  are "SVP - CEO OF NORTH" and "MARKET PRESIDENT", or several program
  EXECUTIVE DIRECTORs. The labels make the filer's own head the only CEO.
  These are a definition question as much as a rule question.

### F-055 Cross-year continuity and network features

**Data.** Rounds 0 and 1, development organizations (360 organizations,
3,737 filings), step 09 as of F-053. Script: `51-network-features.R`.

**Continuity as a pick rule does not work.** An *anchor* is a person step 09
names CEO with high or medium confidence in a year. Every variant tested:

| Rule (low band unless noted) | Filings changed | Fixed | Broken |
|---|---|---|---|
| Neighbor-year anchor becomes the sole CEO | 163 | 24 | 41 |
| Only when the anchor is listed in the year before and after | 11 | 2 | 1 |
| Add the anchor, keep the current picks | 170 | 5 | 8 |
| Replace only pay-based (imputed or model) picks | 44 | 3 | 3 |
| Prune co-CEOs who are not anchors (window 1 to 3) | 62–73 | 18–26 | 29–37 |

The broken filings are changeover and co-CEO years: the labels name two
CEOs and the anchor is one of them. The 92% precision in F-054 counted only
whether the anchor was a labeled CEO, not whether replacing the pick would
break a correct second CEO.

**Continuity as a confidence signal works.** Window of 2 years:

| Band | Signal | Filings | Right |
|---|---|---|---|
| Low | the sole pick is a neighbor-year anchor | 122 | 91.8% |
| Low | a neighbor-year anchor is listed, not picked | 42 | 40.5% |
| Medium | a neighbor-year anchor is listed, not picked | 37 | 37.8% |

**New function `ceo_panel_continuity()`** (`R/11-panel-continuity.R`):
- confirmed low picks move to medium;
- contradicted picks move to low;
- `org.ceo.neighbor` names the anchor for the reviewer;
- the CEO picks never change.

| Band | Round 1 before → after | Round 0 before → after | Holdout (40 orgs) before → after |
|---|---|---|---|
| High | 582 at 98.1% → 567 at 98.2% (lo95 96.8) | 98.1% → 99.2% | 100% → 100% |
| Medium | 804 at 93.7% → 866 at 95.5% (lo95 93.9) | 89.2% → 91.1% | 90.6% → 89.9% |
| Low | 1,115 at 67.1% → 1,068 at 64.4% | 74.5% → 69.0% | 54.2% → 53.7% |

On the holdout, 11 filings move; that is too few to judge.

**Network features** (`eval-network-features-*.csv`).
- **Tier A, every year,** comes from the filing itself and Schedule R
  Part II:
  - related-organization pay as a share of the roster's pay, overall, for
    staff and for the board;
  - people shared with related organizations (related pay or hours), staff
    and board separately;
  - whether the best-paid person is paid mostly by related organizations;
  - Schedule R position: a parent that controls others, related and
    controlled elsewhere, related without control, or no Schedule R.
- **Tier B, 2022-23 only,** comes from the networked990 pilot: constellation
  role, and per person system executive or top executive.

| Feature (filing level, all bands) | Filings | Right | Loss per 100 |
|---|---|---|---|
| No Schedule R | 2,644 | 88.7% | 30 |
| Parent (controls others) | 365 | 68.8% | 107 |
| Related, no control | 557 | 78.1% | 58 |
| Related, controlled elsewhere | 171 | 78.4% | 52 |
| 4+ paid people shared with related orgs | 462 | 58.9% | 126 |
| Half or more of the board shared | 536 | 67.4% | 91 |
| Related pay 75%+ of the roster's pay | 474 | 65.2% | 104 |
| networked990 intermediate | 48 | 52.1% | 131 |

- **The hardest filings are parents, not subsidiaries.** A parent's roster
  carries the system executives and the heads of its subsidiaries.
- **At the person level, related pay does not separate the true CEO** from
  the wrongly named one: 30% and 34% of pay. The officer box (87% of
  true CEOs named correctly, 64% of those missed, 49% of wrong picks) and
  full-time hours do.
- **In parent filings, the true CEO is rarely the top earner** on the
  filer's own pay (11%). The pay is booked at the system.
- **These features are better at routing filings than at picking.** They
  mark where the definitions are unclear (101 of 360 organizations,
  1,138 filings).
- **A qualified CEO title** ("PRESIDENT, PROVIDENCE HOSPITAL", "SVP - CEO OF
  NORTH") in a network filing is the labeled CEO about half the time. The
  qualifier helps only if it is matched against the filer's own name and
  its Schedule R related organizations.

**Network CEO definitions** are proposed in `NETWORK-CEO-DEFINITIONS.md`
for a labeling decision.

### F-056 Relabel of the network organizations under the network CEO definitions

**Data.** The network organizations of rounds 0 and 1 (132 organizations,
holdout included: Schedule R, shared people or networked990). Of their 28,251
rows, 6,502 executive and candidate rows were relabeled, from 1,653
filings. Two blind labelers (A, B) worked from case files that show the whole
roster and the Schedule R related organizations. An adjudicator decided each
disagreement and never saw step 09. Guide: `PARTVII/network-labeling/NETWORK-GUIDE.md`.
Script: `52-network-relabel.R` (select, cases, reconcile, apply). Output:
`round{0,1}/consensus-network.csv`, the old consensus with the network rows
replaced and a `net_tag` column added.

**Process notes.**
- Labeler B first assigned labels with title-rule scripts in batches 01-03,
  06 and 13-15. Those files were set aside (`labels-B-scripted/`), and the
  batches were relabeled row by row.
- Rows that a human decided earlier, or that a human policy relabeled, keep
  their role and CEO label. They take only the network tag.

**Agreement (6,502 rows).**

| Field | A = B |
|---|---|
| CEO mark | 98.9% |
| Role | 92.4% |
| net_tag | 92.0% |
| All three | 86.1% |

905 rows were adjudicated. Most disagreements were over two things:
- Which system executives get `system`. The adjudicator followed rule 4: the
  system's CEO, president, COO and CFO only.
- The role word for unit heads (MANAGER) and for system heads who are the
  filer CEO.

The CEO mark itself was rarely in dispute.

**What changed in the labels.**

| Round | Rows relabeled | CEO mark flips | To Y | To blank | Role changes |
|---|---|---|---|---|---|
| 0 | 597 | 21 | 4 | 17 | 28 |
| 1 | 5,905 | 83 | 60 | 23 | 571 |

Tags, rounds 0 and 1: filer 1,063, system 861, unit 259, affiliate 145.

**Step 09 scored on the new labels** (folds only):

| Set | Filings | Old labels | Network labels |
|---|---|---|---|
| Round 0, network | 231 | 90.9% | 84.0% |
| Round 0, all | 1,236 | 90.0% | 88.8% |
| Round 1, network | 1,335 | 80.7% | 78.1% |
| Round 1, all | 2,501 | 84.8% | 83.3% |

Filings outside the networks are unchanged.

- **Swaps did not move** (round 1: 98 to 97 in network filings). The
  relabel confirms who the CEO is in nearly every network filing, so the
  swaps step 09 makes there are real errors, not label noise.
- **The drop comes from rule 2.** With no local head, the parent's CEO is
  the filer's CEO. In round 1, 39 filings go from right to miss, almost all in
  five organizations (S037, S039, S040, S132, S151). These are holding
  companies, foundations and residences with no staff. Their president is an
  unpaid system executive at about 1 hour a week. Step 09 calls them board-run.
- **In round 0, 11 filings move from right to "CEO in a board-run org".**
  The labels removed a CEO mark that step 09 still gives. These weigh 0.1 each.
- Several filings now carry two CEO marks without a note. Most are
  changeover years or co-presidents. One looks doubtful: S200 2022, a
  "former president" with 0 hours.

**Open decision.** Either step 09 learns rule 2 (an unpaid president on an
unstaffed subsidiary who heads the parent becomes CEO, tagged `system`), or
rule 2 is narrowed so these filings stay board-run, with the president tagged
`system` and no CEO mark.

### F-057 Rule 2 in step 09: the parent's head runs a subsidiary with no local head

**Rule** (`resolve_roles()` section 5b). The rule applies to a filing that
still has no CEO after every other path. If a person there holds a
chief-executive title (president, CEO, executive director, administrator,
managing director or general manager; not vice, past, former, elect or
assistant) and is paid $100,000 or more by related organizations, they are
the CEO:
- `role.ceo` is "parent" and `org.leadership` is "parent", at medium
  confidence;
- the best paid such person by related pay is picked;
- a tie names no one.

The rule needs no hours: filings before about 2016 often report 0 related
hours. Thresholds tested on step 09's output:

| Related pay | Related hours | Round 1 filings changed | Round 1, network labels |
|---|---|---|---|
| (none, F-056) | | 0 | 83.3% |
| $100k | 20+ | 41 | 84.8% |
| $50k | 20+ | 45 | 84.7% |
| $100k | 30+ | 40 | 84.7% |
| $25k | any | 56 | 85.1% |
| $100k | any | 50 | 85.1% (chosen) |

**Result** (package run, folds only):

| Set | Labels | Before | After |
|---|---|---|---|
| Round 0 | network | 88.8% | 89.2% |
| Round 1 | network | 83.3% | 85.9% (misses 185 to 118) |
| Round 0 | old | 90.0% | 90.0% |
| Round 1 | old | 84.8% | 85.4% |
| Holdout (40 orgs) | either | 89.2% | 89.8% (2 misses fixed, 0 errors added) |

- **Precision.** The "parent" path names 74 CEOs in rounds 0 and 1, and 71
  are right (96%).
- **Old labels.** On the old labels, round 1 board-run errors rise from 32
  to 58. Those labels called these organizations board-run. The network
  labels follow your decision of 2026-12-14.
- **Demo regression.** One filing changed: Oriana Services. Its president
  draws $327k from related organizations at 40 hours a week, and is now the
  CEO. The reference was re-based (md5 `269c6d93…`).
- **Tests.** 320 passed.

### F-058 Review of the network labels: consistency pass and a test of the tag types

**Checks on the network labels (F-056).**

- **The CEO mark holds together.** The filer tag sits on the CEO in 1,060
  of 1,063 rows. Only 3 people drop out of the CEO mark and back in
  (Y . Y) within one organization. Labelers agreed on the CEO mark for 98.9%
  of rows.
- **A gap from the candidate filter.** Rows were relabeled only where they
  passed that year's candidate filter, so the same person could be labeled
  differently across years. 197 people carry more than one tag, 30 of them
  with an unchanged title. For example, R200's president is the rule-2 CEO in
  2021-22 but a plain board member in 2016-18. In all, 292 rows (71 people,
  41 organizations) were left out: years of a person who is CEO or tagged
  in another year.
- **Consistency pass.** An adjudicator saw each person's whole timeline and
  decided the left-out rows. They also flagged 7 decided rows that
  contradicted the person's other years. Both were applied with
  `52-network-relabel.R consistency`, keeping human and policy rows as
  before.
  - Round 0: 27 rows, with 12 role and 12 tag changes.
  - Round 1: 272 rows, with 27 CEO marks added (rule 2 in years with no
    local head), 148 role changes (BOARD to DUAL for parent executives listed
    only as directors or ex officio) and 159 tag changes.

**Do the tag types work?** Labelers almost never said a case fit no tag
(1 note in 6,502 rows), so the cases are covered. Where the tags fail is
specificity. A test: map both labelers' tags into a revised scheme and see
how much of their disagreement disappears (6,502 rows; 521 tag
disagreements).

| Scheme | Tag agreement A = B |
|---|---|
| Current (filer, system, affiliate, unit) | 92.0% |
| + every CEO is "head" (no filer/system choice for the CEO) | 92.6% |
| + `system` keeps only system heads; function chiefs are untagged | 95.3% |
| + a `region` tag for market and regional heads | 95.3% |
| + affiliate and unit merged ("heads a part of the network") | 96.0% |

1. **`system` lumps the system's head with its function chiefs.** This is
   the largest source of disagreement: about 170 rows, all on the
   rule-4 boundary of which system officers count as top executives. A
   CFO, general counsel or chief nursing officer of the parent is a parent
   executive either way. What varies is the level, and the title already
   gives it.
   - **Proposed split:** `system` for any executive of the parent, plus a
     derived `system_level` (head / officer) read from the title.
2. **For a CEO, `filer` vs `system` is mostly not observable.** 93% of
   "system" CEOs and 23% of "filer" CEOs are paid mainly by a related
   organization. 310 of the 335 system CEOs carry a plain head title
   (PRESIDENT, EXECUTIVE DIRECTOR) that does not name the parent.
   - **Proposed:** the CEO is always tagged `filer`. Add a derived
     `ceo_paid_by` (own / related / both / none) from Part VII columns D and E.
     `system` stays on a CEO only when the title names the parent (about 12
     rows).
3. **`affiliate` vs `unit`** turns on whether the thing headed is a separate
   legal organization, which a filing often does not say ("executive
   director of a GBREB division/affiliate").
   - **Proposed:** keep one judged tag for heads of a part of the network.
     Add a derived `separate_org` flag when the name matches a Schedule R
     related organization.
4. **A regional layer** (market presidents, regional CFOs, delivery-system
   heads) is real but small. It accounts for 11.5% of disagreements, and a
   `region` tag removes almost none of them. **Not proposed;** the guide will
   say a market head above the filer is `system` and one inside it is `unit`.

After these changes, about 4% of tag disagreements remain, almost all on
whether a non-executive is system staff at all. None of this changes the
CEO mark.

**Step 09 on the final network labels, with the continuity step** (rounds 0
and 1, development):

| Band | Filings | Right | Loss per 100 |
|---|---|---|---|
| High | 817 | 98.9% | 6 |
| Medium | 1,687 | 94.5% | 18 |
| Low | 1,233 | 68.2% | 94 |
| All | 3,737 | 86.8% | 40 |

Round 1 alone: high 567 at 98.6%, medium 939 at 96.5%, low 995 at 67.8%.

### F-059 The lab on the low-confidence filings: models, router, and what structure is missing

**Setup** (REFINEMENT-LAB-FRAMEWORK.md, tier 2).
- **Data.** One candidate table: 51,504 people in 3,737 filings of 360
  development organizations, rounds 0 and 1, scored against the network labels
  after the consistency pass (F-058). The holdout is never read. The table is
  built by `53-lab-low-band.R`.
- **Features.** About 110 person, field, filing, panel and step-09 features.
- **Folds and scoring.** Five folds by organization, and one evaluator
  (`lab_decide`, `lab_err`, `lab_score`).
- **Paradigms.** Four agents worked in parallel from one brief
  (`lab-lowband/LAB-BRIEF.md`): choice models, gradient boosting, a rule miner,
  and joint decoding across years.
- **Referee.** `54-lab-router.R` re-decided every model's out-of-fold scores
  with one nested threshold procedure and ran the router search. Scripts and
  reports are in `data-raw/partvii-validation/lab-lowband/`.

**Results** (out of fold, thresholds nested; right % and loss per 100):

| Model | Low band (1,233) | All filings, model in the low band only | All filings, model everywhere |
|---|---|---|---|
| Step 09 | 68.2% / 94 | 86.8% / 40 | |
| Rules on top of step 09 | 72.6% / 76 | 88.2% / 35 | |
| Joint decoding across years | 80.7% / 54 | 90.9% / 27 | 90.9% / 24 |
| Penalized logit (person rows) | 80.9% / 53 | 91.0% / 27 | 90.7% / 26 |
| Boosted ranker + has-CEO model | 83.0% / 48 | 91.7% / 25 | 92.0% / 22 |
| **Ensemble (mean of the three models)** | **83.6% / 49** | **91.9% / 26** | **92.7% / 23** |

- **Every model beats step 09 in the low band by 12-15 points, and cuts its
  loss about in half.** The gain is mostly misses (133 to 40) and extra CEOs
  (73 to 1). Swaps fall less (136 to 96).
- **The ensemble also helps outside the low band.** Run everywhere, it is
  97.2% right on high and medium together, against step 09's 95.9%.
- **What drives the models.** They mostly re-weigh step 09's own evidence:
  - the 990-EZ role model's CEO probability (26% of the boosted model's
    SHAP);
  - the officer box;
  - a head title;
  - hours against the roster's maximum;
  - how many other years step 09 named the person CEO at high or medium.

  In the ablation, step 09's echo is worth 4.6 points and the panel features
  2.4. Depth adds little to a ranker (0.2 points); a ranker's grouping by
  filing does the comparison.
- **Leakage check.** The role model was trained on step 09's own outputs
  for another sample, not on human labels.

**Paradigm lessons.**
- **Modeling the rivals** (a conditional logit with a "no CEO" option) cuts
  swaps (58 against 81 when tuned for loss) but not the error rate. The hard
  question is *whether* there is a CEO, not *which person*.
- **Joint decoding across years** adds 0.3 points over the same model per
  filing. Labels are stable (the CEO changes in 14% of year pairs, 24% in
  low-band years). But uncertain years cluster, so there is little firm
  ground to copy from: only 77 of 392 low-band errors sit next to a
  confident year. Transition marks matter: the label changes in 36% of
  year pairs with a dated, interim or former title, against 8% without.
- **Rules** found three keepers. When step 09 names no one, take the
  neighboring year's confident CEO, or the role model's CEO. When several
  CEOs are named, keep the one confirmed in a neighboring year. Together
  they give +4.4 points. No rule reached the 96% bar to move filings out of
  the low band. A swap rule is about half right, and a wrong swap costs 5.
- **Training on all filings beats training on the low band alone** for the
  ranker (84.3 against 82.3 at the best depth). Models trained on the low band
  alone break the medium band.

**Router search: can any of it be certified?** Not at the 96% bar, in the
low band.

| Region (ensemble router) | Filings | Right | Wilson low |
|---|---|---|---|
| Step 09 high, all agree | 816 | 98.9% | 97.9% |
| Step 09 medium, all agree | 1,367 | 94.8% | 93.5% |
| Low; step 09 and all three models agree | 672 | 86.6% | 83.8% |
| Low; the three models agree, step 09 differs | 307 | 87.6% | 83.5% |
| Low; two models agree | 204 | 70% | |

An out-of-fold tree on the ensemble's score, margin and agreement did no
better (its top region: 96.4%, lower bound 94.8%). The models share their
blind spots: when they are wrong, they are wrong together. Accuracy can
rise, but confidence cannot, without new information.

**A test of new structure: filing size.** Adding Part I employees, total
expenses and revenue to a boosted model gains 1.0 point in the low band
(80.6 to 81.6; misses 68 to 43, swaps +8). Size predicts whether a filing
has a CEO at all: 36% of filings under $100k in expenses do, 90% of those
over $2M.

**Problem map: the low-band errors left** (ensemble router: 96 swaps,
40 misses, 65 board-run, 1 extra).

1. **System head vs local head in networks** (most swaps; large
   organizations: 41 swaps at $10M+ in expenses). Both people are stable
   across years and both hold head titles, so neither a timeline nor a model
   separates them.
   - **Missing information:** which organization employs each person.
2. **Changeovers without a dated title** (swaps in "several CEOs").
   - **Missing information:** start and end dates to the month.
3. **"Is there an executive?" in small organizations** (board-run calls
   and misses). Volunteer presidents score like real small-organization CEOs.
4. **Labeled CEOs with no head title** (a paid treasurer, "employee",
   director of operations): scores of 0-0.2.

**Structure to add, in order of expected value.**

1. **A person-to-organization link across the network.** It resolves the
   largest error group, archetype 1. Two steps:
   - Find each person's other filings: synthid's EMP_ID across
     organizations, and the related organizations' own Part VII.
   - Ask whether this person is the CEO of the parent or of the filer.
   This is the cross-organization analogue of joint decoding across years:
   decide a network's filings together, with "one CEO per organization" and
   "the parent's head is the subsidiary's head only when the subsidiary has
   none" as constraints. networked990 covers 2022-23 only; synthid covers
   2010-24.
2. **Dates parsed to the month** (THRU 6/30/15, EFFECTIVE 4/2023) instead
   of a yes/no flag. These would order co-CEOs in changeover years and set
   the timeline's change points. It addresses archetype 2.
3. **Filing-level executive evidence** from the rest of the 990:
   - Part I employees, expenses and revenue (tested: +1.0 point);
   - Part IX officer compensation and salaries;
   - whether Schedule J is filed.

   A has-CEO model can use these before any person is picked. It addresses
   archetype 3.
4. **A two-stage task.** First decide whether the filing has a CEO, then
   pick who, with the "none" option separate. The boosted model's has-CEO
   stage already shows this is where the errors are.
5. **The label scheme of F-058.** The CEO is always `filer`, with
   `ceo_paid_by` and `system_level` derived from data. This removes a
   judgment the data cannot support.

**Shipping options.** The models use panel features: step 09's picks in
other years of the organization. A package version would run as a second
pass over a panel, as `ceo_panel_continuity()` does now. Without the panel
features the gain is about 2.4 points smaller.
- **The simplest candidate** is the boosted ranker, used in the low band
  only. It is one xgboost model like the 990-EZ role model, trained on all
  labeled filings: 83.0% right in the low band and 91.7% on all filings.
- **The ensemble** adds 0.6 points for three models.

### F-060 The cross-organization person link, and the CEO ranker shipped as a second pass

**The person-to-organization link** (`55-person-org-link.R`).
- **Why it has to be built.** synthid's person IDs never cross EINs, so a
  person who heads a parent and sits on a subsidiary's Part VII appears as
  two unrelated people.
- **How it is built.** Start from each filer's Schedule R related EINs (any
  year). Look up the people listed there in the long panel of persons
  (775,000 EINs, with the years step 09 named each person CEO). A match
  needs the same first and last name, in overlapping years.
- **Direction** comes from Schedule R's direct-controlling-entity column:
  - "down": the filer controls the related organization;
  - "up": the related organization controls others and is not controlled by
    the filer.

Coverage in the 3,737 development filings:

| Filings that ... | Count |
|---|---|
| file Schedule R | 1,190 |
| list someone found at a related organization | 976 |
| list someone who is CEO of a related organization | 774 |

371 of those 774 filings are ones step 09 does not treat as network filings,
so any gate on whether to run the link has to be "files Schedule R", not step
09's network route.

Label CEO among people with a head title, in filings with a related-org CEO:

| Person | Label CEO |
|---|---|
| CEO of an organization the filer controls (down), with a local head present | 98% (60 people) |
| CEO of a controlling organization (up), with no local head | 89% (157) |
| CEO of a controlling organization (up), with a local head present | 42-48% |
| A local head, not CEO elsewhere | 27% (589) |

Lab test (boosted ranker plus has-CEO model, same folds, nested thresholds):

| Set | Without the link | With the link |
|---|---|---|
| Low band | 80.9% | 82.8% |
| All filings | 90.8% | 91.8% |
| Low band, network reasons | 82.4% | 83.4% |

Board-run calls fall from 81 to 65. The link is real but modest. Even with
it, the system head next to a local head is still a coin flip, because "a
local head" (a head title not held elsewhere) is itself noisy: board
presidents, administrators. The package does not see Schedule R or other
organizations' rosters, so the link is not in the shipped ranker; it would
need a network input.

**The CEO ranker, shipped** (`R/12-ceo-rerank.R`, `56-ceo-ranker-ship.R`,
`inst/extdata/ceo-ranker/`).
- `ceo_rerank()` runs after `resolve_roles()` and `ceo_panel_continuity()`
  on low-band filings.
- **Models:** a pairwise xgboost ranker and a has-CEO model, depth 3, with 96
  features from `ceo_rank_features()`. The features are pay, hours, boxes,
  title families, the role model's probabilities, the person against the
  roster, step 09's own call, and the same person in other years. Training
  and prediction share that one function, as the role model does (F-029).
- **Picks:** it names the top person when the score is 0.20 or more, and a
  second person at 0.90 or more. The confidence stays low (F-059).
- **Top features by gain:** the role model's CEO probability (64%), step
  09's pick (15%), a head title (6%), and years named CEO elsewhere in the
  panel (4%).

| Set | Step 09 | With the ranker |
|---|---|---|
| Development, out of fold: low band (1,233) | 68.0% | 83.1% |
| Development, out of fold: all filings (3,737) | 86.7% | 91.7% |
| **Holdout, scored once** (round 0, 40 organizations, 324 filings) | 89.8% (12 swaps, 21 misses) | **92.9%** (5 swaps, 18 misses) |

- In development, low-band losses fall from 89 to 50 per 100 filings, and
  high and medium are untouched.
- The holdout has no new error.
- To score a run: `RERANK=1 ... 50-panel-rescore.R run` (these results
  are replace mode: since F-062 use `RERANK=replace`).

### F-061 The network tags, version 2

The scheme proposed in F-058 is applied as new columns in
`round{0,1}/consensus-network.csv`. Version 1 stays in `net_tag`. Built by
`57-tag-scheme-v2.R`; run it again after `52-network-relabel.R apply` and
`consistency`, which rewrite the file.

**The tags.**
- `filer`: the CEO, always. The 355 version-1 "system" CEOs move here.
- `system`: any executive of a parent, system or controlling organization,
  not only its top few.
- `affiliate`: version 1's `affiliate` and `unit`, merged.
- Blank: everyone else.

**Derived columns.**
- `ceo_paid_by`: `filer` for 845 CEOs, `related` for 579.
- `system_level`: `head` for 140 system executives, `officer` for 1,808.
- `separate_org`: TRUE for 161 affiliate heads and FALSE for 254. It is TRUE
  when version 1 judged the person an affiliate rather than a unit head, or
  when the title names one of the filer's Schedule R related organizations.
- `separate_org_named`: the name match alone, TRUE for 29. It is weak:
  qualifiers are often acronyms ("SERMC") or absent.

**The judged part: who is a parent executive.**
- **Cases:** 648 people (2,258 rows, 66 organizations), each a non-CEO
  left blank in version 1 where a labeler had said "system" or related pay
  was at least own pay.
- **Adjudication:** two Opus adjudicators, half the organizations each, read
  each person's whole timeline. Their evidence was the cross-organization
  link (F-060) and the organizations' rosters.
- **Result:** 339 of the 648 people are system executives (1,294 rows),
  including SVPs, general counsel, CFOs and HR chiefs of health systems.
- **Kept blank:**
  - the filer's own staff paid through a system payroll entity (physicians,
    nurse managers, department directors);
  - officers of a filer that is itself the parent;
  - community trustees.

| Tag, version 1 | Rows |
|---|---|
| filer | 1,071 |
| system | 1,009 |
| affiliate | 149 |
| unit | 266 |

| Tag, version 2 | Rows |
|---|---|
| filer | 1,424 |
| system | 1,948 |
| affiliate | 415 |

**Calls to review.**
- **Siblings.** The brief said "parent, system, or sibling" organization.
  So the COOs of sibling charter networks (S183) are `system`, where version 1
  would have called them `affiliate`.
- **Salvation Army.** S132's board is the territorial headquarters cabinet,
  and every member is `system`.
- **Thin evidence.** The adjudicators flagged about 60 people, listed in
  `network-labeling/v2/decided-*.csv` notes.

The CEO mark is unchanged, so no CEO score moves.

### F-062 The October panel against the current package; the ranker's swap mode becomes the default

**The question.** Do the current titleclassifier's CEO labels beat the ones
in the Part VII panel on S3 (`dev/synthid/partvii-v3_1/classified/`, built
2026-10-26 with `91ca48d`)? The October build ran only `classify_titles()`.
synthid's person links were built afterward and never fed back into the
roles.

**The comparison** (`58-vintage-compare.R`). The sample is 1,214
organizations, all years 2010-2024 (11,868 filings):
- the 214 organizations of `ceo-sample` and `ceo-holdout`;
- 1,000 random organizations.

The same raw Part VII rows were rerun with the working-tree package, using
`classify_titles()`, then `ceo_panel_continuity()` on synthid's EMP_ID, then
`ceo_rerank()`. Filings are scored as in `26-ceo-score.R`: a filing is right
when its set of CEOs matches the labels exactly.

| Run | ceo-sample (750) | ceo-holdout (126) | Both, minus October (95% CI) |
|---|---|---|---|
| October panel | 88.1% | 81.7% | |
| Step 09 and continuity, no ranker | 87.9% | 81.7% | -0.2 (-1.6, 1.0) |
| Ranker, replace mode (t1 = 0.2) | 81.7% | 80.2% | **-5.7 (-9.6, -1.8)** |
| Ranker, replace, with Schedule R network.x | 82.0% | 79.4% | -5.6 (-9.6, -1.6) |
| **Ranker, swap mode (t_add = 0.8)** | **89.5%** | **83.3%** | +1.4 (-0.8, 3.6) |

The intervals come from a paired bootstrap by organization (2,000 draws).

**Why replace mode loses here.**
- Of 86 filings it breaks, 53 are filings labeled as having no CEO, where it
  names one: part-time treasurers, pool managers, business agents and
  recorders. 49 of these are the ranker's own picks.
- These sets were labeled under the rule that a part-time or token-paid
  officer is never CEO. In these sets, step 09's low band is already 82%
  right (68% on the lab panel).
- The lab labels may treat these filings differently. Settle that
  definition before labeling a new holdout.

**Threshold.** Raising t1 (`59-ranker-threshold.R`) never beats running
without the ranker. The best value, t1 = 0.6, gives 85.7% and 81.7%.

**Swap mode.** The ranker may change who the CEO is, but not how many CEOs
there are:
- where step 09 named n CEOs, the ranker's top n are named;
- where step 09 named none, the top person is named only when the score is
  at least `t_add`.

| t_add | ceo-sample | ceo-holdout |
|---|---|---|
| 0.6 | 89.2% | 82.5% |
| 0.8 | 89.5% | 83.3% |
| 0.9 | 88.8% | 82.5% |
| never add | 88.3% | 80.2% |

Swap at t_add = 0.8 fixes 23 filings against October and breaks 11.

**Shipped.** `ceo_rerank()` gains `mode = c("swap", "replace")` and
`t_add = 0.8`, and swap is the default. Its errors are bounded: it never adds
a CEO to a filing step 09 left without one, except at a high score. Replace
mode is still available.

**Not yet known.** How swap mode scores on the lab's out-of-fold filings,
where replace mode lifts the low band from 68% to 83% (F-060). Rescore it
there before the next panel build.

**The random organizations** (9,371 filings, swap not yet included):
- **Same CEO set as October:** 92.5%. By band: high 99.9%, medium 99.2%,
  low 60.7%.
- **Filings with more than one CEO:** fall from 2.6% to 0.1%.
- **Filings naming any CEO:** rise from 44.8% to 47.7%.

**A larger holdout is needed.**
- Both labeled holdouts give intervals of about ±8 points on a paired
  change, while version-to-version changes are 1-5 points.
- Every difference sits in the low band. An organization's years are
  right or wrong together: design effect 3.4 at 5 years per organization,
  about 1.6 at 2.
- About 400 organizations from the lab's locked holdout, 2 years each and
  half drawn from the low band (about 800 filings), detect a 4-point
  low-band change at 80% power.

**Addendum: the older labels on the lab's CEO definition**
(`60-label-definitions.R`, `61-labdef-relabel.R`).
- **No filing carries both definitions.** Rounds 0 and 1 drew only from the
  probability components, so the legacy organizations were never relabeled.
- **The guides differ.** The older guide says "a title alone is never
  enough", and takes the paid head who runs operations when no one has an
  executive title. The lab guide names the CEO by title (decision A). It
  makes a paid president CEO unless they are a titular president (rule 4).
  It makes a membership organization's paid officer who runs it CEO
  (decision 2), and makes the parent's head the CEO of a headless subsidiary
  (decision 1).
- **Which breaks the definition explains.** Of the 55 people replace mode
  named wrongly, the lab guide would call 18 CEO and 8 are unclear. The other
  29 are wrong under either guide: pool managers, gambling managers, chairs
  at 1 h/wk, grand masters. Most sit in strata the lab panel rarely samples:
  clubs, lodges, veterans posts and university affiliates.
- **The relabel.** 74 filings were labeled with no CEO although a paid
  president is listed. Two blind labelers decided them under the lab guide.
  - They agreed on 62 (83.8%): 18 with a CEO, 44 without.
  - The 12 disagreements are union locals and a lodge where every officer
    takes a small stipend at 10 h/wk or less. A applied decision 2, B
    applied rule 4. They were adjudicated to B (no CEO), with A's reading
    scored as a sensitivity check. The adjudicator had seen the model
    outputs.
  - **Most of these filings stay without a CEO under the lab guide too:**
    56 of 74.
- **A gap in consensus.csv.** It holds only rows where both labelers agreed
  on every field, and none of the disagreements were decided.
  - Missing rows: 193 in `ceo-sample`, 45 in `ceo-holdout`.
  - Among them are 26 CEOs both labelers named (O030, O124, O130 and O133 in
    every year; the split was CEO vs DUAL).
  - Restored: every missing row where the labelers agree on the CEO flag, in
    `consensus-restored.csv`. 18 rows where they disagree on it stay out.

Filing CEO right, both sets (876 filings):

| Run | Original labels | Restored | Restored + lab definition | ... with labeler A's reading |
|---|---|---|---|---|
| October panel | 87.2% | 86.0% | 85.5% | 84.4% |
| Step 09, no ranker | 87.0% | 85.7% | 85.3% | 84.1% |
| Ranker, replace mode | 81.5% | 80.4% | 81.1% | 80.4% |
| Ranker, swap mode | 88.6% | 87.6% | 87.2% | 86.1% |
| Replace minus October | -5.7 (-9.6, -1.8) | -5.6 | -4.4 (-8.7, -0.2) | -4.0 (-8.2, 0.1) |
| Swap minus October | +1.4 (-0.8, 3.6) | +1.6 | +1.7 (-0.5, 4.0) | +1.7 (-0.5, 4.0) |

**Conclusion.**
- On the lab's definition, replace mode's loss shrinks by 1.3-1.7 points,
  about a quarter of it. The rest are real errors in organization types the
  lab panel under-samples.
- The ranking of the runs does not change, and swap stays the default.
- Restoring the dropped rows lowers every run by about 1.2 points. The
  2019-2023 CEO scores in the Performance article (88.1%, 81.7%) are
  therefore slightly high in absolute terms, though not in comparisons.

**Addendum: the open rows decided** (`62-decide-open-rows.R`).
- **What was decided.** All 238 open rows (193 in `ceo-sample`, 45 in the
  holdout), under the sets' own guide (`LABELING-GUIDE-ceo.md`).
- **The adjudicators.** Three blind adjudicators split the rows by
  organization. Each saw:
  - the case file;
  - both labelers' calls and notes;
  - the filing's agreed labels.

  None saw classifier output.
- **Decisions.** They sided with A on 111 rows and with B on 122. They
  decided 5 another way, and left 5 UNSURE (O090, "Director" on a 990-EZ).
  - All 26 CEOs both labelers named stay CEO.
  - Of the 18 rows where the labelers split on the CEO flag, 5 became CEO.
- **Where they are stored.** In `<set>/disagreements.csv`, the columns
  26-ceo-score.R reads.
- **consensus-decided.csv.** It holds every row of both sets, built as
  26-ceo-score.R builds consensus.csv.
- **Done since (see the last addendum).** 26-ceo-score.R has been rerun:
  consensus.csv and the `score-*.csv` files now use the decided labels.
- **The lab-definition relabel** (`consensus-labdef.csv`) now sits on
  `consensus-decided.csv`.

Filing CEO right on the decided labels:

| Run | ceo-sample (750) | ceo-holdout (126) | Both (878) | Change from October, both (95% CI) |
|---|---|---|---|---|
| October panel | 85.6% | 81.2% | 85.0% | |
| Step 09, no ranker | 85.3% | 81.2% | 84.7% | -0.2 (-1.7, 0.9) |
| Ranker, replace mode | 79.3% | 78.1% | 79.2% | -5.8 (-10.0, -1.6) |
| Ranker, swap mode | 87.2% | 82.0% | 86.4% | +1.5 (-0.9, 3.8) |
| Replace mode, decided + lab definition | 80.1% | 78.1% | 79.8% | -4.7 (-8.7, -0.5) |
| Swap mode, decided + lab definition | 87.1% | 80.5% | 86.1% | +1.6 (-0.8, 4.0) |

**What the decided labels change.**
- Every run loses about 2.2 points in absolute terms. The October panel is
  85.0% right on both sets, not 87.2%.
- The step-09 CEO scores the Performance article reports for these sets
  (88.1% and 81.7%) were high by about 2.5 and 0.5 points: filings whose CEO
  row was open were scored only on their agreed rows.
- The comparisons do not move. Replace mode loses significantly, by -5.8 on
  the sets' own definition and -4.7 on the lab's. Swap mode gains 1.5-1.6,
  not significantly.
- The decided labels match rows in 2 more filings (878 rather than 876).

**With and without paid staff** (decided labels;
`vintage-ceo-staffed-decided.csv`). Staffed means 3+ employees and a
full-time paid person (F-044).

| Run | Staffed (316 filings, 83 orgs) | Below the threshold (562, 154 orgs) |
|---|---|---|
| October panel | 88.0% | 83.3% |
| Step 09, no ranker | 88.3% (+0.3) | 82.7% (-0.5) |
| Ranker, replace mode | 85.1% (-2.8; -7.3, 1.3) | 75.8% (**-7.5; -13.7, -1.1**) |
| Ranker, swap mode | 89.9% (+1.9; -1.0, 5.0) | 84.5% (+1.2; -1.4, 4.1) |

- Replace mode's loss is mostly in organizations below the threshold.
- Swap mode is best in both groups, not significantly.

**Addendum: 26-ceo-score.R rerun on the decided labels; a board-office gap in the ranker.**
- **The rerun.** The labelers' batch files are not on this machine. 26-ceo-score.R now falls back to
  the repository copies (`labels-A.csv`, `labels-B.csv`) and reads a parquet output.
  - The labels and agreement files come out identical.
  - consensus.csv now holds every row (9,297 and 1,389) and equals consensus-decided.csv.
- **What was scored.** The current package as shipped: steps 01-09, continuity, then the ranker in swap
  mode (`vintage/new-swap.parquet` from 58-vintage-compare.R). Earlier score files held step 09 alone,
  from October 23.

| Set | Filings | Right CEO | CEO precision / recall | Role accuracy | Board role right |
|---|---|---|---|---|---|
| ceo-sample | 750 | 87.2% (was 88.1% on agreed rows, step 09) | 87.6 / 90.9 | 94.4% | 98.4% |
| ceo-holdout | 128 | 82.0% (was 81.7%) | 76.4 / 80.9 | 92.7% | 97.3% |

  These match 58's swap run on the decided labels (87.2% and 82.0%), as they should.
- **Weakest strata.** Of the 750, universities (70.0%) and veterans posts (74.0%) are the weakest.
  Of the held-out filings, ministries (56.2%, 16 filings) are the weakest.
- **The board-office gap, now fixed.**
  - **The bug.** `ceo_rerank()` gave a dropped CEO the role model's best non-CEO role. When that role
    was BOARD, `role.board` was left empty. The swap run had 144 such people among 11,868 filings.
    Replace mode shares the code path. In the scored sets, board-role accuracy came out NA.
  - **The fix.** A dropped CEO who becomes BOARD now gets an office from the title, by step 09's rules
    (`.board_office()`: past, assistant → MEMBER; vice → VICE CHAIR; president or chair → CHAIR;
    secretary or treasurer). A newly named CEO holds no board office, as in `apply_ceo_review()`.
  - **Checks.** After the fix, no BOARD row lacks an office and no CEO row has one. CEO picks are
    unchanged: the vintage outputs reproduce exactly.
- **Script inputs pinned.** 58, 59, 60 and 61 read the labels as they were before the decisions,
  now saved as `consensus-original.csv` in each set. Each was rerun, and every committed output
  reproduces.
- **Swap mode on the lab panel.** `63-swap-oof.R` scores it with 56's data, folds and out-of-fold
  ranker scores, with `t_add` fixed at the shipped 0.8. It needs `lab-panel/`, `net-features-v2/` and
  `lab-lowband/cand.rds`. None of these are on this machine or on S3, so it has not been run. The
  Performance article shows its table once `panel-results/eval-ceo-ranker-oof-swap.csv` exists.

### F-063 Swap mode on the lab panel, and a swap that may drop step 09's second CEO

**Swap mode out of fold** (`63-swap-oof.R`, run on the machine with the lab panel; same data, folds
and out-of-fold ranker scores as 56). Low band, 1,233 filings, scored with the lab's evaluator
(lenient on changeover years; exact-set scores below):

| Run | Right | Swaps | Misses | Extras | CEO named, board-run |
|---|---|---|---|---|---|
| Step 09 | 68.0% | 121 | 133 | 91 | 50 |
| Replace | 83.1% | 99 | 36 | 1 | 72 |
| Swap (t_add 0.8, shipped) | 74.5% | 76 | 91 | 97 | 51 |
| **Swap + drop (t_keep 0.9)** | **80.5%** | 98 | 91 | 0 | 51 |

- Swap against step 09: +6.5 points (paired organization bootstrap, 1.7 to 11). Against replace:
  -8.7 (-13.4 to -4.2). Lowering t_add to 0.5 only reaches 76.9%.
- Most of swap's gap to replace is extras: swap keeps step 09's number of CEOs, so it cannot remove
  a second CEO. All filings: step 09 86.7%, swap 88.8%, swap + drop 90.8%, replace 91.7%.

**Swap + drop.** `ceo_rerank()` gains `t_keep` (default 0, no change): in swap mode, where step 09
named two or more CEOs, the ranker's second and later picks stay CEO only at a score of at least
`t_keep`. The top pick always stays.
- **Lab panel:** +6.1 points over swap (3.3 to 9.6); 75 filings fixed, none broken. Against
  replace -2.6 (-6.4 to 0.9). t_keep 0.7 to 1.01 give the same 80.5%: in practice it always drops.
- **Older label sets** (`58-vintage-compare.R`, rerun here from S3; the existing runs reproduce
  F-062 exactly). Filing CEO right, both sets:

| Labels | Swap | Swap + drop | Drop - swap (95% CI) | Fixed | Broken |
|---|---|---|---|---|---|
| Original (876) | 88.6% | 86.9% | -1.7 (-3.1, -0.6) | 6 | 21 |
| Decided (878) | 86.4% | 85.1% | -1.4 (-3.0, 0.2) | 10 | 22 |

- The breaks are filings labeled with two CEOs where the drop keeps one: 21 filings in 17
  organizations, 8 of them in the `multi-CEO system` stratum, plus an orchestra, a museum, a ministry
  and two trade associations.

**The relabel** (`65-coceo-relabel.R`). Every filing where swap and swap + drop differ, under
either label version: 37 filings, 23 organizations. Two blind labelers decided them under the lab
guide (LABELING-GUIDE-round1.md and NETWORK-GUIDE.md), seeing only the original case files.
- They agreed on 30 (81.1%). The adjudicator, also blind to model output, settled the other 7
  (4 to A, 3 to B), mostly by working out each filing's fiscal year from dated titles.
- **Most of these filings have two real CEOs under the lab's definition too:** 25 of 37 have two
  or three, every one a changeover year (`ceo_note` outgoing), none co-CEOs. The multi-CEO
  system filings in the queue are mostly leadership changes, not several heads at once.
- Against the relabeled set (`LABELS=coceo`): swap 86.7%, swap + drop 85.1%; drop - swap -1.6
  (-3.1, 0.0); 10 fixed, 24 broken.

**Why the lab panel looked different.** The lab's evaluator (`lab_err` in 53) counts a filing
right when the pick is one of the labeled CEOs and no one else is named. Naming one of two
labeled CEOs is right, so dropping a labeled second CEO is never penalized. The older sets need
the exact set. Scored on the exact set (`63-swap-oof.R`, `eval-ceo-ranker-oof-swap-exact.csv`):

| Band | Step 09 | Replace | Swap | Swap + drop |
|---|---|---|---|---|
| Low (1,233) | 63.1% | 70.3% | 69.3% | 67.4% |
| All (3,737) | 84.7% | 87.0% | 86.7% | 86.1% |
| Labeled with 2+ CEOs (188) | 45.2% | 2.7% | 46.3% | 0.5% |

- Swap + drop against swap, low band, exact: 62 fixed, 86 broken.
- Replace's lead over swap shrinks from 8.6 points to 1.0: much of it was in filings where it
  names one of two labeled CEOs, which the lenient rule scores as right.

**Reading.** Dropping step 09's second CEO loses on both label sets once both are scored on the
exact set. `t_keep` stays in `ceo_rerank()` with its default of 0 (off). Swap stays the default:
on exact scoring it is within a point of replace on the lab panel and above it on the older sets.
The lab results that use `lab_err` (F-059, F-060, the Performance article's ranker table) count
half of a changeover year as right; read them as an upper bound on exact-set accuracy.
