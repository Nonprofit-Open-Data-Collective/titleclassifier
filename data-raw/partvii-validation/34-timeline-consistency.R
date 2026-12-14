# 34-timeline-consistency.R
# Calibrate the labeling system on the consistency of each organization's
# timeline (FINDINGS.md F-039; data-dev/refinement-lab/FEATURES-DESIGN.md
# section 14). Runs on the lab panel (32-lab-panel.R), with the roles step 09
# gave in the synthid build.
#
# Dimensions, per organization and pooled (probability components weighted by
# 1 / pi; legacy organizations reported apart):
# 1. CEO regime: zero / one (with transition years) / multiple, and sustained
#    moves zero->one, one->zero, one->multiple, multiple->one, or unstable.
# 2. CEO consistency: coverage, continuity of the person, blips, return spells,
#    and the error signatures, worst first:
#    - swap: the CEO changes while both people stay, with roles exchanged;
#    - miss: no CEO in a year between two years with the same CEO, who is on
#      the filing in another role;
#    - extra: a persistent second CEO (not a transition year);
#    - transition: two CEOs in the year one hands over to the other.
# 3. Board: seat persistence; person-years whose role disagrees with the
#    person's long-run role (2/3 of their OTHER years): seats identified,
#    likely missed, likely spurious; board size stability.
# 4. Titles: for each standard title, how often it stays the same next year
#    and, when it does, how often the role stays the same.
# 5. Churn: share of people retained / new / departed year to year (EMP_ID).
# 6. Pay volatility within a person: year-to-year pay jumps, paid <-> unpaid
#    switches, and whether a jump comes with a role change.
# 7. Proxy check on the hand-labeled legacy organizations (F-031 sample and
#    holdout): do the consistency scores track real accuracy, and do the
#    consistency signatures catch the real errors?
#
# Writes panel-results/timeline-*.csv and PARTVII_DIR/lab-panel/timeline-orgs.csv
# (one row per organization, least consistent first: a review queue).
#
#   Rscript data-raw/partvii-validation/34-timeline-consistency.R

suppressMessages({ library(data.table); library(arrow) })
options(datatable.optimize = 1)   # GForce shift() does not take list columns
PV   <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
LAB  <- file.path(PV, "lab-panel")
HERE <- "data-raw/partvii-validation"
RES  <- file.path(HERE, "panel-results")
orgs <- fread(file.path(LAB, "orgs.csv"))
x <- as.data.table(read_parquet(file.path(LAB, "people.parquet"),
       col_select = c("ein", "taxyr", "OBJECTID", "EMP_ID", "name.raw", "name", "title.standard", "title.raw",
                      "tot.comp", "tot.hours", "role.final", "role.board", "role.ceo", "formtype")))
x[, `:=`(role = fcoalesce(role.final, "NONE"), title = fcoalesce(title.standard, "(unmapped)"), paid = tot.comp > 0)]
setkey(x, ein, EMP_ID, taxyr)
grp <- orgs[, .(ein, weight, legacy = in_legacy, form_profile, size, holdout)]
wpct <- function(v, w) { ok <- !is.na(v) & !is.na(w); if (!any(ok)) NA_real_ else round(100 * sum(v[ok] * w[ok]) / sum(w[ok]), 1) }

# ---- per org-year CEO sets ------------------------------------------------------------
oy <- unique(x[, .(ein, taxyr)])
ceo <- x[role == "CEO", .(ceos = list(sort(unique(EMP_ID)))), by = .(ein, taxyr)]
oy <- merge(oy, ceo, by = c("ein", "taxyr"), all.x = TRUE)
oy[, ceos := lapply(ceos, function(v) if (is.null(v)) character(0) else v)]
oy[, n_ceo := lengths(ceos)]
setorder(oy, ein, taxyr)
# lag / lead of a list column within a group (shift() does not take NULL-holding lists)
lagl  <- function(l) c(list(character(0)), l[-length(l)])
leadl <- function(l) c(l[-1], list(character(0)))
oy[, `:=`(prev_ceos = lagl(ceos), next_ceos = leadl(ceos), prev_yr = shift(taxyr), next_yr = shift(taxyr, -1)), by = ein]
present <- x[, .(ids = list(unique(EMP_ID))), by = .(ein, taxyr)]
oy[present, on = c("ein", "taxyr"), ids := i.ids]
oy[, `:=`(prev_ids = lagl(ids), next_ids = leadl(ids)), by = ein]
has <- function(a, b) length(intersect(a, b)) > 0
# transition year: 2+ CEOs, one of them not CEO next year while another is (or
# the reverse looking back): a hand-over, not a second chief
oy[, transition := n_ceo >= 2 & mapply(function(c, p, n, py, ny, y) {
  out_next <- !is.na(ny) && ny == y + 1 && any(!c %in% n) && any(c %in% n)
  new_prev <- !is.na(py) && py == y - 1 && any(!c %in% p) && any(c %in% p)
  out_next || new_prev }, ceos, prev_ceos, next_ceos, prev_yr, next_yr, taxyr)]
oy[, eff := fifelse(transition, 1L, pmin(n_ceo, 2L))]

# error signatures
oy[, cons_next := !is.na(next_yr) & next_yr == taxyr + 1]
pair <- oy[cons_next == TRUE]
pair[, nx_ceos := next_ceos]; pair[, nx_ids := next_ids]
pair[, `:=`(both = n_ceo > 0 & lengths(nx_ceos) > 0)]
pair[, same_ceo := both & mapply(has, ceos, nx_ceos)]
# swap: CEO changes, the old CEO is still on next year's filing (not as CEO), and
# the new CEO was on this year's filing (not as CEO)
pair[, swap := both & !same_ceo & mapply(function(c0, c1, i0, i1) any(c0 %in% i1) && any(c1 %in% i0), ceos, nx_ceos, ids, nx_ids)]
# miss: no CEO in t, the same CEO in t-1 and t+1, and that person is on the t filing
oy[, miss := n_ceo == 0 & !is.na(prev_yr) & !is.na(next_yr) & prev_yr == taxyr - 1 & next_yr == taxyr + 1 &
            mapply(function(p, n, i) length(intersect(intersect(p, n), i)) > 0, prev_ceos, next_ceos, ids)]
oy[, gap_absent := n_ceo == 0 & !is.na(prev_yr) & !is.na(next_yr) & prev_yr == taxyr - 1 & next_yr == taxyr + 1 &
                  mapply(function(p, n, i) length(intersect(p, n)) > 0 && length(intersect(intersect(p, n), i)) == 0, prev_ceos, next_ceos, ids)]
oy[, extra := n_ceo >= 2 & !transition]

# ---- 1. CEO regime per organization -----------------------------------------------------
regime_of <- function(e) {
  if (length(e) == 1) return("single year")
  r <- rle(e); v <- r$values; l <- r$lengths
  # one-year runs between equal neighbors are blips: fold them in
  if (length(v) >= 3) for (k in 2:(length(v) - 1)) if (l[k] == 1 && v[k - 1] == v[k + 1]) v[k] <- v[k - 1]
  r <- rle(v); v <- r$values
  lab <- c("0" = "zero", "1" = "one", "2" = "multiple")[as.character(v)]
  if (length(v) == 1) return(lab[1])
  if (length(v) == 2) return(paste(lab, collapse = " -> "))
  "unstable"
}
reg <- oy[, .(years = .N, regime = regime_of(eff), modal_ceos = as.integer(names(which.max(table(eff)))),
              coverage = mean(n_ceo > 0), transition_years = sum(transition), extra_years = sum(extra),
              miss_years = sum(miss), gap_absent_years = sum(gap_absent)), by = ein]
ps <- pair[, .(ceo_pairs = sum(both), ceo_same = sum(same_ceo), swaps = sum(swap)), by = ein]
reg <- merge(reg, ps, by = "ein", all.x = TRUE)
reg[is.na(ceo_pairs), `:=`(ceo_pairs = 0L, ceo_same = 0L, swaps = 0L)]
reg[, ceo_continuity := fifelse(ceo_pairs > 0, ceo_same / ceo_pairs, NA_real_)]
# CEO spells: a person who is CEO in two separate runs (returns, or an error)
sp <- x[role == "CEO", .(spells = sum(diff(c(-9L, taxyr)) > 1)), by = .(ein, EMP_ID)]
reg[sp[, .(ceo_persons = .N, returns = sum(spells > 1)), by = ein], on = "ein", `:=`(ceo_persons = i.ceo_persons, ceo_returns = i.returns)]
reg[is.na(ceo_persons), `:=`(ceo_persons = 0L, ceo_returns = 0L)]

# ---- 2/3. person consecutive pairs, blips, long-run role ----------------------------------
x[, `:=`(yr1 = shift(taxyr, -1), role1 = shift(role, -1), title1 = shift(title, -1), comp1 = shift(tot.comp, -1),
         hrs1 = shift(tot.hours, -1), yr_1 = shift(taxyr), role_1 = shift(role)), by = .(ein, EMP_ID)]
pp <- x[!is.na(yr1) & yr1 == taxyr + 1]
x[, blip := !is.na(yr_1) & !is.na(yr1) & yr_1 == taxyr - 1 & yr1 == taxyr + 1 & role_1 == role1 & role != role1]
# long-run role from the person's OTHER years (leave one out), 3+ other years, 2/3 majority
lo <- x[, {
  n <- .N
  if (n < 4) list(taxyr = taxyr, cons = NA_character_) else {
    cons <- vapply(seq_len(n), function(i) { t <- table(role[-i]); m <- names(which.max(t)); if (max(t) / (n - 1) >= 2 / 3) m else NA_character_ }, "")
    list(taxyr = taxyr, cons = cons) }
}, by = .(ein, EMP_ID)]
x[lo, on = c("ein", "EMP_ID", "taxyr"), cons := i.cons]

brd <- x[, .(board_py = sum(role == "BOARD"),
             board_identified = sum(role == "BOARD" & cons %in% "BOARD"),
             board_missed = sum(role != "BOARD" & cons %in% "BOARD"),
             board_spurious = sum(role == "BOARD" & !is.na(cons) & cons != "BOARD"),
             ceo_identified = sum(role == "CEO" & cons %in% "CEO"),
             ceo_missed = sum(role != "CEO" & cons %in% "CEO"),
             ceo_spurious = sum(role == "CEO" & !is.na(cons) & cons != "CEO"),
             blips = sum(blip), ceo_blips = sum(blip & (role == "CEO" | role1 == "CEO"))), by = ein]
bp <- pp[role == "BOARD", .(board_pairs = .N, board_kept = sum(role1 == "BOARD")), by = ein]
bs <- x[role == "BOARD", .N, by = .(ein, taxyr)][, .(board_size_cv = if (.N > 1) sd(N) / mean(N) else NA_real_), by = ein]
reg <- Reduce(function(a, b) merge(a, b, by = "ein", all.x = TRUE), list(reg, brd, bp, bs))

# ---- 4. titles -----------------------------------------------------------------------------
tt <- pp[, .(pairs = .N, title_same = mean(title == title1), role_same_if_title_same = mean((role == role1)[title == title1]),
             role_same = mean(role == role1)), by = .(title)][pairs >= 30][order(-pairs)]
tt[, (2:5) := lapply(.SD, function(v) if (is.numeric(v) && max(v, na.rm = TRUE) <= 1) round(100 * v, 1) else v), .SDcols = 2:5]

# ---- 5. churn ------------------------------------------------------------------------------
ch <- oy[cons_next == TRUE, .(ein, taxyr, ids, nx_ids = next_ids)]
ch[, `:=`(n0 = lengths(ids), n1 = lengths(nx_ids), kept = mapply(function(a, b) length(intersect(a, b)), ids, nx_ids))]
ch[, `:=`(retained_next = kept / n1, departed = 1 - kept / n0)]
reg[ch[, .(churn_new = mean(1 - retained_next), churn_departed = mean(departed),
           churn_spikes = sum((1 - retained_next) > 0.8 & n1 >= 5)), by = ein], on = "ein",
    `:=`(churn_new = i.churn_new, churn_departed = i.churn_departed, churn_spikes = i.churn_spikes)]

# ---- 6. pay volatility within a person -----------------------------------------------------
pp[, `:=`(jump = abs(log1p(comp1) - log1p(tot.comp)), switch = (tot.comp > 0) != (comp1 > 0))]
pv <- pp[, .(pay_pairs = .N, big_jumps = sum(jump > log(2) & tot.comp > 0 & comp1 > 0), paid_switches = sum(switch),
             jumps_with_role_change = sum((jump > log(2) | switch) & role != role1)), by = ein]
reg <- merge(reg, pv, by = "ein", all.x = TRUE)
vol_role <- pp[tot.comp > 0 | comp1 > 0, .(pairs = .N, big_jump = round(100 * mean(jump > log(2) & tot.comp > 0 & comp1 > 0), 1),
                                           paid_switch = round(100 * mean(switch), 1),
                                           role_change_if_jump = round(100 * mean((role != role1)[jump > log(2) | switch]), 1),
                                           role_change_if_steady = round(100 * mean((role != role1)[!(jump > log(2) | switch)]), 1)),
               by = .(role)][order(-pairs)]

# ---- composite and review queue --------------------------------------------------------------
reg <- merge(reg, grp, by = "ein")
reg[, `:=`(board_persistence = board_kept / board_pairs,
           board_agree = board_identified / (board_identified + board_missed + board_spurious),
           ceo_agree = ceo_identified / (ceo_identified + ceo_missed + ceo_spurious))]
reg[, consistency := rowMeans(cbind(ceo_continuity, board_persistence, board_agree, ceo_agree,
                                    1 - pmin(1, blips / pmax(1, board_pairs + ceo_pairs))), na.rm = TRUE)]
reg[, severity := 5 * swaps + 3 * miss_years + 1 * extra_years + 0.5 * (ceo_blips + transition_years)]
setorder(reg, -severity, consistency)
fwrite(reg, file.path(LAB, "timeline-orgs.csv"))

# ---- pooled tables ---------------------------------------------------------------------------
pr <- reg[legacy == FALSE & years > 1]
regimes <- pr[, .(orgs = .N, weighted_share = round(100 * sum(weight) / sum(pr$weight), 1),
                  coverage = round(100 * weighted.mean(coverage, weight), 1),
                  ceo_continuity = round(100 * weighted.mean(ceo_continuity, weight, na.rm = TRUE), 1),
                  swaps_per_100_pairs = round(100 * sum(swaps * weight) / sum(pmax(ceo_pairs, 0) * weight), 2),
                  miss_years_per_100 = round(100 * sum(miss_years * weight) / sum(years * weight), 2),
                  extra_years_per_100 = round(100 * sum(extra_years * weight) / sum(years * weight), 2),
                  transition_years_per_100 = round(100 * sum(transition_years * weight) / sum(years * weight), 2)),
              by = regime][order(-orgs)]
dims <- pr[, .(
  ceo_continuity = wpct(ceo_continuity, weight), ceo_coverage = wpct(coverage, weight),
  ceo_agree_longrun = wpct(ceo_agree, weight), board_persistence = wpct(board_persistence, weight),
  board_agree_longrun = wpct(board_agree, weight),
  board_missed_share = round(100 * sum(board_missed * weight, na.rm = TRUE) / sum((board_identified + board_missed) * weight, na.rm = TRUE), 2),
  board_spurious_share = round(100 * sum(board_spurious * weight, na.rm = TRUE) / sum((board_identified + board_spurious) * weight, na.rm = TRUE), 2),
  churn_new = wpct(churn_new, weight), churn_departed = wpct(churn_departed, weight))]
dims_by <- pr[, .(orgs = .N, ceo_continuity = wpct(ceo_continuity, weight), board_persistence = wpct(board_persistence, weight),
                  ceo_agree = wpct(ceo_agree, weight), board_agree = wpct(board_agree, weight), churn_new = wpct(churn_new, weight)),
              by = .(form_profile, size)][order(form_profile, size)]
fwrite(regimes, file.path(RES, "timeline-regimes.csv")); fwrite(melt(dims, measure.vars = names(dims)), file.path(RES, "timeline-dimensions.csv"))
fwrite(dims_by, file.path(RES, "timeline-dimensions-by-stratum.csv")); fwrite(tt, file.path(RES, "timeline-titles.csv"))
fwrite(vol_role, file.path(RES, "timeline-pay-volatility.csv"))

# ---- 7. proxy check against the hand labels ---------------------------------------------------
lab <- rbind(fread(file.path(HERE, "ceo-sample", "consensus.csv"))[, set := "ceo-sample"],
             fread(file.path(HERE, "ceo-holdout", "consensus.csv"))[, set := "ceo-holdout"], fill = TRUE)
nm <- function(s) gsub("[^A-Z]", "", toupper(s))
lab[, key := paste(OBJECTID, nm(person))]
x[, key := paste(OBJECTID, nm(name.raw))]
x[, key2 := paste(OBJECTID, nm(name))]
lab[x[!duplicated(key)], on = "key", `:=`(ein = i.ein, EMP_ID = i.EMP_ID, step09 = i.role, taxyr = i.taxyr)]
lab[is.na(EMP_ID), c("ein", "EMP_ID", "step09", "taxyr") := x[!duplicated(key2)][.SD, on = c(key2 = "key"), .(ein, EMP_ID, role, taxyr)]]
match_rate <- lab[, mean(!is.na(EMP_ID))]
lm <- lab[!is.na(EMP_ID)]
lm[, `:=`(lab_ceo = ceo %in% TRUE, s_ceo = step09 == "CEO", lab_board = role %in% c("BOARD", "DUAL"), s_board = step09 == "BOARD")]
# error types per labeled filing (severity order of section 14)
fe <- lm[, .(lab_has = any(lab_ceo), s_has = any(s_ceo), hit = any(lab_ceo & s_ceo),
             s_wrong = any(s_ceo & !lab_ceo)), by = .(OBJECTID, ein, taxyr, set)]
fe[, err := fcase(!lab_has & !s_has, "right: none", lab_has & hit & !s_wrong, "right",
                  lab_has & !hit & s_has, "swap", lab_has & !s_has, "miss",
                  lab_has & hit & s_wrong, "extra", !lab_has & s_has, "CEO in board-run", default = "?")]
# do the timeline signatures catch them? join the org-year signatures
fe[oy, on = c("ein", "taxyr"), `:=`(sig_miss = i.miss, sig_extra = i.extra, sig_trans = i.transition)]
sw <- pair[swap == TRUE, .(ein, taxyr)]; sw <- rbind(sw, sw[, .(ein, taxyr = taxyr + 1L)])
fe[, sig_swap := paste(ein, taxyr) %chin% sw[, paste(ein, taxyr)]]
cb <- x[blip == TRUE & (role == "CEO" | role1 == "CEO"), unique(paste(ein, taxyr))]
fe[, sig_blip := paste(ein, taxyr) %chin% cb]
fe[, flagged := sig_swap | sig_miss | sig_extra | sig_blip]
catch <- fe[, .(filings = .N, flagged = sum(flagged), flagged_share = round(100 * mean(flagged), 1)), by = err][order(-filings)]
# org level: consistency vs accuracy
oa <- fe[, .(filings = .N, ceo_right = mean(err %in% c("right", "right: none"))), by = ein]
ob <- lm[, .(board_recall = sum(lab_board & s_board) / max(1, sum(lab_board)),
             board_precision = sum(lab_board & s_board) / max(1, sum(s_board))), by = ein]
ov <- Reduce(function(a, b) merge(a, b, by = "ein"), list(oa, ob, reg[, .(ein, consistency, ceo_continuity, board_persistence, severity)]))
cors <- ov[, .(ceo_right_vs_consistency = cor(ceo_right, consistency, method = "spearman", use = "complete.obs"),
               ceo_right_vs_severity = cor(ceo_right, severity, method = "spearman", use = "complete.obs"),
               board_recall_vs_persistence = cor(board_recall, board_persistence, method = "spearman", use = "complete.obs"))]
ov[, tertile := cut(frank(consistency, na.last = "keep") / sum(!is.na(consistency)), c(0, 1/3, 2/3, 1), labels = c("least consistent", "middle", "most consistent"))]
tert <- ov[!is.na(tertile), .(orgs = .N, ceo_right = round(100 * mean(ceo_right), 1), board_recall = round(100 * mean(board_recall), 1),
                              board_precision = round(100 * mean(board_precision), 1)), by = tertile][order(tertile)]
fwrite(catch, file.path(RES, "timeline-proxy-catch.csv")); fwrite(tert, file.path(RES, "timeline-proxy-tertiles.csv"))

# ---- report ------------------------------------------------------------------------------------
cat(sprintf("lab panel: %d orgs (%d legacy), %d org-years, %d person-years\n\n", nrow(reg), sum(reg$legacy), nrow(oy), nrow(x)))
cat("== CEO regimes (probability components, weighted) ==\n"); print(regimes)
cat("\n== consistency dimensions (weighted %) ==\n"); print(melt(dims, measure.vars = names(dims)))
cat("\n== by form and size ==\n"); print(dims_by)
cat("\n== titles: same next year, and role kept when the title is kept (top 40 by pairs) ==\n"); print(head(tt, 40))
sel <- c("BOARD PRESIDENT", "BOARD VICE PRESIDENT", "BOARD SECRETARY", "BOARD TREASURER", "CHIEF EXECUTIVE OFFICER", "EXECUTIVE DIRECTOR",
         "CHIEF FINANCIAL OFFICER", "CHIEF OPERATING OFFICER", "CHANCELLOR", "LIBRARIAN", "PRESIDENT", "DIRECTOR", "BOARD MEMBER")
cat("\n== selected titles ==\n"); print(tt[title %in% sel])
cat("\n== pay volatility within a person, by role ==\n"); print(vol_role)
cat(sprintf("\n== proxy check: %d labeled rows, %.1f%% matched to the panel by filing + name ==\n", nrow(lab), 100 * match_rate))
cat("labeled filings by error type, and how many the timeline signatures flag:\n"); print(catch)
cat("\nSpearman, across labeled orgs:\n"); print(cors)
cat("\nby consistency tertile:\n"); print(tert)
