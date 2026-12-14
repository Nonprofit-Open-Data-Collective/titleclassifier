# 35-regime-diagnostics.R
# How far to trust two CEO regimes from the timeline scorecard (F-040):
#
# one -> zero: an organization has a CEO, then none for the rest of the panel.
#   Each organization gets the first explanation that fits, in its zero years:
#   - last CEO still listed, same title    the person and title persist but the
#                                          label dropped: likely a step 09 error
#   - last CEO still listed, new title     they moved roles (to the board, or
#                                          emeritus): plausible, check the pay
#   - moved to the 990-EZ                  the zero years are 990-EZ filings,
#                                          where CEO evidence is thin (F-029)
#   - unlabeled paid executive title       someone paid holds an executive-
#                                          sounding title and is not the CEO
#   - nobody paid                          became volunteer-run: plausibly real
#   - other
# multiple CEOs: in the years with 2+ CEOs, which titles are paired, are both
#   paid, and does the pair persist (the same two people year after year)?
#
# Needs 32-lab-panel.R and 34-timeline-consistency.R output.
#   Rscript data-raw/partvii-validation/35-regime-diagnostics.R

suppressMessages({ library(data.table); library(arrow) })
PV  <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
LAB <- file.path(PV, "lab-panel")
RES <- "data-raw/partvii-validation/panel-results"
reg <- fread(file.path(LAB, "timeline-orgs.csv"))
x <- as.data.table(read_parquet(file.path(LAB, "people.parquet"),
       col_select = c("ein", "taxyr", "formtype", "EMP_ID", "title.standard", "tot.comp", "tot.hours", "role.final")))
x[, `:=`(role = fcoalesce(role.final, "NONE"), title = fcoalesce(title.standard, "(unmapped)"))]
exec_re <- "EXECUTIVE|CEO|PRESIDENT|DIRECTOR|ADMINISTRATOR|MANAGER|CHIEF|SUPERINTENDENT|HEAD|PASTOR|RECTOR|DEAN"
wsum <- function(d, by) d[, .(orgs = .N, weighted_pct = round(100 * sum(weight, na.rm = TRUE) / sum(d$weight, na.rm = TRUE), 1)), by = by][order(-orgs)]

# ---- one -> zero -------------------------------------------------------------------
oz <- reg[regime == "one -> zero", .(ein, weight, legacy, form_profile)]
cy <- x[role == "CEO", .(last_ceo_year = max(taxyr)), by = ein]
oz <- merge(oz, cy, by = "ein")
last <- x[role == "CEO"][cy, on = .(ein, taxyr = last_ceo_year), nomatch = 0L][, .(ein, EMP_ID, ceo_title = title)]
after <- x[oz[, .(ein, last_ceo_year)], on = "ein"][taxyr > last_ceo_year]
diag <- after[, {
  me <- EMP_ID %chin% last[.BY, on = "ein", EMP_ID]
  ct <- last[.BY, on = "ein", ceo_title]
  .(zero_years = uniqueN(taxyr),
    still_same_title = any(me & title %chin% ct),
    still_new_title = any(me & !title %chin% ct),
    still_role = paste(sort(unique(role[me])), collapse = "/"),
    to_ez = all(formtype == "990EZ"),
    paid_exec = any(tot.comp > 0 & grepl(exec_re, title) & !me),
    anyone_paid = any(tot.comp > 0))
}, by = ein]
oz <- merge(oz, diag, by = "ein")
oz[, why := fcase(still_same_title, "last CEO still listed, same title",
                  still_new_title, "last CEO still listed, new title",
                  to_ez, "moved to the 990-EZ",
                  paid_exec, "unlabeled paid executive title",
                  !anyone_paid, "nobody paid",
                  default = "other")]
oz_tab <- wsum(oz[legacy == FALSE], "why")
fwrite(oz_tab, file.path(RES, "regime-one-to-zero.csv"))
# what the last CEO is called, and labeled, once the label drops
same <- x[oz[why == "last CEO still listed, same title", .(ein, last_ceo_year)], on = "ein"][taxyr > last_ceo_year][
  last, on = c("ein", "EMP_ID"), nomatch = 0L][title == ceo_title]
same_tab <- same[, .(person_years = .N, orgs = uniqueN(ein)), by = .(title, role, form = formtype)][order(-person_years)]

# ---- multiple CEOs --------------------------------------------------------------------
mc <- x[role == "CEO"][, if (.N >= 2) .SD, by = .(ein, taxyr)]
pairs <- mc[, .(titles = paste(sort(unique(title)), collapse = " + "), n = .N, paid = sum(tot.comp > 0),
                ids = paste(sort(EMP_ID), collapse = "|")), by = .(ein, taxyr)]
pairs[reg, on = "ein", `:=`(regime = i.regime, weight = i.weight)]
setorder(pairs, ein, taxyr)
pairs[, same_pair_next := shift(ids, -1) == ids & shift(taxyr, -1) == taxyr + 1, by = ein]
mc_tab <- pairs[, .(org_years = .N, orgs = uniqueN(ein), all_paid = round(100 * mean(paid == n), 1),
                    same_pair_next_year = round(100 * mean(same_pair_next, na.rm = TRUE), 1)), by = titles][order(-org_years)]
mc_reg <- pairs[, .(org_years = .N, orgs = uniqueN(ein), all_paid = round(100 * mean(paid == n), 1),
                    same_pair_next_year = round(100 * mean(same_pair_next, na.rm = TRUE), 1)), by = regime][order(-org_years)]
fwrite(mc_tab, file.path(RES, "regime-multiple-titles.csv"))

cat(sprintf("== one -> zero: %d organizations (%d outside legacy) ==\n", nrow(oz), sum(!oz$legacy)))
print(oz_tab)
cat("\nzero years after the last CEO year: median", median(oz$zero_years), "\n")
cat("\nlast CEO still listed with the same title: what step 09 calls them in the zero years\n"); print(head(same_tab, 15))
cat("\n== multiple CEOs: org-years with 2+ CEOs, by regime ==\n"); print(mc_reg)
cat("\ntitle pairs (top 25)\n"); print(head(mc_tab, 25))

# ---- signal: an executive title disappears (R43) ----------------------------------------
# org-years where a title used for the CEO last year is gone this year
setorder(x, ein, taxyr)
ct <- x[role == "CEO", .(ceo_titles = list(unique(title)), ceo_ids = list(unique(EMP_ID))), by = .(ein, taxyr)]
yt <- x[, .(titles = list(unique(title)), ids = list(unique(EMP_ID)), ceo_now = list(unique(EMP_ID[role == "CEO"]))), by = .(ein, taxyr)]
tl <- ct[, .(ein, taxyr = taxyr + 1L, ceo_titles, ceo_ids)][yt, on = c("ein", "taxyr"), nomatch = 0L]
tl[, lost := mapply(function(a, b) !any(a %in% b), ceo_titles, titles)]
tl[, change := fcase(!lost, "CEO title kept",
                     mapply(function(o, n) length(n) > 0 && !any(o %in% n), ceo_ids, ceo_now), "title lost, new CEO person",
                     mapply(function(o, n) any(o %in% n), ceo_ids, ceo_now), "title lost, same CEO retitled",
                     default = "title lost, no CEO named")]
tl_tab <- tl[, .N, by = change][, pct := round(100 * N / sum(N), 2)][order(-N)]
succ <- tl[, .(new_person = mapply(function(o, n) length(n) > 0 && !any(o %in% n), ceo_ids, ceo_now), lost)][new_person == TRUE]
cat("\n== a CEO title from last year is gone (org-years with a CEO last year) ==\n"); print(tl_tab)
cat(sprintf("in CEO successions (a new person named CEO), the old CEO title is gone %.1f%% of the time; in other years %.1f%%\n",
            100 * mean(succ$lost), 100 * tl[!mapply(function(o, n) length(n) > 0 && !any(o %in% n), ceo_ids, ceo_now), mean(lost)]))

# ---- signal: pay starts or stops under a stable unique title (R44) ---------------------------
# person with the same single title for 2+ consecutive years, unpaid (or paid),
# then the pay flips the next year with the same single title (no title added)
pt <- x[, .(title = paste(sort(unique(title)), collapse = " + "), n_titles = uniqueN(title), paid = any(tot.comp > 0),
            role = role[1]), by = .(ein, EMP_ID, taxyr)]
setorder(pt, ein, EMP_ID, taxyr)
pt[, `:=`(t1 = shift(title), t2 = shift(title, 2), p1 = shift(paid), p2 = shift(paid, 2), r1 = shift(role),
          y1 = shift(taxyr), y2 = shift(taxyr, 2)), by = .(ein, EMP_ID)]
ps <- pt[!is.na(y2) & y1 == taxyr - 1 & y2 == taxyr - 2 & n_titles == 1 & title == t1 & t1 == t2 & p1 == p2]
ps[, flip := fcase(paid & !p1, "unpaid -> paid", !paid & p1, "paid -> unpaid", default = "no change")]
ps_tab <- ps[, .(person_years = .N, role_changes = sum(role != r1), role_change_pct = round(100 * mean(role != r1), 1)), by = flip][order(-person_years)]
cat("\n== same single title 3 years running; pay flips in the third (R44) ==\n"); print(ps_tab)
cat("\nrole moves on a pay flip, top 10:\n"); print(ps[flip != "no change" & role != r1, .N, by = .(from = r1, to = role, flip)][order(-N)][1:10])
fwrite(tl_tab, file.path(RES, "signal-exec-title-lost.csv")); fwrite(ps_tab, file.path(RES, "signal-pay-onset.csv"))

# ---- signal: hours change under a stable unique title (R44) ---------------------------------
ph <- x[, .(title = paste(sort(unique(title)), collapse = " + "), n_titles = uniqueN(title),
            hrs = max(tot.hours, na.rm = TRUE), paid = any(tot.comp > 0), role = role[1]), by = .(ein, EMP_ID, taxyr)]
ph[!is.finite(hrs), hrs := NA]
setorder(ph, ein, EMP_ID, taxyr)
ph[, `:=`(t1 = shift(title), t2 = shift(title, 2), h1 = shift(hrs), h2 = shift(hrs, 2), p1 = shift(paid), r1 = shift(role),
          y1 = shift(taxyr), y2 = shift(taxyr, 2)), by = .(ein, EMP_ID)]
hs <- ph[!is.na(y2) & y1 == taxyr - 1 & y2 == taxyr - 2 & n_titles == 1 & title == t1 & t1 == t2 & !is.na(hrs) & !is.na(h1) & !is.na(h2) &
         abs(h1 - h2) < 10]
hs[, shift := fcase(h1 < 35 & hrs >= 35, "up to full time", h1 >= 35 & hrs < 35, "down from full time",
                    abs(hrs - h1) >= 20, "other 20+ h change", default = "no change")]
hs[, with_pay := fifelse(paid != p1, "pay flips too", "pay steady")]
hs_tab <- hs[, .(person_years = .N, role_change_pct = round(100 * mean(role != r1), 1)), by = .(shift, with_pay)][order(shift, with_pay)]
cat("\n== same single title 3 years running, steady hours, then hours shift in the third ==\n"); print(hs_tab)
fwrite(hs_tab, file.path(RES, "signal-hours-shift.csv"))
