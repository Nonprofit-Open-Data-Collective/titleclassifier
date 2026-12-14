# label-stability.R: how stable is the label CEO sequence within an organization?
# Bounds what joint (panel) decoding can give. Uses labels only for measurement.
suppressMessages(library(data.table))
setwd("~/Documents/PARTVII/lab-lowband/panel")
p <- readRDS("../cand.rds"); fl <- readRDS("../filings.rds"); base <- readRDS("../baseline-err.rds")
p[, mk := (t_date | t_interim | t_former) & (t_head | own_rank <= 2)]
s <- p[, .(lab = paste(sort(EMP_ID[l]), collapse = "+"), s9hm = paste(sort(EMP_ID[s9_pick]), collapse = "+"),
           band2 = band2[1], why2 = why2[1], mark = any(mk), anynew = any(l & !listed_prev)), by = .(org_id, yr, OBJECTID)]
setorder(s, org_id, yr)
s[, `:=`(lab_prev = shift(lab), lab_next = shift(lab, -1), gap = yr - shift(yr), band_prev = shift(band2), band_next = shift(band2, -1),
         s9_prev = shift(s9hm), s9_next = shift(s9hm, -1)), by = org_id]
s[, change := !is.na(lab_prev) & lab != lab_prev]; s[, mark2 := mark | shift(mark, fill = FALSE), by = org_id]
s[base, on = "OBJECTID", err := i.err]
o <- list()
tr <- s[!is.na(lab_prev)]
o$transitions <- tr[, .(org_year_pairs = .N, label_changes = sum(change), change_pct = round(100 * mean(change), 1),
                        none_to_none = sum(lab == "" & lab_prev == ""), person_stays = sum(!change & lab != ""))]
o$orgs <- s[, .(n_changes = sum(change)), by = org_id][, .(orgs = .N, zero_change = sum(n_changes == 0), mean_changes = round(mean(n_changes), 2),
                                                           changes_per_org_year = round(sum(n_changes) / nrow(s), 3))]
o$change_by_band <- tr[, .(pairs = .N, change_pct = round(100 * mean(change), 1)), by = band2]
o$change_by_mark <- tr[, .(pairs = .N, change_pct = round(100 * mean(change), 1)), by = .(mark_this_or_prev = mark2)]
# ceiling for structure: filing label equals a neighbor's label
s[, same_nb := (!is.na(lab_prev) & lab == lab_prev) | (!is.na(lab_next) & lab == lab_next)]
o$copyable <- s[, .(filings = .N, label_equals_a_neighbor_pct = round(100 * mean(same_nb), 1),
                    equals_prev_pct = round(100 * mean(!is.na(lab_prev) & lab == lab_prev), 1)), by = band2]
# step 09 low-band errors: is the label CEO set identical to step 09's pick in a high/medium neighbor year?
le <- s[band2 == "low" & !err %in% c("right", "right_none")]
le[, nb_fix := (!is.na(s9_prev) & band_prev %in% c("high", "medium") & lab == s9_prev) | (!is.na(s9_next) & band_next %in% c("high", "medium") & lab == s9_next)]
le[, lab_eq_nb := same_nb]
o$low_errors <- le[, .(errors = .N, label_equals_neighbor_label = sum(lab_eq_nb), label_equals_hm_neighbor_s9 = sum(nb_fix)), by = err]
for (nm in names(o)) { cat("\n==", nm, "\n"); print(o[[nm]]) }
fwrite(rbindlist(lapply(names(o), function(nm) data.table(table = nm, txt = capture.output(print(o[[nm]]))))), "label-stability.csv")
