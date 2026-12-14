# 43-label-round1.R
# Round-1 labeling draw for the refinement lab (FINDINGS.md F-044, F-045): 200
# more organizations, labeled in every year they filed, weighted toward
# staffed organizations, where the CEO question has a knowable answer and
# where model 0's fixable errors (co-CEO extras, swaps) are.
#
# Frame: the lab panel's organizations outside the locked holdout, not
# excluded, and not already in round-0. Two strata, drawn without replacement:
#   likely staffed  $1m+ in expenses, or a median of 3+ paid Part VII people  150
#   other           everyone else                                              50
# The strata are rough guesses from the panel's organization summary; scoring
# still uses the per-filing staffed rule of F-044 (40-round0-score.R).
#
# An organization's probability: p_pick (its stratum's sampling fraction,
# within the frame) and the panel's own inclusion probability pi. The weight
# 1 / (pi * p_pick) estimates the population the panel represents, less the
# 160 round-0 organizations, which are a random subset. Folds come from the
# panel (orgs.csv), so round-0 and round-1 share them.
#
# Writes PARTVII_DIR/lab-panel/label-round1-orgs.csv and
# label-round1-filings.csv. Labelers must not see step 09's labels.
#
#   Rscript data-raw/partvii-validation/43-label-round1.R

suppressMessages({ library(data.table); library(arrow) })
PV  <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
LAB <- file.path(PV, "lab-panel")
N_STAFFED <- 150L; N_OTHER <- 50L

o  <- fread(file.path(LAB, "orgs.csv"))
f  <- as.data.table(read_parquet(file.path(LAB, "filings.parquet")))
r0 <- fread(file.path(LAB, "label-round0-orgs.csv"))

frame <- o[excluded == FALSE & holdout == FALSE & !ein %in% r0$ein]
frame[, stratum := fifelse(size %in% c("$1m-10m", "$10m-100m", "$100m+") | fcoalesce(as.numeric(med_paid), 0) >= 3,
                           "likely staffed", "other")]
n_want <- c(`likely staffed` = N_STAFFED, other = N_OTHER)

set.seed(2037)
pick <- frame[, .SD[sample(.N, min(.N, n_want[[.BY$stratum]]))], by = stratum]
pick[frame[, .N, by = stratum], on = "stratum", p_pick := pmin(1, n_want[stratum] / i.N)]
pick[, `:=`(p_label = pi * p_pick, weight = 1 / (pi * p_pick))]

fl <- f[pick[, .(ein, stratum, p_label)], on = "ein"]
fwrite(pick[, .(ein, org.name, stratum, form_profile, size, n_years, med_paid, holdout, fold, pi, p_pick, p_label, weight)][order(stratum, ein)],
       file.path(LAB, "label-round1-orgs.csv"))
fwrite(fl[, .(ein, taxyr, OBJECTID, formtype, people, stratum, holdout, fold, p_label)][order(ein, taxyr)],
       file.path(LAB, "label-round1-filings.csv"))

cat(sprintf("frame: %d organizations (%d likely staffed)\n", nrow(frame), frame[stratum == "likely staffed", .N]))
cat(sprintf("round-1: %d organizations, %d filings, %d person-years (round-0: 200 orgs, 1,560 filings, 16,050 rows)\n\n",
            nrow(pick), nrow(fl), sum(fl$people)))
print(pick[, .(orgs = .N, p_pick = round(p_pick[1], 3), filings = sum(n_years)), by = stratum])
cat("\nby size:\n"); print(pick[, .N, by = .(stratum, size)][order(stratum, size)])
cat("\nby fold:\n"); print(pick[, .N, by = fold][order(fold)])
