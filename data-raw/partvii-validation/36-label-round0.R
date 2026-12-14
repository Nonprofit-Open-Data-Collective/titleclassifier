# 36-label-round0.R
# Round-0 labeling draw for the refinement lab (framework section 6), by
# PANEL: 200 organizations from the lab panel's random component (F-037), each
# labeled in every year it filed. A labeler reading an organization's whole
# timeline is much faster per filing than single filings, and the labels can
# use the other years, as a careful human would.
#
# 160 organizations outside the locked holdout and 40 inside, seed 2036.
# An organization's labeling probability = P(in the random stream) x P(picked
# here); every filing of a picked organization is labeled, so a filing's
# probability is its organization's. Estimates from these labels cluster by
# organization (about 7.7 filings each): report standard errors by org.
#
# Writes PARTVII_DIR/lab-panel/label-round0-orgs.csv (one row per org) and
# label-round0-filings.csv (one row per filing to label). Labelers must not see
# step 09's labels (echo control, FEATURES-DESIGN section 6).
#
#   Rscript data-raw/partvii-validation/36-label-round0.R

suppressMessages({ library(data.table); library(arrow) })
PV  <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
LAB <- file.path(PV, "lab-panel")
o <- fread(file.path(LAB, "orgs.csv"))
f <- as.data.table(read_parquet(file.path(LAB, "filings.parquet")))
set.seed(2036)
rnd <- o[in_random == TRUE]
pick <- rbind(rnd[holdout == FALSE][sample(.N, min(.N, 160))], rnd[holdout == TRUE][sample(.N, min(.N, 40))])
pick[, p_pick := fifelse(holdout, min(40, sum(rnd$holdout)) / sum(rnd$holdout), min(160, sum(!rnd$holdout)) / sum(!rnd$holdout))]
pick[, p_label := p_random * p_pick]
fl <- f[pick[, .(ein, p_label)], on = "ein"]
fwrite(pick[, .(ein, org.name, form_profile, size, n_years, holdout, fold, p_label)][order(holdout, ein)], file.path(LAB, "label-round0-orgs.csv"))
fwrite(fl[, .(ein, taxyr, OBJECTID, formtype, people, holdout, fold, p_label)][order(holdout, ein, taxyr)], file.path(LAB, "label-round0-filings.csv"))
old <- file.path(LAB, "label-round0.csv"); if (file.exists(old)) file.remove(old)
cat(sprintf("round-0: %d organizations (%d held out), %d filings, %d person-years\n",
            nrow(pick), sum(pick$holdout), nrow(fl), sum(fl$people)))
print(pick[, .N, by = .(form_profile)]); print(summary(fl[, .N, by = ein]$N))
