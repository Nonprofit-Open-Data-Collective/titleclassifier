# 37-baseline-eval.R
# Model 0: today's step 09, scored by the lab's evaluator (lab-eval-helpers.R)
# on the lab panel (F-037). This is the number every later model must beat
# (FINDINGS.md F-041).
#
# Development numbers use the folds only. The locked holdout is scored only
# when asked (`Rscript ... holdout`), for certification, so that repeated
# looks do not tune the lab to it.
#
# Step 09 roles here are the synthid build's (titleclassifier 1ffb8af plus the
# F-034 chancellor rule): rerun step 09 on the panel before comparing a new
# package version.
#
#   Rscript data-raw/partvii-validation/37-baseline-eval.R [holdout]

suppressMessages({ library(data.table); library(arrow) })
source("data-raw/partvii-validation/lab-eval-helpers.R")
PV  <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
LAB <- file.path(PV, "lab-panel")
RES <- "data-raw/partvii-validation/panel-results"
use_holdout <- "holdout" %in% commandArgs(trailingOnly = TRUE)

orgs <- fread(file.path(LAB, "orgs.csv"))
splits <- orgs[, .(ein, split = fifelse(holdout, "holdout", "folds"))]
x <- as.data.table(read_parquet(file.path(LAB, "people.parquet"),
       col_select = c("ein", "taxyr", "OBJECTID", "name.raw", "name", "title.raw", "role.final", "role.ceo")))
x[is.na(name.raw) | trimws(name.raw) == "", name.raw := name]
pred <- x[, .(ein, taxyr, OBJECTID, name = name.raw, title.raw, role = fcoalesce(role.final, "STAFF"),
              ceo_path = role.ceo, p_ceo = NA_real_)]

keep <- if (use_holdout) c("folds", "holdout") else "folds"
labels <- lab_labels()
match_all <- lab_eval(pred, labels, splits = splits)$match_rate   # matching, over every labeled org
# score only the organizations in the requested splits: the holdout never
# enters a development run, not even the confusion table
e <- lab_eval(pred[ein %in% splits[split %in% keep, ein]], labels, model = "model 0 (step 09)", splits = splits)
e$match_rate <- match_all
lab_print(e)

# timeline consistency (F-039), probability components only, weighted
tl <- fread(file.path(LAB, "timeline-orgs.csv"))[legacy == FALSE & years > 1]
tl[splits, on = "ein", split := i.split]
wp <- function(v, w) round(100 * sum((v * w)[!is.na(v)]) / sum(w[!is.na(v)]), 1)
cons <- tl[split %in% keep, .(orgs = .N, ceo_continuity = wp(ceo_continuity, weight), ceo_agree_longrun = wp(ceo_agree, weight),
                              board_persistence = wp(board_persistence, weight), board_agree_longrun = wp(board_agree, weight),
                              swaps_per_100_ceo_pairs = round(100 * sum(swaps * weight) / sum(ceo_pairs * weight), 2),
                              ceo_blips_per_100_org_years = round(100 * sum(ceo_blips * weight) / sum(years * weight), 2)), by = split]
cat("\ntimeline consistency (weighted to the population):\n"); print(cons)

tag <- if (use_holdout) "-with-holdout" else ""
fwrite(e$ceo, file.path(RES, sprintf("eval-model0-ceo%s.csv", tag)))
fwrite(e$confidence, file.path(RES, sprintf("eval-model0-confidence%s.csv", tag)))
fwrite(rbind(e$board[, .(split, set, measure = "board", rows, a = recall, b = precision)],
             e$role[, .(split, set, measure = "role agree", rows, a = agree, b = NA)]), file.path(RES, sprintf("eval-model0-board-role%s.csv", tag)))
fwrite(cons, file.path(RES, sprintf("eval-model0-consistency%s.csv", tag)))
