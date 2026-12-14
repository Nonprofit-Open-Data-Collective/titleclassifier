# 56-ceo-ranker-ship.R: train the CEO ranker that ships with the package (F-060)
#
#   Rscript data-raw/partvii-validation/53-lab-low-band.R foundation   # first (cand.rds: labels, folds)
#   Rscript data-raw/partvii-validation/56-ceo-ranker-ship.R           # out-of-fold check, then ship
#
# Training data: step 09's output (resolve_roles) on the development filings
# of label rounds 0 and 1 (net-features-v2/resolved-round*.rds), after
# ceo_panel_continuity(), with the network labels after the consistency pass.
# The locked holdout is not read. Features come from the package's own
# ceo_rank_features(), so training and prediction share one definition.
#
# Models (the lab's best paradigm, F-059): a pairwise ranker within each
# filing and a per-person binary model whose highest score is the filing's
# has-CEO probability; xgboost, depth 3, eta 0.05, 300 rounds. Both are trained on
# all development filings. Thresholds t1/t2 are chosen on the low band.
#
# 1. Out of fold (the lab's 5 folds by organization, thresholds nested):
#    the router (ranker in the low band, step 09 elsewhere) against step 09.
# 2. Ship: fit on all development filings; thresholds from the pooled
#    out-of-fold low band; write inst/extdata/ceo-ranker/.

suppressMessages({ library(data.table); library(xgboost) })
source("data-raw/partvii-validation/53-lab-low-band.R")   # PV, LAB, lab_decide/lab_err/lab_score
suppressMessages(devtools::load_all(quiet = TRUE))
NF  <- file.path(PV, "net-features-v2")
OUT <- "inst/extdata/ceo-ranker"

r <- rbindlist(lapply(0:1, function(R) readRDS(file.path(NF, sprintf("resolved-round%d.rds", R)))), fill = TRUE)[!is.na(org_id)]
emp <- as.data.table(arrow::read_parquet(file.path(PV, "lab-panel/people.parquet"), col_select = c("OBJECTID", "TABLE_ID", "EMP_ID")))
r[, EMP_ID := NULL]; r[emp, on = c("OBJECTID", "TABLE_ID"), EMP_ID := i.EMP_ID]; r[is.na(EMP_ID), EMP_ID := person.id]
diag_cols <- grep("^diag\\.", names(r), value = TRUE); r[, (diag_cols) := NULL]
r <- as.data.table(ceo_panel_continuity(as.data.frame(r), person = "EMP_ID"))
Fe <- ceo_rank_features(r, person = "EMP_ID", org = "ein", year = "taxyr")
K <- Fe$keys; X <- Fe$X
cand <- readRDS(file.path(LAB, "cand.rds"))[, .(OBJECTID, person.id, y, fold)]
K[, OBJECTID := object.id]
K[cand, on = c("OBJECTID", "person.id"), `:=`(y = i.y, fold = i.fold)]
cat("people", nrow(K), "with a label", sum(!is.na(K$y)), "; filings", uniqueN(K$object.id), "\n")
keep <- !is.na(K$y); K <- K[keep]; X <- X[keep, ]
o <- order(K$object.id); K <- K[o]; X <- X[o, ]
K[, l := y == 1]
fl <- K[, .(band = band[1], fold = fold[1]), by = OBJECTID]

params_r <- list(objective = "rank:pairwise", max_depth = 3, eta = 0.05, subsample = 0.8, colsample_bytree = 0.8, nthread = 8)
params_b <- list(objective = "binary:logistic", max_depth = 3, eta = 0.05, subsample = 0.8, colsample_bytree = 0.8, nthread = 8)
fit2 <- function(i) {
  g <- K[i, .N, by = object.id]$N
  dr <- xgb.DMatrix(X[i, ], label = K$y[i]); setinfo(dr, "group", g)
  set.seed(2026)
  list(rank = xgb.train(params_r, dr, nrounds = 300, verbose = 0),
       has = xgb.train(params_b, xgb.DMatrix(X[i, ], label = K$y[i]), nrounds = 300, verbose = 0))
}
score2 <- function(f, i) .ceo_rank_score(K[i, .(object.id)], predict(f$rank, xgb.DMatrix(X[i, ])), predict(f$has, xgb.DMatrix(X[i, ])))

# ---- 1. out of fold --------------------------------------------------------------
K[, s := NA_real_]
for (k in 1:5) { f <- fit2(which(K$fold != k)); te <- which(K$fold == k); K[te, s := score2(f, te)] }
K[, s9n := as.numeric(s9)]
grid1 <- seq(0.05, 0.6, 0.05); grid2 <- c(0.7, 0.8, 0.9, 0.95, 1.01)
tune <- function(d) { best <- NULL; bv <- -Inf
  for (a in grid1) for (b in grid2) { e <- lab_err(lab_decide(d, "s", a, b)); v <- mean(e$err %in% c("right", "right_none")) - 1e-4 * mean(SEV[e$err]); if (v > bv) { bv <- v; best <- c(a, b) } }
  best }
dec <- rbindlist(lapply(1:5, function(k) { th <- tune(K[fold != k & band == "low"]); lab_decide(K[fold == k], "s", th[1], th[2]) }))
d9 <- lab_decide(K, "s9n", 0.5, 0.5)
low <- fl[band == "low", OBJECTID]
rt <- rbind(dec[OBJECTID %in% low], d9[!OBJECTID %in% low])
e9 <- lab_err(d9)[fl, on = "OBJECTID"]; er <- lab_err(rt)[fl, on = "OBJECTID"]
res <- rbind(lab_score(e9, "band")[, model := "step 09"], lab_score(e9)[, `:=`(model = "step 09", band = "all")],
             lab_score(er, "band")[, model := "router"], lab_score(er)[, `:=`(model = "router", band = "all")])
cat("\n== out of fold, development filings (rounds 0+1) ==\n"); print(res[order(band, model)])
fwrite(res, file.path(LAB, "SHIP-OOF.csv"))
fwrite(res, "data-raw/partvii-validation/panel-results/eval-ceo-ranker-oof.csv")   # the Performance article reads this copy

# ---- 2. ship ---------------------------------------------------------------------
th <- tune(K[band == "low"])
f <- fit2(seq_len(nrow(K)))
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
xgb.save(f$rank, file.path(OUT, "ranker.ubj")); xgb.save(f$has, file.path(OUT, "has-ceo.ubj"))
writeLines(colnames(X), file.path(OUT, "feature-names.txt"))
write.csv(data.frame(t1 = th[1], t2 = th[2]), file.path(OUT, "thresholds.csv"), row.names = FALSE)
cat("\nshipped: t1 =", th[1], " t2 =", th[2], " features", ncol(X), "\n")
imp <- xgb.importance(colnames(X), model = f$rank); print(head(imp[, .(Feature, Gain = round(Gain, 3))], 12))
