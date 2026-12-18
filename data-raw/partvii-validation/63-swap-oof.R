# 63-swap-oof.R: swap mode on the refinement lab's development filings, out of fold
#
#   Rscript data-raw/partvii-validation/53-lab-low-band.R foundation   # if cand.rds is missing
#   Rscript data-raw/partvii-validation/63-swap-oof.R
#
# 56-ceo-ranker-ship.R scored replace mode out of fold (F-060: low band 68% ->
# 83% right). F-062 made swap mode the default on the October-vintage label
# sets, but swap mode had not been scored on the lab panel. This script does
# that, with the same data, folds and out-of-fold ranker scores as 56; it
# does not refit or overwrite the shipped model.
#
# Swap mode (R/12-ceo-rerank.R): in a low-band filing where step 09 named n
# CEOs, the ranker's top n are named; where step 09 named none, the top person
# is named only if the score is at least t_add (shipped 0.8). t_add is fixed
# here, not tuned, so there is nothing to nest. Replace mode keeps 56's nested
# thresholds. Rows: step 09, replace (router), swap at t_add 0.8, and swap at
# other t_add values for reference.
#
# Also scores swap that may drop step 09's second CEO (t_keep, F-063).
#
# Writes panel-results/eval-ceo-ranker-oof-swap.csv (the Performance article
# reads it when present).

suppressMessages({ library(data.table); library(xgboost) })
source("data-raw/partvii-validation/53-lab-low-band.R")   # PV, LAB, lab_decide/lab_err/lab_score
suppressMessages(devtools::load_all(quiet = TRUE))
NF <- file.path(PV, "net-features-v2")

# ---- data, as in 56 ----------------------------------------------------------------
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
keep <- !is.na(K$y); K <- K[keep]; X <- X[keep, ]
o <- order(K$object.id); K <- K[o]; X <- X[o, ]
K[, l := y == 1]
fl <- K[, .(band = band[1], fold = fold[1]), by = OBJECTID]
cat("people", nrow(K), "; filings", nrow(fl), "; low band", fl[band == "low", .N], "\n")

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

# ---- out-of-fold scores, as in 56 ----------------------------------------------------
K[, s := NA_real_]
for (k in 1:5) { f <- fit2(which(K$fold != k)); te <- which(K$fold == k); K[te, s := score2(f, te)] }
K[, s9n := as.numeric(s9)]
grid1 <- seq(0.05, 0.6, 0.05); grid2 <- c(0.7, 0.8, 0.9, 0.95, 1.01)
tune <- function(d) { best <- NULL; bv <- -Inf
  for (a in grid1) for (b in grid2) { e <- lab_err(lab_decide(d, "s", a, b)); v <- mean(e$err %in% c("right", "right_none")) - 1e-4 * mean(SEV[e$err]); if (v > bv) { bv <- v; best <- c(a, b) } }
  best }
d9  <- lab_decide(K, "s9n", 0.5, 0.5)
low <- fl[band == "low", OBJECTID]
rep <- rbindlist(lapply(1:5, function(k) { th <- tune(K[fold != k & band == "low"]); lab_decide(K[fold == k], "s", th[1], th[2]) }))

# ---- swap mode --------------------------------------------------------------------------
swap_decide <- function(d, t_add, t_keep = 0) {
  d <- d[, .(OBJECTID, person.id, l, s, s9 = s9 %in% TRUE)]
  d[, r := frank(-s, ties.method = "first"), by = OBJECTID]
  d[, n9 := sum(s9), by = OBJECTID]
  d[, pick := (n9 > 0 & (r == 1 | (r <= n9 & s >= t_keep))) | (n9 == 0 & r == 1 & s >= t_add)]
  d[, .(OBJECTID, person.id, l, s, r, pick)]
}
route <- function(dl) rbind(dl[OBJECTID %in% low], d9[!OBJECTID %in% low], fill = TRUE)
sc <- function(d, model) { e <- lab_err(d)[fl, on = "OBJECTID"]
  rbind(lab_score(e, "band")[, model := model], lab_score(e)[, `:=`(model = model, band = "all")]) }

res <- rbind(sc(d9, "step 09"), sc(route(rep), "replace"), sc(route(swap_decide(K, 0.8)), "swap (t_add 0.8, shipped)"))
for (ta in c(0.5, 0.6, 0.7, 0.9, 1.01)) res <- rbind(res, sc(route(swap_decide(K, ta)), sprintf("swap (t_add %s)", ta)))
# swap that may drop step 09's second and later CEOs (t_keep; F-063)
for (tk in c(0.3, 0.5, 0.7, 0.9, 1.01)) res <- rbind(res, sc(route(swap_decide(K, 0.8, tk)), sprintf("swap + drop (t_keep %s)", tk)))
setcolorder(res, c("model", "band"))
cat("\n== out of fold, development filings (rounds 0+1) ==\n"); print(res[band %in% c("low", "all")])

# paired difference, swap vs step 09 and swap vs replace, low band, bootstrap by organization
ok <- function(d) lab_err(d)[, .(OBJECTID, ok = err %in% c("right", "right_none"))]
P <- Reduce(function(a, b) merge(a, b, by = "OBJECTID"),
            list(ok(d9)[OBJECTID %in% low][, .(OBJECTID, s9 = ok)], ok(rep)[OBJECTID %in% low][, .(OBJECTID, rp = ok)],
                 ok(swap_decide(K, 0.8))[OBJECTID %in% low][, .(OBJECTID, sw = ok)],
                 ok(swap_decide(K, 0.8, 0.9))[OBJECTID %in% low][, .(OBJECTID, sd = ok)]))
P <- merge(P, unique(r[, .(OBJECTID = object.id, ein)])[!duplicated(OBJECTID)], by = "OBJECTID", all.x = TRUE)
set.seed(2026)
orgs <- split(seq_len(nrow(P)), P$ein)
boot <- function(a, b) { v <- replicate(2000, { i <- unlist(orgs[sample(length(orgs), replace = TRUE)], use.names = FALSE)
                                                100 * mean(P[[a]][i] - P[[b]][i]) })
  round(c(diff = 100 * mean(P[[a]] - P[[b]]), lo = unname(quantile(v, 0.025)), hi = unname(quantile(v, 0.975))), 1) }
cat("\nlow band, swap - step 09:", boot("sw", "s9"), "\nlow band, swap - replace:", boot("sw", "rp"), "\n")
cat("swap fixes vs step 09:", P[sw & !s9, .N], " breaks:", P[!sw & s9, .N], "\n")
cat("low band, swap + drop (t_keep 0.9) - swap:", boot("sd", "sw"), "\nlow band, swap + drop (t_keep 0.9) - replace:", boot("sd", "rp"), "\n")
cat("swap + drop fixes vs swap:", P[sd & !sw, .N], " breaks:", P[!sd & sw, .N], "\n")


# ---- exact-set scoring (F-063) --------------------------------------------------------
# lab_err counts a filing right when the pick is one of the labeled CEOs and no one
# else is named, so naming one of two labeled CEOs (a changeover year) is right and
# dropping a labeled second CEO is never penalized. The older label sets
# (26-ceo-score.R) need the exact set. Here: right = the named set equals the labeled set.
exact <- function(d, model) { e <- d[, .(ok = all(pick == l), n_lab = sum(l)), by = OBJECTID][fl, on = "OBJECTID"]
  rbind(e[, .(filings = .N, right_exact = round(100 * mean(ok), 1)), by = band], e[, .(band = "all", filings = .N, right_exact = round(100 * mean(ok), 1))],
        e[n_lab >= 2, .(band = "labeled 2+ CEOs", filings = .N, right_exact = round(100 * mean(ok), 1))])[, model := model][] }
ex <- rbind(exact(d9, "step 09"), exact(route(rep), "replace"), exact(route(swap_decide(K, 0.8)), "swap (t_add 0.8, shipped)"),
            exact(route(swap_decide(K, 0.8, 0.9)), "swap + drop (t_keep 0.9)"))
cat("\n== exact-set scoring ==\n"); print(dcast(ex, band + filings ~ model, value.var = "right_exact"))
P2 <- merge(swap_decide(K, 0.8)[, .(sw = all(pick == l)), by = OBJECTID], swap_decide(K, 0.8, 0.9)[, .(sd = all(pick == l)), by = OBJECTID], by = "OBJECTID")[OBJECTID %in% low]
cat("exact, low band: swap + drop fixes vs swap:", P2[sd & !sw, .N], " breaks:", P2[!sd & sw, .N], "\n")
fwrite(ex, "data-raw/partvii-validation/panel-results/eval-ceo-ranker-oof-swap-exact.csv")
fwrite(res, file.path(LAB, "SWAP-OOF.csv"))
fwrite(res, "data-raw/partvii-validation/panel-results/eval-ceo-ranker-oof-swap.csv")
