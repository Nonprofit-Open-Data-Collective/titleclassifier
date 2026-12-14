# 03-score.R: score the nested-CV runs with the lab evaluator; write results.csv, oof.rds,
# fix/create tables; SHAP-style contributions and interaction check (writes shap-*.csv).
suppressMessages({ library(data.table); library(xgboost) })
LAB <- "~/Documents/PARTVII/lab-lowband"; B <- file.path(LAB, "boost")
source("data-raw/partvii-validation/53-lab-low-band.R")
D <- readRDS(file.path(B, "X.rds")); key <- D$key; X <- D$X
runs <- readRDS(file.path(B, "cv-runs.rds"))
fl <- readRDS(file.path(LAB, "filings.rds")); base <- readRDS(file.path(LAB, "baseline-err.rds"))
NT <- max(1, parallel::detectCores() - 1)

# depth "tuned" = per-fold the depth picked on the inner CV
runs <- rbind(runs[, dlab := paste0("d", depth)], runs[tuned == TRUE][, dlab := "dtuned"])
runs[, variant := sprintf("xgb-%s-train_%s-%s", type, subset, dlab)]

decide <- function(r, which = c("g", "l")) {
  which <- match.arg(which)
  rbindlist(lapply(split(r, r$fold), function(z) {
    cand <- key[z$rows][, score := z$p]
    t1 <- if (which == "g") z$t1g[1] else z$t1l[1]; t2 <- if (which == "g") z$t2g[1] else z$t2l[1]
    lab_decide(cand, "score", t1, t2)
  }))
}
res <- list(); errs <- list()
for (v in unique(runs$variant)) {
  r <- runs[variant == v]
  eg <- lab_err(decide(r, "g"))[fl[, .(OBJECTID, band2 = band, why2 = why)], on = "OBJECTID"]
  el <- lab_err(decide(r, "l"))[fl[, .(OBJECTID, band2 = band, why2 = why)], on = "OBJECTID"]
  # router: model (low-band thresholds) in the low band, step 09 elsewhere
  er <- rbind(el[band2 == "low"], base[band != "low", .(OBJECTID, err, band2 = band, why2 = why)], fill = TRUE)
  errs[[v]] <- el[band2 == "low", .(OBJECTID, err)]
  res[[length(res) + 1]] <- rbind(
    lab_score(eg)[, `:=`(band2 = "all", model = paste0(v, " | everywhere"))],
    lab_score(eg, "band2")[, model := paste0(v, " | everywhere")],
    lab_score(el[band2 == "low"])[, `:=`(band2 = "low", model = paste0(v, " | low-band thresholds"))],
    lab_score(er)[, `:=`(band2 = "all", model = paste0(v, " | router"))],
    lab_score(er, "band2")[, model := paste0(v, " | router")], use.names = TRUE)
}
res <- rbindlist(res, use.names = TRUE)
bres <- rbind(lab_score(base)[, `:=`(band2 = "all", model = "step 09 baseline")],
              lab_score(base, "band")[, `:=`(band2 = band, band = NULL, model = "step 09 baseline")], use.names = TRUE)
res <- rbind(bres, res, use.names = TRUE)
setcolorder(res, c("model", "band2"))
fwrite(res, file.path(B, "results.csv"))

low <- res[grepl("low-band thresholds", model)][order(-right, loss_per_100)]
cat("\n== low band, model with low-band thresholds (step 09 = 68.2 right, 93.8 loss) ==\n"); print(low)
cat("\n== router overall ==\n"); print(res[grepl("router", model) & band2 == "all"][order(-right)][1:8])
cat("\n== everywhere, by band (dtuned) ==\n"); print(res[grepl("dtuned \\| everywhere", model)])

best <- sub(" \\| low-band thresholds", "", low$model[1]); cat("\nbest variant:", best, "\n")
rb <- runs[variant == best]
oof <- key[rb$rows, .(OBJECTID, person.id)][, p := rb$p]
# other variants' p as extra columns (dtuned)
for (v in unique(runs[dlab == "dtuned", variant])) { z <- runs[variant == v]; oof[key[z$rows], on = c("OBJECTID", "person.id"), (v) := z$p] }
saveRDS(oof, file.path(B, "oof.rds"))

# fixes and new errors vs step 09 in the low band (best variant)
cmp <- base[band == "low", .(OBJECTID, why2 = why, s9 = err)][errs[[best]], on = "OBJECTID", m := i.err]
cmp[, `:=`(s9ok = s9 %in% c("right", "right_none"), mok = m %in% c("right", "right_none"))]
cat("\n== low band: step 09 err x model err ==\n"); print(dcast(cmp, s9 ~ m, value.var = "OBJECTID", fun.aggregate = length))
cmp[, why1 := sub(";.*", "", why2)]
byw <- cmp[, .(n = .N, s9_right = sum(s9ok), model_right = sum(mok), fixed = sum(!s9ok & mok), created = sum(s9ok & !mok)), by = why1][order(-n)]
cat("\n== by why2 (first reason) ==\n"); print(byw)
cat("\n== fixed: step 09 error type ==\n"); print(cmp[!s9ok & mok, .N, by = s9][order(-N)])
cat("\n== created: model error type ==\n"); print(cmp[s9ok & !mok, .N, by = m][order(-N)])
cat("\n== remaining model errors by why1 x type ==\n"); print(cmp[mok == FALSE, .N, by = .(why1, m)][order(-N)][1:15])
fwrite(byw, file.path(B, "fix-create-by-why2.csv"))
saveRDS(cmp, file.path(B, "low-compare.rds"))

# ---- SHAP-style contributions: refit the best config on all (or low-band) training rows -----
bt <- rb$type[1]; bs <- rb$subset[1]; bd <- as.numeric(names(which.max(table(rb$depth)))); bn <- as.integer(median(rb$nr))
rows <- which(bs == "all" | key$band2 == "low")
mk <- function(depth, nr, obj = if (bt == "bin") "binary:logistic" else "rank:pairwise") {
  dm <- if (obj == "binary:logistic") xgb.DMatrix(X[rows, ], label = key$l[rows] * 1)
        else xgb.DMatrix(X[rows, ], label = key$l[rows] * 1, group = rle(key$OBJECTID[rows])$lengths)
  set.seed(1)
  xgb.train(list(objective = obj, eta = 0.06, max_depth = depth, subsample = 0.8, colsample_bytree = 0.7, min_child_weight = 2,
                 nthread = NT), dm, nrounds = nr, verbose = 0)
}
m <- mk(bd, bn)
lowr <- which(key$band2 == "low")
cb <- predict(m, X[lowr, ], predcontrib = TRUE)
cb <- cb[, colnames(cb) != "BIAS" & colnames(cb) != "(Intercept)", drop = FALSE]
sh <- data.table(feature = colnames(cb), mean_abs = colMeans(abs(cb)),
                 mean_when_ceo = colMeans(cb[key$l[lowr], , drop = FALSE]), mean_when_not = colMeans(cb[!key$l[lowr], , drop = FALSE]))[order(-mean_abs)]
sh[, share := round(mean_abs / sum(mean_abs), 3)]
cat("\n== SHAP (low-band rows), best config", bt, bs, "depth", bd, "nrounds", bn, "==\n"); print(sh[1:25])
fwrite(sh, file.path(B, "shap-best.csv"))
# interactions: share of |SHAP interaction| off the diagonal, low-band sample, depth-6 binary
set.seed(3); smp <- sample(lowr, min(1500, length(lowr)))
mb6 <- mk(6, 200, "binary:logistic")
ia <- predict(mb6, X[smp, ], predinteraction = TRUE)
ia <- ia[, colnames(X), colnames(X), drop = FALSE]
tot <- apply(abs(ia), c(2, 3), mean)
offshare <- (sum(tot) - sum(diag(tot))) / sum(tot)
cat("\ninteraction share of |SHAP| (depth-6 binary, low-band sample):", round(offshare, 3), "\n")
ut <- which(upper.tri(tot), arr.ind = TRUE); pr <- data.table(a = colnames(X)[ut[, 1]], b = colnames(X)[ut[, 2]], v = 2 * tot[ut])[order(-v)]
pr[, share := round(v / sum(tot), 3)]; print(pr[1:12]); fwrite(pr[1:50], file.path(B, "shap-interactions-top.csv"))
cat("\nmain-effect share:", round(sum(diag(tot)) / sum(tot), 3), "\n")
