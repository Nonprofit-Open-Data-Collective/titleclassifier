# ablation.R: (a) feature importance of the per-filing xgb (fit on all dev data, for description only);
# (b) does the joint decoder add more when the per-filing score has NO panel features
#     (ceo09_prev/next, listed_prev/next, tenure, n_years, n_ceo09_hm)?
#     Not nested: transition params fixed at the modal nested choice (c=1, m_mark=0.25, m_new=0.25, w=0.6),
#     thresholds chosen on the OOF set for both arms alike (t1 grid, t2 = 1.01). Read as a relative comparison.
src <- readLines("~/Documents/PARTVII/lab-lowband/panel/panel-decode.R")
i <- grep("^# ---- nested CV", src); eval(parse(text = src[1:(i - 1)]))
m_all <- fit_xgb(seq_len(nrow(p)))
imp <- xgb.importance(model = m_all)[1:25]; print(imp[, .(Feature, Gain = round(Gain, 3))]); fwrite(imp, "importance.csv")
panel_cols <- c("ceo09_prev", "ceo09_next", "listed_prev", "listed_next", "tenure", "n_years", "n_ceo09_hm")
run <- function(drop) {
  keep <- setdiff(colnames(X), drop); pv <- numeric(nrow(p))
  for (k in 1:5) {
    d <- xgb.DMatrix(X[p$fold != k, keep], label = y[p$fold != k], missing = NA)
    m <- xgb.train(params = list(objective = "binary:logistic", eta = 0.08, max_depth = 5, subsample = 0.8, colsample_bytree = 0.7,
                                 min_child_weight = 3, nthread = 4), data = d, nrounds = 250, verbose = 0)
    pv[p$fold == k] <- predict(m, xgb.DMatrix(X[p$fold == k, keep], missing = NA))
  }
  pv
}
lowF <- fl[band == "low", OBJECTID]; allF <- fl$OBJECTID; rows <- seq_len(nrow(p))
par <- data.table(c = 1, m_mark = 0.25, m_new = 0.25, w = 0.6)
T1 <- seq(0.05, 0.7, by = 0.05); T2 <- 1.01
out <- rbindlist(lapply(list(with_panel = character(0), no_panel = panel_cols), function(drop) {
  pv <- run(drop); q <- decode_all(names(orgs), pv, par)
  rbind(data.table(score = "per-filing", band = "low", tune_thr(rows, pv, pv, lowF)),
        data.table(score = "joint",      band = "low", tune_thr(rows, q, pv, lowF)),
        data.table(score = "per-filing", band = "all", tune_thr(rows, pv, pv, allF)),
        data.table(score = "joint",      band = "all", tune_thr(rows, q, pv, allF)))
}), idcol = "features")
out[, right := round(100 * right, 1)]; print(out); fwrite(out, "ablation.csv")
