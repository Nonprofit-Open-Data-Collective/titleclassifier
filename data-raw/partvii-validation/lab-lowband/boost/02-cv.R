# 02-cv.R: nested 5-fold CV of xgboost variants (lab-lowband/boost)
#   types : bin  = binary:logistic per person
#           rank = rank:pairwise within filing (group = OBJECTID) + a has-CEO filing model (binary)
#   train : all filings, or low-band filings only
#   depth : 1, 3, 6, and "tuned" (depth picked per outer fold on the inner CV)
# Everything inside an outer fold (nrounds, depth, thresholds t1/t2) is chosen on inner
# out-of-fold predictions from the 4 training folds only. Thresholds: "glob" tuned on all
# training filings, "low" tuned on low-band training filings (used by the router).
# Writes boost/cv-runs.rds.
suppressMessages({ library(data.table); library(xgboost) })
LAB <- "~/Documents/PARTVII/lab-lowband"
source("data-raw/partvii-validation/53-lab-low-band.R")
D <- readRDS(file.path(LAB, "boost", "X.rds")); key <- D$key; X <- D$X; F <- D$F; fkey <- D$fkey
NT <- max(1, parallel::detectCores() - 1)
NR <- if (nzchar(Sys.getenv("SMOKE"))) c(5, 10) else c(50, 100, 200, 350, 500); NRMAX <- max(NR); DEPTHS <- c(1, 3, 6)
set.seed(7)

xpar <- function(obj, depth) list(objective = obj, eta = 0.06, max_depth = depth, subsample = 0.8, colsample_bytree = 0.7,
                                  min_child_weight = 2, lambda = 1, nthread = NT,
                                  eval_metric = if (obj == "binary:logistic") "logloss" else "ndcg@1")
grp <- function(rows) rle(key$OBJECTID[rows])$lengths
fit_person <- function(type, rows, depth) {
  if (type == "bin") dm <- xgb.DMatrix(X[rows, ], label = key$l[rows] * 1, nthread = NT)
  else dm <- xgb.DMatrix(X[rows, ], label = key$l[rows] * 1, group = grp(rows), nthread = NT)
  xgb.train(xpar(if (type == "bin") "binary:logistic" else "rank:pairwise", depth), dm, nrounds = NRMAX, verbose = 0)
}
pred_at <- function(m, M, nr) predict(m, M, iterationrange = c(1, nr))
fit_has <- function(frows) xgb.train(xpar("binary:logistic", 3), xgb.DMatrix(F[frows, ], label = fkey$has[frows], nthread = NT),
                                     nrounds = NRMAX, verbose = 0)
# combine ranker score + P(has CEO) into one p per person: top person gets P(has); others
# P(has) * 2 * sigmoid(s_r - s_1) (< P(has), same order as the ranker)
ll <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(y * log(p) + (1 - y) * log(1 - p)) }
top1acc <- function(rows, s) { d <- data.table(o = key$OBJECTID[rows], l = key$l[rows], s = s)
  d[, .(h = any(l), t = l[which.max(s)]), by = o][h == TRUE, mean(t)] }

# fast threshold search: maximise right filings, tie-break lower severity loss
thr_search <- function(rows, p) {
  d <- data.table(o = key$OBJECTID[rows], l = key$l[rows], s = p)
  setorder(d, o, -s)
  f <- d[, .(has = any(l), s1 = s[1], l1 = l[1], s2 = if (.N > 1) s[2] else -Inf, l2 = if (.N > 1) l[2] else FALSE), by = o]
  best <- c(t1 = 0.5, t2 = 0.9, r = -Inf, loss = Inf)
  for (t1 in seq(0.05, 0.95, by = 0.025)) for (t2 in c(seq(max(t1, 0.2), 0.975, by = 0.025), 1.01)) {
    k1 <- f$s1 >= t1; k2 <- f$s2 >= t2; sh <- k1 | k2; hit <- (k1 & f$l1) | (k2 & f$l2); wr <- (k1 & !f$l1) | (k2 & !f$l2)
    err <- fcase(!f$has & !sh, "right_none", f$has & hit & !wr, "right", f$has & !hit & sh, "swap", f$has & !sh, "miss",
                 f$has & hit & wr, "extra", !f$has & sh, "board_run")
    r <- sum(err %in% c("right", "right_none")); lo <- sum(SEV[err])
    if (r > best["r"] || (r == best["r"] && lo < best["loss"])) best <- c(t1 = t1, t2 = t2, r = r, loss = lo)
  }
  best
}

run_variant <- function(type, subset) {
  out <- list()
  for (k in 1:5) {
    tr <- which(key$fold != k & (subset == "all" | key$band2 == "low")); te <- which(key$fold == k)
    ftr <- which(fkey$fold != k & (subset == "all" | fkey$band2 == "low")); fte <- which(fkey$fold == k)
    inner <- setdiff(1:5, k)
    # inner OOF: for each depth, predictions at every nrounds in NR
    io <- lapply(DEPTHS, function(dp) matrix(NA_real_, length(tr), length(NR)))
    ioh <- matrix(NA_real_, length(ftr), length(NR))
    for (j in inner) {
      a <- tr[key$fold[tr] != j]; b <- which(key$fold[tr] == j)
      for (di in seq_along(DEPTHS)) { m <- fit_person(type, a, DEPTHS[di])
        for (n in seq_along(NR)) io[[di]][b, n] <- pred_at(m, X[tr[b], , drop = FALSE], NR[n]) }
      if (type == "rank") { fa <- ftr[fkey$fold[ftr] != j]; fb <- which(fkey$fold[ftr] == j); mh <- fit_has(fa)
        for (n in seq_along(NR)) ioh[fb, n] <- pred_at(mh, F[ftr[fb], , drop = FALSE], NR[n]) }
    }
    # choose nrounds per depth (bin: logloss; rank: top-1 accuracy in CEO filings), has-model nrounds by logloss
    crit <- sapply(seq_along(DEPTHS), function(di) sapply(seq_along(NR), function(n)
      if (type == "bin") -ll(key$l[tr], io[[di]][, n]) else top1acc(tr, io[[di]][, n])))
    nbest <- apply(crit, 2, which.max); dbest <- which.max(apply(crit, 2, max))
    if (type == "rank") { nh <- which.min(sapply(seq_along(NR), function(n) ll(fkey$has[ftr], ioh[, n])))
      mh <- fit_has(ftr); ph_te <- rep(NA_real_, nrow(fkey)); ph_te[fte] <- pred_at(mh, F[fte, , drop = FALSE], NR[nh])
      ph_in <- rep(NA_real_, nrow(fkey)); ph_in[ftr] <- ioh[, nh] }
    for (di in seq_along(DEPTHS)) {
      nr <- NR[nbest[di]]
      pin <- io[[di]][, nbest[di]]
      m <- fit_person(type, tr, DEPTHS[di]); pte <- pred_at(m, X[te, , drop = FALSE], nr)
      if (type == "rank") { pin <- combine(tr, pin, ph_in); pte <- combine(te, pte, ph_te) }
      lowin <- key$band2[tr] == "low"
      tg <- thr_search(tr, pin); tl <- thr_search(tr[lowin], pin[lowin])
      res <- data.table(rows = te, p = pte, fold = k, depth = DEPTHS[di], nr = nr, tuned = di == dbest,
                        t1g = tg["t1"], t2g = tg["t2"], t1l = tl["t1"], t2l = tl["t2"])
      out[[length(out) + 1]] <- res
    }
    cat(type, subset, "fold", k, "depth-crit", round(apply(crit, 2, max), 4), "best depth", DEPTHS[dbest], "\n")
  }
  rbindlist(out)[, `:=`(type = type, subset = subset)]
}

combine <- function(rows, s, phv) {
  d <- data.table(OBJECTID = key$OBJECTID[rows], s = s)
  d[, s1 := max(s), by = OBJECTID]
  d[, ph := phv[match(OBJECTID, fkey$OBJECTID)]]
  d[, fifelse(s == s1, ph, ph * 2 / (1 + exp(-(s - s1))))]
}

t0 <- Sys.time()
if (nzchar(Sys.getenv("SMOKE"))) { r1 <- run_variant("rank", "low"); print(r1[, .N, by = .(depth, fold)]); print(head(r1)); quit() }
runs <- rbindlist(list(run_variant("bin", "all"), run_variant("bin", "low"), run_variant("rank", "all"), run_variant("rank", "low")))
saveRDS(runs, file.path(LAB, "boost", "cv-runs.rds"))
cat("done in", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min\n")
