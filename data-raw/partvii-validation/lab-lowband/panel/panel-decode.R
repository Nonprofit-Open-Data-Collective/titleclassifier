# panel-decode.R: per-filing CEO score + joint decoding over each organization's timeline
#
# (1) per-person-year score: xgboost logistic on filing-level features (no labels from
#     other years; step 09's own cross-year echo features are allowed per the brief).
# (2) joint decoder: an HMM per organization. State per year = which EMP_ID is CEO, or none.
#     emission  = w * logit(p) for a person state, 0 for none;
#     transition= 0 to stay (same person or none->none), -c to change; the change
#                 penalty is multiplied by m_mark when the year (or the year before) carries
#                 transition marks (dated / interim / former titles on a head or top-paid
#                 person) and by m_new when the destination person is newly listed;
#                 divided by the year gap. Forward-backward gives each person's posterior
#                 marginal (the joint score). Decision: top marginal if >= t1; second
#                 person also if its per-filing p >= t2 (co-CEOs).
# Tuning is nested: for each outer fold, an inner 4-fold CV on the training orgs gives
# inner out-of-fold p; c, m_mark, m_new, w, t1, t2 are chosen on those, then applied to
# the outer fold (scored by a model fit on all four training folds).
suppressMessages({ library(data.table); library(xgboost) })
setwd("~/Documents/PARTVII/lab-lowband/panel")
source("data-raw/partvii-validation/53-lab-low-band.R")
set.seed(7)
p <- readRDS("../cand.rds"); fl <- readRDS("../filings.rds"); base <- readRDS("../baseline-err.rds")
setorder(p, org_id, yr, OBJECTID, person.id)  # fixed order: X, y and the decoder share it

# ---- features ---------------------------------------------------------------
forbid <- c("l", "y", "res", "band", "why", "OBJECTID", "person.id", "org_id", "ein", "name", "EMP_ID", "fold", "title",
            "round", "taxyr", "yr")
cat_cols <- c("band2", "formtype", "sr_position", "net_role", "role", "ceo_path", "lead", "diag.th_out", "diag.rules_role", "subsection")
num_cols <- setdiff(names(p)[sapply(p, function(v) is.numeric(v) || is.logical(v))], forbid)
X <- as.matrix(p[, lapply(.SD, as.numeric), .SDcols = num_cols])
for (cc in cat_cols) {
  v <- p[[cc]]; v[is.na(v)] <- "NA"; lv <- names(which(table(v) >= 30))
  for (L in lv) { X <- cbind(X, as.numeric(v == L)); colnames(X)[ncol(X)] <- paste0(cc, "=", L) }
}
# within-filing rank of a few things are already present; add ntee major
v <- substr(p$ntee, 1, 1); v[is.na(v)] <- "NA"
for (L in names(which(table(v) >= 200))) { X <- cbind(X, as.numeric(v == L)); colnames(X)[ncol(X)] <- paste0("ntee=", L) }
y <- p$y
fit_xgb <- function(idx) {
  d <- xgb.DMatrix(X[idx, ], label = y[idx], missing = NA)
  xgb.train(params = list(objective = "binary:logistic", eta = 0.08, max_depth = 5, subsample = 0.8, colsample_bytree = 0.7,
                          min_child_weight = 3, eval_metric = "logloss", nthread = 4), data = d, nrounds = 250, verbose = 0)
}
pred <- function(m, idx) predict(m, xgb.DMatrix(X[idx, ], missing = NA))

# ---- transition marks -------------------------------------------------------
p[, mk := (t_date | t_interim | t_former) & (t_head | own_rank <= 2)]
yrmark <- p[, .(mark = any(mk)), by = .(org_id, yr)]
setorder(yrmark, org_id, yr); yrmark[, mark2 := mark | shift(mark, fill = FALSE), by = org_id]
p[yrmark, on = c("org_id", "yr"), mark2 := i.mark2]
p[, newp := !listed_prev]

# ---- decoder ----------------------------------------------------------------
# per org: list of years, each with person rows (indices into p)
p[, row := .I]
orgs <- split(p[, .(row, yr, EMP_ID, mark2, newp)], p$org_id)
orgs <- lapply(orgs, function(o) split(o, o$yr))
lse <- function(x) { m <- max(x); m + log(sum(exp(x - m))) }
decode_org <- function(o, pv, c, m_mark, m_new, w) {
  # o: list over years of data.tables; returns posterior marginal per row
  T <- length(o); yrs <- as.integer(names(o))
  em <- lapply(o, function(d) c(0, w * qlogis(pmin(pmax(pv[d$row], 1e-4), 1 - 1e-4))))  # state 1 = none
  ids <- lapply(o, function(d) c("<none>", d$EMP_ID))
  trans <- function(t) {  # log transition matrix from year t-1 to t
    a <- ids[[t - 1]]; b <- ids[[t]]; gap <- max(1, yrs[t] - yrs[t - 1])
    pen <- c * (if (o[[t]]$mark2[1]) m_mark else 1) / gap
    M <- matrix(-pen, length(a), length(b))
    newb <- c(FALSE, o[[t]]$newp)
    M[, newb] <- -pen * m_new
    same <- outer(a, b, "==")
    M[same] <- 0
    M
  }
  al <- vector("list", T); al[[1]] <- em[[1]]
  Ms <- vector("list", T)
  if (T > 1) for (t in 2:T) { Ms[[t]] <- trans(t); al[[t]] <- em[[t]] + apply(al[[t - 1]] + Ms[[t]], 2, lse) }
  be <- vector("list", T); be[[T]] <- rep(0, length(em[[T]]))
  if (T > 1) for (t in (T - 1):1) be[[t]] <- apply(t(Ms[[t + 1]]) + em[[t + 1]] + be[[t + 1]], 2, lse)
  out <- vector("list", T)
  for (t in 1:T) { g <- al[[t]] + be[[t]]; g <- exp(g - lse(g)); out[[t]] <- data.table(row = o[[t]]$row, q = g[-1]) }
  rbindlist(out)
}
decode_all <- function(org_names, pv, par) {
  r <- rbindlist(lapply(orgs[org_names], decode_org, pv = pv, c = par$c, m_mark = par$m_mark, m_new = par$m_new, w = par$w))
  q <- numeric(nrow(p)); q[r$row] <- r$q; q
}
# decision: top by score s if s >= t1; second (by s) also if its per-filing p >= t2
decide <- function(rows, s, pv, t1, t2) {
  d <- p[rows, .(OBJECTID, person.id, l, s = s[rows], pf = pv[rows])]
  d[, r := frank(-s, ties.method = "first"), by = OBJECTID]
  d[, pick := (r == 1 & s >= t1) | (r == 2 & pf >= t2 & any(r == 1 & s >= t1)), by = OBJECTID]
  d
}
score_rows <- function(rows, s, pv, t1, t2, fl_ok = NULL) {
  e <- lab_err(decide(rows, s, pv, t1, t2))
  if (!is.null(fl_ok)) e <- e[OBJECTID %in% fl_ok]
  e
}
T1 <- seq(0.2, 0.7, by = 0.05); T2 <- c(0.5, 0.7, 0.9, 1.01)
# fast equivalent of lab_err over a threshold grid (used for tuning only)
tune_thr <- function(rows, s, pv, fl_ok) {
  d <- p[rows, .(OBJECTID, l, s = s[rows], pf = pv[rows])][OBJECTID %in% fl_ok]
  setorder(d, OBJECTID, -s)
  f <- d[, .(has = any(l), s1 = s[1], l1 = l[1], pf2 = if (.N > 1) pf[2] else -1, l2 = if (.N > 1) l[2] else FALSE), by = OBJECTID]
  g <- CJ(t1 = T1, t2 = T2)
  g[, c("right", "loss") := {
    k1 <- f$s1 >= t1; k2 <- k1 & f$pf2 >= t2
    hit <- (k1 & f$l1) | (k2 & f$l2); wr <- (k1 & !f$l1) | (k2 & !f$l2); sh <- k1
    err <- fcase(!f$has & !sh, "right_none", f$has & hit & !wr, "right", f$has & !hit & sh, "swap",
                 f$has & !sh, "miss", f$has & hit & wr, "extra", !f$has & sh, "board_run")
    list(mean(err %in% c("right", "right_none")), mean(SEV[err])) }, by = .(t1, t2)]
  g[order(-right, loss)][1]
}
PGRID <- CJ(c = c(0, 0.5, 1, 2, 3, 4, 6), m_mark = c(0.25, 0.5, 1), m_new = c(0.25, 0.5, 1), w = c(0.6, 1))
PGRID <- unique(PGRID[c > 0 | (m_mark == 1 & m_new == 1)])

# ---- nested CV --------------------------------------------------------------
org_fold <- unique(p[, .(org_id, fold)])
p_oof <- numeric(nrow(p)); q_oof_all <- q_oof_low <- numeric(nrow(p)); chosen <- list()
pick_pf <- pick_jall <- pick_jlow <- list(); pick_pf_low <- list()
lowF <- fl[band == "low", OBJECTID]
for (k in 1:5) {
  tr <- p$fold != k; te <- p$fold == k
  # inner OOF on training folds
  pin <- numeric(nrow(p))
  for (j in setdiff(1:5, k)) { m <- fit_xgb(which(tr & p$fold != j)); pin[p$fold == j] <- pred(m, which(p$fold == j)) }
  m <- fit_xgb(which(tr)); p_oof[te] <- pred(m, which(te))
  trows <- which(tr); torgs <- org_fold[fold != k, org_id]; eorgs <- org_fold[fold == k, org_id]
  trF <- unique(p$OBJECTID[tr]); trLow <- intersect(trF, lowF)
  # per-filing thresholds (all / low)
  thr_pf <- tune_thr(trows, pin, pin, trF); thr_pfl <- tune_thr(trows, pin, pin, trLow)
  # joint: grid over transition params, thresholds tuned per param set
  res <- rbindlist(lapply(seq_len(nrow(PGRID)), function(i) {
    par <- PGRID[i]; q <- decode_all(torgs, pin, par)
    a <- tune_thr(trows, q, pin, trF); b <- tune_thr(trows, q, pin, trLow)
    data.table(i = i, par, all_t1 = a$t1, all_t2 = a$t2, all_right = a$right, all_loss = a$loss,
               low_t1 = b$t1, low_t2 = b$t2, low_right = b$right, low_loss = b$loss)
  }))
  ba <- res[order(-all_right, all_loss)][1]; bl <- res[order(-low_right, low_loss)][1]
  cat(sprintf("fold %d: pf thr %.2f/%.2f; joint-all c=%g mm=%g mn=%g w=%g t1=%.2f t2=%.2f (in-train right %.3f); joint-low c=%g mm=%g mn=%g w=%g t1=%.2f (low right %.3f vs pf %.3f)\n",
              k, thr_pf$t1, thr_pf$t2, ba$c, ba$m_mark, ba$m_new, ba$w, ba$all_t1, ba$all_t2, ba$all_right,
              bl$c, bl$m_mark, bl$m_new, bl$w, bl$low_t1, bl$low_right, thr_pfl$right))
  chosen[[k]] <- data.table(fold = k, which = c("joint_all", "joint_low"), rbind(ba, bl)[, .(c, m_mark, m_new, w,
                 t1 = c(ba$all_t1, bl$low_t1), t2 = c(ba$all_t2, bl$low_t2))], pf_t1 = c(thr_pf$t1, thr_pfl$t1), pf_t2 = c(thr_pf$t2, thr_pfl$t2))
  erows <- which(te)
  qa <- decode_all(eorgs, p_oof, ba); ql <- decode_all(eorgs, p_oof, bl)
  q_oof_all[te] <- qa[te]; q_oof_low[te] <- ql[te]
  pick_pf[[k]] <- decide(erows, p_oof, p_oof, thr_pf$t1, thr_pf$t2)
  pick_pf_low[[k]] <- decide(erows, p_oof, p_oof, thr_pfl$t1, thr_pfl$t2)
  pick_jall[[k]] <- decide(erows, qa, p_oof, ba$all_t1, ba$all_t2)
  pick_jlow[[k]] <- decide(erows, ql, p_oof, bl$low_t1, bl$low_t2)
}
chosen <- rbindlist(chosen); fwrite(chosen, "chosen-params.csv"); print(chosen)
saveRDS(list(p_oof = p_oof, q_all = q_oof_all, q_low = q_oof_low, picks = list(pf = pick_pf, pf_low = pick_pf_low, jall = pick_jall, jlow = pick_jlow)),
        "work.rds")
oof <- p[, .(OBJECTID, person.id, p = p_oof, q_joint = q_oof_all, q_joint_lowtuned = q_oof_low)]
saveRDS(oof, "oof.rds")

# ---- evaluation -------------------------------------------------------------
E <- function(picks) lab_err(rbindlist(picks))[fl[, .(OBJECTID, band2 = band, why2 = why, org_id, taxyr)], on = "OBJECTID"]
e_pf <- E(pick_pf); e_pfl <- E(pick_pf_low); e_ja <- E(pick_jall); e_jl <- E(pick_jlow)
b <- base[, .(OBJECTID, err)]
router <- function(e) { r <- copy(e); r[b, on = "OBJECTID", err0 := i.err]; r[band2 != "low", err := err0]; r[, err0 := NULL]; r }
eb <- copy(e_pf)[, err := NULL][b, on = "OBJECTID"]
models <- list("step 09 baseline" = eb, "per-filing xgb (thr tuned all)" = e_pf, "joint HMM (tuned all)" = e_ja,
               "router: per-filing xgb in low (thr tuned low)" = router(e_pfl), "router: joint HMM in low (tuned low)" = router(e_jl),
               "router: joint HMM in low (tuned all)" = router(e_ja))
out <- rbindlist(lapply(names(models), function(nm) {
  e <- models[[nm]]
  rbind(lab_score(e)[, band2 := "all"], lab_score(e, "band2"))[, model := nm]
}), use.names = TRUE)
setcolorder(out, c("model", "band2")); print(out)
fwrite(out, "results.csv")
saveRDS(list(base = eb, pf = e_pf, pfl = e_pfl, ja = e_ja, jl = e_jl), "errs.rds")
