# 01-models.R: choice-model paradigm. (1) penalized logistic on person rows (+ family ablation),
# (2) conditional logit (softmax within filing) with an explicit "no CEO" alternative per filing,
# fitted as a stratified Cox model in glmnet (= penalized clogit). Out-of-fold by organization;
# lambda and thresholds chosen inside the 4 training folds (nested, from cv.glmnet prevalidated fits).
suppressMessages({ library(data.table); library(glmnet); library(survival) })
source("data-raw/partvii-validation/53-lab-low-band.R")
LAB <- "~/Documents/PARTVII/lab-lowband"; OUT <- file.path(LAB, "choice")
D <- readRDS(file.path(OUT, "design.rds")); key <- D$key; X <- D$X; fam <- D$fam; fcols <- D$filing_cols
fl <- readRDS(file.path(LAB, "filings.rds")); base <- readRDS(file.path(LAB, "baseline-err.rds"))
ARGS <- commandArgs(trailingOnly = TRUE)
T1 <- c(0.01, 0.02, 0.03, 0.04, seq(0.05, 0.95, by = 0.025)); T2 <- c(seq(0.1, 0.95, by = 0.05), 1.01)

# ---- fast threshold search (same logic as lab_decide/lab_err) -------------
fsum <- function(oid, l, s) {
  d <- data.table(oid, l, s)[order(oid, -s)]
  d[, r := seq_len(.N), by = oid]
  d[, .(s1 = s[1], l1 = l[1], s2 = if (.N > 1) s[2] else -1, l2 = if (.N > 1) l[2] else FALSE, has = any(l)), by = oid]
}
ferr <- function(f, t1, t2) {
  p1 <- f$s1 >= t1; p2 <- f$s2 >= t2
  hit <- (p1 & f$l1) | (p2 & f$l2); wr <- (p1 & !f$l1) | (p2 & !f$l2); sh <- p1 | p2
  fcase(!f$has & !sh, "right_none", f$has & hit & !wr, "right", f$has & !hit & sh, "swap", f$has & !sh, "miss",
        f$has & hit & wr, "extra", !f$has & sh, "board_run")
}
choose_thr <- function(f, obj = "loss") {
  g <- CJ(t1 = T1, t2 = T2)[t2 >= t1]
  g[, v := mapply(function(a, b) { e <- ferr(f, a, b); if (obj == "loss") mean(SEV[e]) else -mean(e %in% c("right", "right_none")) }, t1, t2)]
  g[order(v, -t1)][1]
}

# ---- model fitters: return list(pre = prevalidated train scores, te = test scores) --------------
fit_logit <- function(tr, te, cols) {
  foldid <- as.integer(factor(key$fold[tr]))
  cv <- cv.glmnet(X[tr, cols], key$y[tr], family = "binomial", foldid = foldid, keep = TRUE, type.measure = "deviance", nlambda = 40)
  i <- which(cv$lambda == cv$lambda.min); pre <- cv$fit.preval[, i]
  if (any(pre < 0 | pre > 1)) pre <- plogis(pre)
  list(pre = pre, te = as.numeric(predict(cv, X[te, cols], s = "lambda.min", type = "response")), cv = cv)
}
# choice set: person rows (person-side features; filing-constant columns zeroed) + one "none" row per filing
# carrying none_* copies of the filing-level features and a few roster summaries.
pcols <- setdiff(colnames(X), fcols)
build_choice <- function(idx, cols) {
  pc <- intersect(pcols, cols); fc <- intersect(fcols, cols)
  k <- key[idx]; Xp <- X[idx, pc, drop = FALSE]
  agg <- data.table(oid = k$OBJECTID, X[idx, intersect(c("t_head", "paid", "ft", "ceo09_any", "s9", "t_ceo", "off"), cols), drop = FALSE])
  agg <- agg[, lapply(.SD, max), by = oid]; setnames(agg, -1, paste0("none_max_", names(agg)[-1]))
  ff <- unique(data.table(oid = k$OBJECTID, X[idx, fc, drop = FALSE]), by = "oid")
  ff <- merge(ff, agg, by = "oid", sort = FALSE); setnames(ff, fc, paste0("none_", fc))
  nf <- ncol(ff) - 1
  Xn <- cbind(matrix(0, nrow(ff), length(pc)), 1, as.matrix(ff[, -1]))
  Xq <- cbind(Xp, 0, matrix(0, nrow(Xp), nf))
  colnames(Xn) <- colnames(Xq) <- c(pc, "none", names(ff)[-1])
  lab_none <- k[, .(has = any(l)), by = OBJECTID][match(ff$oid, OBJECTID), !has]
  list(X = rbind(Xq, Xn), oid = c(k$OBJECTID, ff$oid), status = c(k$y, as.integer(lab_none)),
       is_none = c(rep(FALSE, nrow(Xq)), rep(TRUE, nrow(Xn))), fold = c(k$fold, fl[match(ff$oid, OBJECTID), fold]))
}
softmax_by <- function(eta, oid) { d <- data.table(eta, oid); d[, p := exp(eta - max(eta)) / sum(exp(eta - max(eta))), by = oid]; d$p }
fit_clogit <- function(tr, te, cols) {
  A <- build_choice(tr, cols); B <- build_choice(te, cols)
  y <- stratifySurv(Surv(rep(1, length(A$status)), A$status), A$oid)
  pf <- ifelse(colnames(A$X) == "none", 0, 1)
  cv <- cv.glmnet(A$X, y, family = "cox", foldid = as.integer(factor(A$fold)), keep = TRUE, penalty.factor = pf, nlambda = 40, cox.ties = "breslow")
  i <- which(cv$lambda == cv$lambda.min)
  pre <- softmax_by(cv$fit.preval[, i], A$oid)[!A$is_none]
  te_p <- softmax_by(as.numeric(predict(cv, B$X, s = "lambda.min", type = "link")), B$oid)[!B$is_none]
  list(pre = pre, te = te_p, cv = cv, none_te = softmax_by(as.numeric(predict(cv, B$X, s = "lambda.min", type = "link")), B$oid)[B$is_none])
}

# ---- OOF driver ------------------------------------------------------------------------------------
# returns per-variant OOF scores and decisions; thresholds chosen on training prevalidated scores:
#   "all" = tuned on all training filings (model used everywhere); "low" = tuned on low-band training filings (router)
run <- function(fitter, cols, train_filter = NULL, label) {
  sc <- rep(NA_real_, nrow(key)); thr <- list()
  for (k in 1:5) {
    tr <- which(key$fold != k); te <- which(key$fold == k)
    if (!is.null(train_filter)) tr <- tr[train_filter[tr]]
    m <- fitter(tr, te, cols); sc[te] <- m$te
    fa <- fsum(key$OBJECTID[tr], key$l[tr], m$pre)
    lowo <- key$OBJECTID[tr][key$band2[tr] == "low"]
    thr[[k]] <- data.table(fold = k, all_loss = choose_thr(fa), low_loss = choose_thr(fa[oid %in% lowo]),
                           low_right = choose_thr(fa[oid %in% lowo], "right"))
    cat(label, "fold", k, "done\n")
  }
  list(sc = sc, thr = rbindlist(thr), label = label)
}
decide_oof <- function(r, which = "all_loss") {
  out <- list()
  for (k in 1:5) {
    te <- which(key$fold == k); th <- r$thr[fold == k]
    cc <- key[te, .(OBJECTID, person.id, l)][, score := r$sc[te]]
    out[[k]] <- lab_err(lab_decide(cc, "score", th[[paste0(which, ".t1")]], th[[paste0(which, ".t2")]]))
  }
  rbindlist(out)[fl[, .(OBJECTID, band2 = band, why2 = why)], on = "OBJECTID"]
}
router <- function(e_model) {
  b <- base[, .(OBJECTID, err, band2 = band, why2 = why)]
  rbind(b[band2 != "low"], e_model[band2 == "low", .(OBJECTID, err, band2, why2)])
}
score_rows <- function(e, model) rbind(lab_score(e)[, band2 := "all"], lab_score(e, "band2"), fill = TRUE)[, model := model][]

allc <- colnames(X)
# ---- one run per call: Rscript 01-models.R <model> <train: all|low> <dropped family or none> ----
if (length(ARGS) == 3) {
  mm <- ARGS[1]; trn <- ARGS[2]; drop <- ARGS[3]
  cols <- if (drop == "none") allc else setdiff(allc, fam[[drop]])
  r <- run(if (mm == "logit") fit_logit else fit_clogit, cols, if (trn == "low") key$band2 == "low" else NULL, paste(mm, trn, drop))
  dir.create(file.path(OUT, "runs"), showWarnings = FALSE)
  saveRDS(r, file.path(OUT, "runs", sprintf("%s_%s_%s.rds", mm, trn, drop)))
}
