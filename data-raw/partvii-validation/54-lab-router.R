# 54-lab-router.R: referee and router search over the lab's models (F-059)
#
#   Rscript data-raw/partvii-validation/53-lab-low-band.R foundation baseline   # first
#   (the paradigm agents write lab-lowband/{choice,boost,panel,rules}/oof.rds)
#   Rscript data-raw/partvii-validation/54-lab-router.R
#
# 1. Referee: every model's out-of-fold score is re-decided by one procedure.
#    For each fold, the thresholds (t1 for the top person, t2 for a second)
#    are chosen to maximize right filings on the other folds' low-band
#    filings, then applied to the held-out fold.
# 2. Ensemble: the mean of the models' within-filing rank-normalized scores.
# 3. Router search: which filings can be certified? Per filing, signals are
#    the ensemble's top score, its margin over the second person, how many
#    models agree on the top person, and whether step 09 agrees. A
#    depth-limited tree, fit out of fold, sorts filings into regions. A
#    region whose Wilson lower bound is 96% or more could be accepted
#    without review (the working bar).

suppressMessages({ library(data.table); library(rpart) })
options(width = 200)
args <- commandArgs(trailingOnly = TRUE)
source("data-raw/partvii-validation/53-lab-low-band.R")
LL <- file.path(PV, "lab-lowband")
wil <- function(x, n, z = 1.96) ifelse(n == 0, NA_real_, (x / n + z^2 / (2 * n) - z * sqrt(x / n * (1 - x / n) / n + z^2 / (4 * n^2))) / (1 + z^2 / n))

cand <- readRDS(file.path(LL, "cand.rds"))[, .(OBJECTID, person.id, l, fold, band2, s9_pick)]
fl   <- readRDS(file.path(LL, "filings.rds"))
rd <- function(d, col = "p") { x <- readRDS(file.path(LL, d, "oof.rds")); setDT(x); x[, .(OBJECTID, person.id, s = get(col))] }
M <- list(boost = rd("boost"), choice = rd("choice"), panel = rd("panel", "q_joint"), rules = rd("rules"))
for (m in names(M)) cand[M[[m]], on = c("OBJECTID", "person.id"), (paste0("s_", m)) := i.s]
cand[, s_09 := as.numeric(s9_pick)]
# rank-normalize within filing: the top person 1, the rest by score share
for (m in c("boost", "choice", "panel")) cand[, (paste0("n_", m)) := { v <- get(paste0("s_", m)); v[is.na(v)] <- 0; v }]
cand[, s_ens := (n_boost + n_choice + n_panel) / 3]

# ---- 1. referee: one nested threshold procedure --------------------------------
grid1 <- c(seq(0.05, 0.6, 0.05)); grid2 <- c(0.7, 0.8, 0.9, 0.95, 1.01)
nested <- function(sc, scope = "low") {
  out <- list()
  for (k in 1:5) {
    tr <- cand[fold != k & (scope == "all" | band2 == "low")]
    best <- NULL; bv <- -Inf
    for (a in grid1) for (b in grid2) {
      e <- lab_err(lab_decide(tr, sc, a, b)); v <- mean(e$err %in% c("right", "right_none")) - 1e-4 * mean(SEV[e$err])
      if (v > bv) { bv <- v; best <- c(a, b) } }
    te <- cand[fold == k]
    out[[k]] <- lab_decide(te, sc, best[1], best[2])[, fold := k]
  }
  rbindlist(out)
}
dec <- list(); res <- list()
for (m in c("s_boost", "s_choice", "s_panel", "s_ens")) {
  d <- nested(m); dec[[m]] <- d
  e <- lab_err(d)[fl, on = "OBJECTID"]
  # router: model in the low band, step 09 elsewhere
  d9 <- lab_decide(cand, "s_09", 0.5, 0.5)
  rt <- rbind(d[OBJECTID %in% fl[band == "low", OBJECTID]], d9[OBJECTID %in% fl[band != "low", OBJECTID]], fill = TRUE)
  er <- lab_err(rt)[fl, on = "OBJECTID"]
  res[[m]] <- rbind(lab_score(er[band == "low"])[, `:=`(model = m, set = "low band")],
                    lab_score(er)[, `:=`(model = m, set = "router, all filings")],
                    lab_score(e)[, `:=`(model = m, set = "model everywhere, all filings")],
                    lab_score(e[band != "low"])[, `:=`(model = m, set = "model everywhere, high+medium")])
}
e9 <- lab_err(lab_decide(cand, "s_09", 0.5, 0.5))[fl, on = "OBJECTID"]
er <- lab_err(lab_decide(cand, "s_rules", 0.5, 0.5))[fl, on = "OBJECTID"]
R <- rbindlist(c(list(lab_score(e9[band == "low"])[, `:=`(model = "step 09", set = "low band")],
                      lab_score(e9)[, `:=`(model = "step 09", set = "router, all filings")],
                      lab_score(er[band == "low"])[, `:=`(model = "s_rules", set = "low band")],
                      lab_score(er)[, `:=`(model = "s_rules", set = "router, all filings")]), res), fill = TRUE)
setcolorder(R, c("model", "set"))
cat("== referee: one nested threshold procedure ==\n"); print(R[order(set, -right)])
fwrite(R, file.path(LL, "REFEREE.csv"))

# ---- 2. router search: which filings can be certified? -------------------------
d <- dec[["s_ens"]]
top <- function(sc) { x <- cand[, .(OBJECTID, person.id, v = get(sc))][order(OBJECTID, -v)]; x[, .SD[1], by = OBJECTID][, .(OBJECTID, pid = person.id, v)] }
sig <- top("s_ens")[, .(OBJECTID, ens_top = v, ens_pid = pid)]
sec <- cand[order(OBJECTID, -s_ens), .(second = s_ens[2]), by = OBJECTID]; sig[sec, on = "OBJECTID", margin := ens_top - fcoalesce(i.second, 0)]
for (m in c("boost", "choice", "panel")) { t <- top(paste0("s_", m)); sig[t, on = "OBJECTID", (paste0("agree_", m)) := (i.pid == ens_pid)] }
sig[, n_agree := agree_boost + agree_choice + agree_panel]
p9 <- cand[s9_pick == TRUE, .(s9 = paste(sort(person.id), collapse = "|"), n9 = .N), by = OBJECTID]
sig[p9, on = "OBJECTID", `:=`(s9 = i.s9, n9 = i.n9)]; sig[is.na(n9), n9 := 0L]
pk <- d[pick == TRUE, .(ens = paste(sort(person.id), collapse = "|"), nens = .N), by = OBJECTID]
sig[pk, on = "OBJECTID", `:=`(ens = i.ens, nens = i.nens)]; sig[is.na(nens), nens := 0L]
sig[, agree09 := fcoalesce(ens, "") == fcoalesce(s9, "")]
# the router's decision: the ensemble in the low band, step 09 elsewhere
d9 <- lab_decide(cand, "s_09", 0.5, 0.5)
d  <- rbind(d[OBJECTID %in% fl[band == "low", OBJECTID]], d9[OBJECTID %in% fl[band != "low", OBJECTID]], fill = TRUE)
pk <- d[pick == TRUE, .(ens = paste(sort(person.id), collapse = "|"), nens = .N), by = OBJECTID]
sig[, c("ens", "nens") := NULL]; sig[pk, on = "OBJECTID", `:=`(ens = i.ens, nens = i.nens)]; sig[is.na(nens), nens := 0L]
sig[, agree09 := fcoalesce(ens, "") == fcoalesce(s9, "")]
ee <- lab_err(d)[, .(OBJECTID, err)]
sig <- merge(sig, ee, by = "OBJECTID"); sig <- merge(sig, fl[, .(OBJECTID, band, fold, form_ez, staffed, sr_position)], by = "OBJECTID")
sig[, ok := err %in% c("right", "right_none")]
sig[, named := nens > 0]
cat("\n== ensemble decision (router: in low band), certification signals ==\n")
tab <- sig[, .(filings = .N, right = round(100 * mean(ok), 1), lo95 = round(100 * wil(sum(ok), .N), 1)), by = .(band, agree09, n_agree)][order(band, -agree09, -n_agree)]
print(tab)
# out-of-fold tree on the signals; regions certified when the lower bound clears 96%
for (k in 1:5) {
  tr <- sig[fold != k]
  fit <- rpart(ok ~ ens_top + margin + n_agree + agree09 + band + named + form_ez + staffed, data = tr, method = "class",
               control = rpart.control(maxdepth = 3, minbucket = 60, cp = 0.002))
  lv <- predict(fit, sig[fold == k], type = "prob")[, "TRUE"]
  sig[fold == k, p_ok := lv]
}
sig[, cert := cut(p_ok, c(-Inf, 0.8, 0.9, 0.96, 0.985, Inf), labels = c("<0.80", "0.80-0.90", "0.90-0.96", "0.96-0.985", ">=0.985"))]
ct <- sig[, .(filings = .N, right = round(100 * mean(ok), 1), lo95 = round(100 * wil(sum(ok), .N), 1),
              low_band = sum(band == "low")), by = cert][order(cert)]
cat("\n== out-of-fold tree: predicted correctness vs realized ==\n"); print(ct)
# a simple, explainable band rule from the agreement signals
sig[, band_new := fcase(agree09 & n_agree == 3 & band %in% c("high", "medium"), "high",
                        agree09 & n_agree == 3, "high (from low)",
                        n_agree == 3, "medium",
                        n_agree == 2, "medium-low",
                        default = "low")]
bn <- sig[, .(filings = .N, right = round(100 * mean(ok), 1), lo95 = round(100 * wil(sum(ok), .N), 1)), by = band_new][order(-right)]
cat("\n== agreement bands (ensemble router decisions) ==\n"); print(bn)
fwrite(rbind(tab[, table := "agreement"], ct[, table := "tree"], bn[, table := "bands"], fill = TRUE), file.path(LL, "ROUTER.csv"))
saveRDS(sig, file.path(LL, "router-signals.rds"))

# ---- 3. structure from the rest of the 990: size (Part I employees, expenses) ----
# A plain xgboost person model (depth 3), out of fold, with and without the
# filing's employees (Part I line 5), total expenses and revenue; thresholds
# chosen by the same nested procedure. Does the "is there an executive at
# all" question improve?
if ("size" %in% args) {
  suppressMessages(library(xgboost))
  P <- readRDS(file.path(LL, "cand.rds"))
  p1 <- rbindlist(lapply(0:1, function(R) fread(file.path(PV, sprintf("round%d/filing-part1.csv", R)))), fill = TRUE)
  fp <- as.data.table(arrow::read_parquet(file.path(PV, "lab-panel/filings.parquet"), col_select = c("OBJECTID", "exp", "rev")))
  P[unique(p1[, .(OBJECTID, employees)]), on = "OBJECTID", employees := i.employees]
  P[fp, on = "OBJECTID", `:=`(exp = i.exp, rev = i.rev)]
  drop <- c("OBJECTID", "person.id", "org_id", "ein", "name", "title", "EMP_ID", "l", "y", "res", "band", "why", "fold", "why2", "diag.th_out", "yr", "taxyr", "round")
  num_cols <- setdiff(names(P)[vapply(P, function(v) is.numeric(v) || is.logical(v), TRUE)], drop)
  base_cols <- setdiff(num_cols, c("employees", "exp", "rev"))
  cats <- c("band2", "lead", "ceo_path", "role", "sr_position", "net_role", "formtype")
  mm <- function(cols) { X <- as.matrix(P[, lapply(.SD, as.numeric), .SDcols = cols])
    C <- model.matrix(~ . - 1, data = P[, lapply(.SD, function(v) factor(fcoalesce(as.character(v), "NA"))), .SDcols = cats])
    cbind(X, C) }
  run <- function(cols, nm) {
    X <- mm(cols); P[, (nm) := NA_real_]
    for (k in 1:5) { tr <- P$fold != k
      fit <- xgb.train(list(objective = "binary:logistic", max_depth = 3, eta = 0.05, subsample = 0.8, colsample_bytree = 0.8, nthread = 8),
                       xgb.DMatrix(X[tr, ], label = P$y[tr]), nrounds = 400, verbose = 0)
      P[!tr, (nm) := predict(fit, xgb.DMatrix(X[!tr, ]))] }
  }
  run(base_cols, "s_base"); run(c(base_cols, "employees", "exp", "rev"), "s_size")
  cand[P, on = c("OBJECTID", "person.id"), `:=`(s_base = i.s_base, s_size = i.s_size)]
  out <- rbindlist(lapply(c("s_base", "s_size"), function(m) { e <- lab_err(nested(m))[fl, on = "OBJECTID"]
    rbind(lab_score(e[band == "low"])[, set := "low band"], lab_score(e)[, set := "everywhere"])[, model := m] }))
  cat("\n== adding size (employees, expenses, revenue) ==\n"); print(out)
  fwrite(out, file.path(LL, "SIZE-TEST.csv"))
}
