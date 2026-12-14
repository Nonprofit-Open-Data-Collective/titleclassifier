# analyze.R: which step-09 low-band errors joint decoding fixes / creates, by why2 and error type;
# joint vs per-filing (same score) to isolate what the structure itself adds; feature importance.
suppressMessages({ library(data.table); library(xgboost) })
setwd("~/Documents/PARTVII/lab-lowband/panel")
E <- readRDS("errs.rds")
ok <- function(x) x %in% c("right", "right_none")
cmp <- function(a, b, lab) {
  m <- a[, .(OBJECTID, band2, why2, e0 = err)][b[, .(OBJECTID, e1 = err)], on = "OBJECTID"][band2 == "low"]
  m[, why := sub(";.*", "", why2)]
  cat("\n=====", lab, ": low band\n")
  print(m[, .(fixed = sum(!ok(e0) & ok(e1)), broken = sum(ok(e0) & !ok(e1)), changed_err = sum(!ok(e0) & !ok(e1) & e0 != e1))])
  cat("-- fixed, by old error type\n"); print(m[!ok(e0) & ok(e1), .N, by = e0][order(-N)])
  cat("-- broken, by new error type\n"); print(m[ok(e0) & !ok(e1), .N, by = e1][order(-N)])
  cat("-- net by why2 (first clause)\n")
  print(m[, .(n = .N, base_right = sum(ok(e0)), new_right = sum(ok(e1)), fixed = sum(!ok(e0) & ok(e1)), broken = sum(ok(e0) & !ok(e1))), by = why][order(-n)])
  invisible(m)
}
m1 <- cmp(E$base, E$jl, "step 09 -> joint HMM (low-tuned)")
m2 <- cmp(E$pfl, E$jl, "per-filing xgb (low-tuned) -> joint HMM (low-tuned)")
m3 <- cmp(E$base, E$pfl, "step 09 -> per-filing xgb (low-tuned)")
m4 <- cmp(E$pf, E$ja, "per-filing xgb (all-tuned) -> joint HMM (all-tuned), all bands")
for (b in c("high", "medium")) {
  m <- E$pf[, .(OBJECTID, band2, e0 = err)][E$ja[, .(OBJECTID, e1 = err)], on = "OBJECTID"][band2 == b]
  cat("\n", b, ": pf->joint fixed", m[!ok(e0) & ok(e1), .N], "broken", m[ok(e0) & !ok(e1), .N], "\n")
}
saveRDS(list(m1 = m1, m2 = m2, m3 = m3), "compare.rds")
