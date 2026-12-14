# 02-score.R: assemble OOF runs -> results.csv, ablation.csv, oof.rds, coefficients, error transitions
suppressMessages({ library(data.table); library(glmnet); library(survival) })
OUT <- "~/Documents/PARTVII/lab-lowband/choice"
source(file.path(OUT, "01-models.R"))   # defines everything; ARGS empty -> runs nothing
rd <- function(n) readRDS(file.path(OUT, "runs", paste0(n, ".rds")))
V <- c("logit_all_none" = "glmnet logit (person rows)", "logit_low_none" = "glmnet logit, trained low band only",
       "clogit_all_none" = "clogit + none option (softmax within filing)", "clogit_low_none" = "clogit + none option, trained low band only")
res <- list(score_rows(base[, .(OBJECTID, err, band2 = band)], "step 09 baseline")); E <- list()
for (v in names(V)) {
  r <- rd(v); ea <- decide_oof(r, "all_loss"); el <- decide_oof(r, "low_loss"); er <- decide_oof(r, "low_right")
  res <- c(res, list(score_rows(ea, paste0(V[v], " | everywhere (thr tuned on all train filings, loss)")),
                     score_rows(router(el), paste0(V[v], " | router (thr tuned on low-band train filings, loss)")),
                     score_rows(router(er), paste0(V[v], " | router (thr tuned on low-band train filings, right %)"))))
  E[[v]] <- list(all = ea, low = el, right = er, thr = r$thr, sc = r$sc)
}
R <- rbindlist(res, fill = TRUE); setcolorder(R, c("model", "band2")); fwrite(R, file.path(OUT, "results.csv"))
print(R[band2 %in% c("all", "low")], nrows = 100)
for (v in names(V)) { cat(v, "\n"); print(E[[v]]$thr) }

# ablation
ab <- rbindlist(lapply(c("none", names(fam)), function(f) rbindlist(lapply(c("logit", "clogit"), function(m) {
  fn <- file.path(OUT, "runs", sprintf("%s_all_%s.rds", m, f)); if (!file.exists(fn)) return(NULL)
  r <- readRDS(fn); ea <- decide_oof(r, "all_loss"); el <- decide_oof(r, "low_loss"); er <- decide_oof(r, "low_right")
  data.table(model = m, dropped = f, all_right = lab_score(ea)$right, all_loss = lab_score(ea)$loss_per_100,
             router_low_right = lab_score(el[band2 == "low"])$right, router_low_loss = lab_score(el[band2 == "low"])$loss_per_100, rt_low_right = lab_score(er[band2 == "low"])$right, rt_low_loss = lab_score(er[band2 == "low"])$loss_per_100)
}))))
ab[, `:=`(d_all_loss = all_loss - all_loss[dropped == "none"], d_low_loss = router_low_loss - router_low_loss[dropped == "none"],
          d_low_right = router_low_right - router_low_right[dropped == "none"], d_rt_low_right = rt_low_right - rt_low_right[dropped == "none"], d_rt_low_loss = rt_low_loss - rt_low_loss[dropped == "none"]), by = model]
fwrite(ab, file.path(OUT, "ablation.csv")); print(ab)

# best variant = highest router low-band right % (loss-tuned or right-tuned thresholds)
cand_tab <- rbindlist(lapply(names(V), function(v) rbindlist(lapply(c("low", "right"), function(w)
  data.table(v = v, w = w, right = lab_score(E[[v]][[w]][band2 == "low"])$right, loss = lab_score(E[[v]][[w]][band2 == "low"])$loss_per_100)))))
print(cand_tab[order(-right)]); best <- cand_tab[order(-right, loss)][1]
cat("BEST:", best$v, best$w, "\n")
oof <- key[, .(OBJECTID, person.id, p = E[[best$v]]$sc)]
for (v in names(V)) oof[, (paste0("p_", v)) := E[[v]]$sc]
saveRDS(oof, file.path(OUT, "oof.rds"))

# error transitions in the low band vs step 09
eb <- E[[best$v]][[best$w]][band2 == "low"]
tr <- merge(base[band == "low", .(OBJECTID, s9 = err, why = why)], eb[, .(OBJECTID, m = err)], by = "OBJECTID")
ok <- function(x) x %in% c("right", "right_none")
tr[, change := fcase(!ok(s9) & ok(m), "fixed", ok(s9) & !ok(m), "broken", ok(s9) & ok(m), "both right", default = "both wrong")]
cat("transition s9 -> model:\n"); print(dcast(tr, s9 ~ m, value.var = "OBJECTID", fun.aggregate = length))
tr[, why_s := sub(";.*", "", why)]
wt <- tr[, .(n = .N, s9_right = sum(ok(s9)), model_right = sum(ok(m)), fixed = sum(change == "fixed"), broken = sum(change == "broken")), by = why_s][order(-n)]
print(wt); fwrite(wt, file.path(OUT, "lowband-by-why.csv"))
fwrite(tr, file.path(OUT, "lowband-transitions.csv"))
saveRDS(list(E = E, best = best), file.path(OUT, "scored.rds"))
