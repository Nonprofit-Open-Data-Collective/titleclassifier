# 49-review-pilot.R: the CEO confidence bands and the review queue on round 1 (F-051)
#
#   Rscript data-raw/partvii-validation/49-review-pilot.R draw    # resolve round 1, measure bands, write 2 review batches
#   (give each batch-N.txt to a reviewer; it writes answers-N.csv beside it)
#   Rscript data-raw/partvii-validation/49-review-pilot.R score   # apply the answers, score before / after
#
# Inputs: PARTVII/lab-panel/classified.parquet, round1 row-key and consensus,
# schedr SR-P02 files (network.x), n990-pilot/filing-network.csv (network.role).
# Outputs: PARTVII/review-pilot/, panel-results/eval-ceo-confidence-round1.csv.
STAGE <- commandArgs(TRUE)[1]
suppressMessages({ library(data.table); library(arrow); devtools::load_all(quiet = TRUE) })
if (identical(STAGE, "draw")) {
  PV <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
  rk <- fread(file.path(PV, "round1/row-key.csv"))
  cls <- as.data.table(open_dataset(file.path(PV, "lab-panel/classified.parquet")) |> dplyr::filter(OBJECTID %in% unique(rk$OBJECTID)) |> dplyr::collect())
  drop <- grep("^(role\\.|org\\.leadership|org\\.ceo\\.parttime|org\\.volunteer|org\\.leader\\.parttime|org\\.board\\.parttime|diag\\.)", names(cls), value = TRUE)
  cls[, (drop) := NULL]
  sr <- rbindlist(lapply(list.files(file.path(PV, "schedr"), "^SR-P02.*parquet$", full.names = TRUE), function(f) as.data.table(read_parquet(f, col_select = c("ORG_EIN", "TAX_YEAR", "SR_02_RLTD_ORG_EIN")))))
  sr[, `:=`(taxyr = as.integer(TAX_YEAR), rel = gsub("\\D", "", SR_02_RLTD_ORG_EIN))]
  ties <- unique(rbind(sr[, .(e9 = ORG_EIN, taxyr)], sr[, .(e9 = rel, taxyr)]))[, tie := 1]
  fk <- unique(rk[, .(OBJECTID, e9 = gsub("\\D", "", ein), taxyr)])[ties, on = c("e9", "taxyr"), tie := i.tie]
  cls[fk, on = "OBJECTID", network.x := fifelse(is.na(i.tie), 0, 1)]
  fn <- fread(file.path(PV, "n990-pilot/filing-network.csv"))
  cls[fn, on = "OBJECTID", network.role := i.net_role]
  r <- as.data.table(resolve_roles(as.data.frame(cls), diagnostics = TRUE))
  saveRDS(r, file.path(PV, "round1", "resolved-current.rds"))
  cat(nrow(r), "rows\n")
  rm(list = setdiff(ls(), c("STAGE", "PV")))
  suppressMessages({ library(data.table) })
  PV <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
  r <- readRDS(file.path(PV, "round1", "resolved-current.rds"))
  rk <- fread(file.path(PV, "round1/row-key.csv")); cs <- fread(file.path(PV, "round1/consensus.csv"))
  rk[cs, on = "row_id", l := toupper(as.character(i.ceo)) %in% c("Y","TRUE")]
  org <- fread(file.path(PV, "lab-panel/label-round1-orgs.csv"))
  p <- r[role.primary == TRUE]
  p[rk, on = c("OBJECTID","TABLE_ID"), `:=`(l = i.l, org_id = i.org_id)]
  # a person's label: any of their rows
  lp <- merge(r[, .(OBJECTID, TABLE_ID, person.id)], rk[, .(OBJECTID, TABLE_ID, l)], by = c("OBJECTID","TABLE_ID"))[, .(l = any(l)), by = .(OBJECTID, person.id)]
  p[lp, on = c("OBJECTID","person.id"), l := i.l]
  p[is.na(l), l := FALSE]
  num <- function(x) { x <- suppressWarnings(as.numeric(x)); x[is.na(x)] <- 0; x }
  p[, `:=`(comp = num(tot.comp), hrs = num(tot.hours), T = toupper(paste(title.raw, title.standard)))]
  f <- p[, {
    ci <- which(role.final == "CEO"); li <- which(l)
    res <- if (setequal(ci, li)) "right" else if (!length(li)) "extra" else if (!length(ci)) "miss" else if (!length(intersect(ci, li))) "swap" else "extra"
    topc <- max(c(0, comp))
    .(res = res, n_ceo = length(ci), lead = org.leadership[1], path = paste(sort(unique(role.ceo[ci])), collapse = "+"),
      ceo_top = length(ci) > 0 && any(comp[ci] >= topc & comp[ci] > 0), ceo_ft = length(ci) > 0 && any(hrs[ci] >= 35),
      ceo_pres_only = length(ci) > 0 && all(grepl("PRES", T[ci]) & !grepl("CEO|CHIEF EXEC|EXECUTIVE DIRECTOR|ADMINISTRATOR", T[ci])),
      netrev = org.network.review[1], netx = network.x[1], vol = org.volunteer[1], ceo_pt = org.ceo.parttime[1],
      ez = formtype[1] %in% c("990EZ","990-EZ"), any_paid = any(comp > 0), n_paid_ft = sum(comp > 0 & hrs >= 35),
      second = if (length(ci) == 1 && comp[ci] > 0) max(c(0, comp[-ci][role.final[-ci] != "BOARD"])) / comp[ci] else NA_real_,
      org_id = org_id[1], band = org.ceo.confidence[1], why = org.ceo.review[1])
  }, by = OBJECTID]
  f[unique(rk[, .(org_id, ein)]), on = "org_id", ein := i.ein][org, on = "ein", holdout := i.holdout]
  saveRDS(f, file.path(PV, "round1", "filing-conf.rds"))
  f[, w := c(right = 0, swap = 5, miss = 3, extra = 1)[res]]
  tab <- function(by) { x <- f[, .(n = .N, right = round(100 * mean(res == "right"), 1), loss100 = round(100 * mean(w), 1)), by = by][order(-n)]; print(x) }
  cat("holdout in round 1:", f[holdout == TRUE, .N], "\n")
  tab("lead"); tab("path"); tab(c("lead", "ceo_pres_only")); tab(c("lead","netx")); tab("netrev"); tab(c("lead","ceo_top")); tab(c("lead","ceo_ft")); tab("ez")
  f[lead == "imputed" & !is.na(second), sb := cut(second, c(-Inf, .5, .8, 1.01, Inf))]; tab(c("lead","sb"))
  rm(list = setdiff(ls(), c("STAGE", "PV")))
  suppressMessages(library(data.table))
  source("data-raw/partvii-validation/lab-eval-helpers.R")
  f <- readRDS(file.path(PV, "round1", "filing-conf.rds"))
  f[, ok := res == "right"]; f[, w := c(right = 0, swap = 5, miss = 3, extra = 1)[res]]
  tot_err <- f[ok == FALSE, .N]; tot_loss <- f[, sum(w)]
  b <- f[, .(filings = .N, share = round(100 * .N / nrow(f), 1), right = round(100 * mean(ok), 1), lo95 = round(100 * lab_wilson_lo(sum(ok), .N), 1),
             errors = sum(!ok), err_share = round(100 * sum(!ok) / tot_err, 1), loss_share = round(100 * sum(w) / tot_loss, 1)), by = band][order(match(band, c("high","medium","low")))]
  print(b)
  cat("\nby reason:\n"); print(f[, .(n = .N, right = round(100 * mean(ok), 1), errors = sum(!ok)), by = .(band, why)][order(band, -n)])
  # cluster bootstrap for high band
  set.seed(1); h <- f[band == "high"]; orgs <- unique(h$org_id)
  bs <- replicate(1000, { s <- sample(orgs, replace = TRUE); h[data.table(org_id = s), on = "org_id", allow.cartesian = TRUE][, mean(ok)] })
  cat("\nhigh band, org-cluster bootstrap 95%:", round(100 * quantile(bs, c(.025, .975)), 1), "\n")
  fwrite(b, "data-raw/partvii-validation/panel-results/eval-ceo-confidence-round1.csv")
  rm(list = setdiff(ls(), c("STAGE", "PV")))
  PV <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
  r <- readRDS(file.path(PV, "round1", "resolved-current.rds"))
  q <- as.data.table(ceo_review_queue(as.data.frame(r)))
  set.seed(51)
  q[, k := sample(.N), by = org.ceo.review]
  # up to 10 per reason, one filing per org-reason to spread orgs
  q[r[, .(object.id = object.id[1], OBJECTID = OBJECTID[1]), by = object.id][, .(object.id, OBJECTID)], on = "object.id", OBJECTID := i.OBJECTID]
  s <- q[order(k)][, head(.SD, 10), by = org.ceo.review][1:60]
  out <- file.path(PV, "review-pilot"); dir.create(out, showWarnings = FALSE)
  fwrite(s[, .(object.id, OBJECTID, org.ceo.review, current_ceo)], file.path(out, "sample.csv"))
  for (b in 1:2) {
    ss <- s[seq(b, .N, 2)]
    writeLines(c(ceo_review_prompt(), "", "CASES", "", paste(ss$case, collapse = "\n\n")), file.path(out, sprintf("batch-%d.txt", b)))
  }
  cat(nrow(s), "sampled;", table(s$org.ceo.review), "\n")
  cat(substr(s$case[1], 1, 900), "\n")
} else if (identical(STAGE, "score")) {
  PV <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII")); out <- file.path(PV, "review-pilot")
  r <- readRDS(file.path(PV, "round1", "resolved-current.rds"))
  s <- fread(file.path(out, "sample.csv"))
  a <- rbindlist(lapply(list.files(out, "^answers-.*csv$", full.names = TRUE), fread, colClasses = "character"), fill = TRUE)
  cat("answers:", nrow(a), "of", nrow(s), "; missing:", length(setdiff(s$object.id, a$object.id)), "\n")
  rv <- as.data.table(apply_ceo_review(as.data.frame(r[object.id %in% s$object.id]), a))
  rk <- fread(file.path(PV, "round1/row-key.csv")); cs <- fread(file.path(PV, "round1/consensus.csv"))
  rk[cs, on = "row_id", l := toupper(as.character(i.ceo)) %in% c("Y","TRUE")]
  score <- function(x) {
    x <- merge(x[, .(OBJECTID, TABLE_ID, object.id, person.id, ceo = role.final == "CEO")], rk[, .(OBJECTID, TABLE_ID, l)], by = c("OBJECTID","TABLE_ID"), all.x = TRUE)
    x[is.na(l), l := FALSE]
    pp <- x[, .(ceo = any(ceo), l = any(l)), by = .(object.id, person.id)]
    pp[, {ci <- person.id[ceo]; li <- person.id[l]
          .(res = if (setequal(ci, li)) "right" else if (!length(li)) "extra" else if (!length(ci)) "miss" else if (!length(intersect(ci, li))) "swap" else "extra")}, by = object.id]
  }
  b0 <- score(r[object.id %in% s$object.id]); b1 <- score(rv)
  m <- merge(b0, b1, by = "object.id", suffixes = c("_before", "_after"))[s[, .(object.id, why = org.ceo.review)], on = "object.id"]
  m[a, on = "object.id", conf := i.confidence]
  w <- c(right = 0, swap = 5, miss = 3, extra = 1)
  cat("\nbefore vs after review (60 low-band filings):\n")
  print(m[, .(filings = .N, right_before = sum(res_before == "right"), right_after = sum(res_after == "right"),
              loss100_before = round(100 * mean(w[res_before]), 1), loss100_after = round(100 * mean(w[res_after]), 1))])
  print(m[, .(n = .N, before = sum(res_before == "right"), after = sum(res_after == "right")), by = why])
  print(m[, .(n = .N, after_right = sum(res_after == "right")), by = conf])
  cat("\ntransitions:\n"); print(m[, .N, by = .(res_before, res_after)][order(-N)])
  fwrite(m, file.path(out, "scored.csv"))
} else stop("stage: draw or score")
