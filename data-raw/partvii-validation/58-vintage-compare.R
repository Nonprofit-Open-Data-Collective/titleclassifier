# 58-vintage-compare.R
# Are the CEO labels of the current package better than the ones in the full
# Part VII panel on S3 (s3://nccs-efile/dev/synthid/partvii-v3_1/classified/,
# built 2026-10-26 with titleclassifier 91ca48d)?
#
#   Rscript data-raw/partvii-validation/58-vintage-compare.R fetch [workers]
#   Rscript data-raw/partvii-validation/58-vintage-compare.R run   [workers]
#   Rscript data-raw/partvii-validation/58-vintage-compare.R score
#
# fetch: the S3 panel's rows, TY2010-2024, for (a) the 214 organizations of the
#   two hand-labeled CEO sets (ceo-sample, ceo-holdout; 24-ceo-sample.R) and
#   (b) 1,000 random organizations that filed in TY2022, with synthid EMP_IDs
#   from emp-map. Writes PARTVII_DIR/vintage/{old,people}.parquet.
# run: the working-tree package on the same raw Part VII rows, as a user runs
#   it on a panel: classify_titles() (steps 01-09), ceo_panel_continuity(),
#   ceo_rerank(). Variants: without network input ("new"), the ranker in
#   swap mode ("new, swap"), step 09 alone ("new, no ranker"), and with
#   network.x from Schedule R part II ties in the same tax year ("new + SR").
# score: both vintages against the consensus labels (rows, and each filing's
#   set of chief executives, as 26-ceo-score.R), with a paired organization
#   bootstrap of the difference; and, on the random organizations, how often
#   the filing's CEO changed between vintages.

suppressMessages({ library(data.table); library(arrow); library(dplyr) })
PV    <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
OUT   <- file.path(PV, "vintage"); dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
REPO  <- "data-raw/partvii-validation"
RES   <- file.path(REPO, "panel-results")
# By default the labels are consensus-original.csv: consensus.csv as it was
# before the open rows were decided (26-ceo-score.R now folds the decisions
# into consensus.csv, which then equals consensus-decided.csv).
# LABELS=restored, labdef or labdefA scores against consensus-<LABELS>.csv
# (61-labdef-relabel.R). restored: rows dropped from the original put back;
# decided: every open row decided (62-decide-open-rows.R).
# labdef:
# the older labels with the lab's CEO definition applied to the disputed
# filings (LABELS=labdefA: labeler A on the disagreements). coceo: the decided
# labels with the swap / swap + drop filings relabeled (65-coceo-relabel.R).
# Outputs then carry the suffix.
LBL   <- if (Sys.getenv("LABELS") %in% c("restored", "decided", "labdef", "labdefA", "coceo")) paste0("-", Sys.getenv("LABELS")) else ""
S3    <- "dev/synthid/partvii-v3_1"
YEARS <- 2010:2024
SRDIR <- Sys.getenv("EFILE_V2_3_DIR", "C:/Users/jlecy/Documents/EFILE_BUILD_SEPT_2026/EFILE_V2_3")
args  <- commandArgs(trailingOnly = TRUE)
STAGE <- args[1]
NW    <- if (length(args) > 1) as.integer(args[2]) else max(1L, parallel::detectCores(logical = FALSE) - 2L)
t0    <- Sys.time()
s3fs  <- function() arrow::S3FileSystem$create(anonymous = TRUE, region = "us-east-1")

if (identical(STAGE, "fetch")) {
  lab <- rbind(fread(file.path(REPO, "ceo-sample", "sample.csv"))[, .(org_id, EIN2, set = "ceo-sample")],
               fread(file.path(REPO, "ceo-holdout", "sample.csv"))[, .(org_id, EIN2, set = "ceo-holdout")])
  ds22 <- open_dataset(sprintf("nccs-efile/%s/classified/classified-2022.parquet", S3), filesystem = s3fs(), format = "parquet")
  e22  <- unique(as.data.table(collect(select(ds22, EIN2)))$EIN2)
  set.seed(58)
  rnd  <- data.table(org_id = NA_character_, EIN2 = sample(setdiff(e22, lab$EIN2), 1000), set = "random")
  orgs <- rbind(lab, rnd); fwrite(orgs, file.path(OUT, "orgs.csv"))
  ids  <- orgs$EIN2
  cl <- parallel::makePSOCKcluster(NW); on.exit(parallel::stopCluster(cl))
  parallel::clusterExport(cl, c("S3", "ids", "s3fs"))
  old <- rbindlist(parallel::parLapply(cl, YEARS, function(y) {
    suppressMessages({ library(arrow); library(dplyr) })
    ds <- open_dataset(sprintf("nccs-efile/%s/classified/classified-%d.parquet", S3, y), filesystem = s3fs(), format = "parquet")
    data.table::as.data.table(collect(filter(ds, EIN2 %in% ids)))
  }), fill = TRUE)
  bk <- sort(unique(substring(gsub("\\D", "", ids), 8, 9)))
  ppl <- rbindlist(parallel::parLapply(cl, bk, function(b) {
    suppressMessages(library(arrow))
    s3 <- arrow::s3_bucket("nccs-efile", anonymous = TRUE, region = "us-east-1")
    p <- data.table::as.data.table(read_parquet(s3$path(sprintf("%s/people-by-ein/bucket=%s/part-0.parquet", S3, b)),
                                                col_select = c("ein", "taxyr", "OBJECTID", "TABLE_ID", "PERSON_YEAR_ID")))
    p <- p[ein %in% ids]
    if (!nrow(p)) return(NULL)
    e <- tryCatch(data.table::as.data.table(read_parquet(s3$path(sprintf("%s/emp-map/bucket=%s/part-0.parquet", S3, b)),
                                                         col_select = c("PERSON_YEAR_ID", "EMP_ID"))), error = function(e) NULL)
    if (is.null(e)) return(p[, EMP_ID := NA_character_])
    merge(p, e, by = "PERSON_YEAR_ID", all.x = TRUE)
  }), fill = TRUE)
  write_parquet(old, file.path(OUT, "old.parquet")); write_parquet(ppl, file.path(OUT, "people.parquet"))
  cat(sprintf("fetched %d rows, %d filings, %d orgs (%d labeled); %d people rows, %.0f%% with EMP_ID (%.1f min)\n",
              nrow(old), uniqueN(old$OBJECTID), uniqueN(old$EIN2), sum(orgs$set != "random"),
              nrow(ppl), 100 * mean(!is.na(ppl$EMP_ID)), as.numeric(Sys.time() - t0, units = "mins")))

} else if (identical(STAGE, "run")) {
  old <- as.data.table(read_parquet(file.path(OUT, "old.parquet")))
  ppl <- as.data.table(read_parquet(file.path(OUT, "people.parquet"), col_select = c("OBJECTID", "TABLE_ID", "EMP_ID")))
  raw_cols <- c(names(old)[seq_len(match("F9_07_COMP_DTK_COMP_OTH", names(old)))], "ntee_code_clean", "subsection_code")
  raw <- unique(old[, ..raw_cols], by = c("OBJECTID", "TABLE_ID"))
  raw[] <- lapply(raw, function(x) { x <- as.character(x); x[is.na(x)] <- ""; x })
  fil <- unique(raw$OBJECTID)
  chunks <- split(fil, cut(seq_along(fil), NW * 4, labels = FALSE))
  root <- normalizePath(".")
  cl <- parallel::makePSOCKcluster(NW)
  parallel::clusterExport(cl, "root", envir = environment())
  parallel::clusterEvalQ(cl, suppressMessages(devtools::load_all(root, quiet = TRUE)))
  res <- parallel::parLapply(cl, chunks, function(ids, raw) {
    x <- raw[raw$OBJECTID %in% ids, ]
    invisible(capture.output(out <- suppressMessages(classify_titles(as.data.frame(x), workers = 1, preserve_input = TRUE))))
    out
  }, raw = raw)
  parallel::stopCluster(cl)
  cls <- rbindlist(res, fill = TRUE)
  cat(sprintf("steps 01-09: %d rows, %d filings (%.1f min)\n", nrow(cls), uniqueN(cls$OBJECTID), as.numeric(Sys.time() - t0, units = "mins")))
  suppressMessages(devtools::load_all(".", quiet = TRUE))
  # network.x: the filing's EIN is a filer or a related org in Schedule R part II that year
  sr <- rbindlist(lapply(YEARS, function(y) {
    f <- file.path(SRDIR, sprintf("SR-P02-T01-ID-RLTD-TAX-EXEMPED-ORGS-%d.parquet", y))
    if (!file.exists(f)) return(NULL)
    as.data.table(read_parquet(f, col_select = c("ORG_EIN", "TAX_YEAR", "SR_02_RLTD_ORG_EIN")))
  }))
  sr[, `:=`(taxyr = as.character(TAX_YEAR), rel = gsub("\\D", "", SR_02_RLTD_ORG_EIN), e9 = gsub("\\D", "", ORG_EIN))]
  ties <- unique(rbind(sr[, .(e9, taxyr)], sr[, .(e9 = rel, taxyr)]))[, tie := 1]
  post <- function(d, rerank = TRUE, mode = "replace", t_keep = 0) {
    d <- copy(d)
    d[ppl, on = c("OBJECTID", "TABLE_ID"), EMP_ID := i.EMP_ID]; d[is.na(EMP_ID), EMP_ID := person.id]
    d <- ceo_panel_continuity(as.data.frame(d), person = "EMP_ID")
    as.data.table(if (rerank) ceo_rerank(d, person = "EMP_ID", mode = mode, t_keep = t_keep) else d)
  }
  new <- post(cls)
  new09 <- post(cls, rerank = FALSE)
  newsw <- post(cls, mode = "swap")
  newsd <- post(cls, mode = "swap", t_keep = 0.9)   # swap that may drop step 09's second CEO (F-063)
  cls[, e9 := gsub("\\D", "", ein)][ties, on = c("e9", "taxyr" = "taxyr"), tie := i.tie]
  cls[, network.x := fifelse(is.na(tie), 0, 1)][, c("e9", "tie") := NULL]
  rcols <- grep("^(role\\.|org\\.|diag\\.)", names(cls), value = TRUE)
  newsr <- post(as.data.table(resolve_roles(as.data.frame(cls[, !..rcols]))))
  keep <- function(d) { if (!"ceo.rank.score" %in% names(d)) d[, ceo.rank.score := NA_real_]
    d[, .(OBJECTID, TABLE_ID, object.id, person.id, dtk.name, dtk.comp, title.raw, ein, taxyr,
          role.primary, role.final, role.board, role.ceo, org.ceo.confidence, org.ceo.review, ceo.rank.score)] }
  write_parquet(keep(new), file.path(OUT, "new.parquet")); write_parquet(keep(new09), file.path(OUT, "new-no-ranker.parquet"))
  write_parquet(keep(newsr), file.path(OUT, "new-sr.parquet")); write_parquet(keep(newsw), file.path(OUT, "new-swap.parquet"))
  write_parquet(keep(newsd), file.path(OUT, "new-swap-drop.parquet"))
  cat(sprintf("network.x = 1 for %.0f%% of filings; re-ranked filings: %d / %d (%.1f min)\n",
              100 * cls[, network.x[1], by = OBJECTID][, mean(V1)],
              new[grepl("re-ranked", org.ceo.review), uniqueN(OBJECTID)], newsr[grepl("re-ranked", org.ceo.review), uniqueN(OBJECTID)],
              as.numeric(Sys.time() - t0, units = "mins")))

} else if (identical(STAGE, "score")) {
  old  <- as.data.table(read_parquet(file.path(OUT, "old.parquet"),
                                     col_select = c("OBJECTID", "TABLE_ID", "object.id", "person.id", "dtk.name", "dtk.comp", "title.raw",
                                                    "ein", "taxyr", "role.primary", "role.final", "role.board", "role.ceo")))
  runs <- list(old = old, `new, no ranker` = as.data.table(read_parquet(file.path(OUT, "new-no-ranker.parquet"))),
               new = as.data.table(read_parquet(file.path(OUT, "new.parquet"))),
               `new + SR` = as.data.table(read_parquet(file.path(OUT, "new-sr.parquet"))),
               `new, swap` = as.data.table(read_parquet(file.path(OUT, "new-swap.parquet"))))
  if (file.exists(file.path(OUT, "new-swap-drop.parquet")))
    runs$`new, swap + drop` <- as.data.table(read_parquet(file.path(OUT, "new-swap-drop.parquet")))
  orgs <- fread(file.path(OUT, "orgs.csv"))
  # labels: consensus rows of both sets (as scored by 26-ceo-score.R)
  G <- rbindlist(lapply(c("ceo-sample", "ceo-holdout"), function(s) {
    g <- fread(file.path(REPO, s, paste0("consensus", if (nzchar(LBL)) LBL else "-original", ".csv")), colClasses = "character")
    st <- fread(file.path(REPO, s, "sample.csv"), colClasses = "character")
    g[, `:=`(set = s, ceo = toupper(ceo) %in% c("TRUE", "Y"))][st, on = "org_id", EIN2 := i.EIN2]
  }), fill = TRUE)
  nk <- function(o, n, p, t = NULL) paste(sub("^OID-", "", o), toupper(gsub("\\s+", " ", trimws(n))), round(suppressWarnings(as.numeric(p))),
                                          if (is.null(t)) "" else toupper(gsub("\\s+", " ", trimws(t))))
  G[, `:=`(k1 = nk(OBJECTID, person, pay, title_raw), k2 = nk(OBJECTID, person, pay))]
  match_run <- function(cl) {
    cl <- copy(cl)[, `:=`(k1 = nk(object.id, dtk.name, dtk.comp, title.raw), k2 = nk(object.id, dtk.name, dtk.comp))]
    one <- function(k) { p <- cl[role.primary == TRUE, .(role.final = role.final[1], n = uniqueN(person.id)), by = c(k)]; setnames(p, k, "k"); p[n == 1] }
    p1 <- one("k1"); p2 <- one("k2")
    y <- G[, .(set, org_id, year, row_id, role, ceo, k1, k2)]
    y[p1, on = c(k1 = "k"), pred := i.role.final]
    y[is.na(pred), pred := p2$role.final[match(k2, p2$k)]]
    y[!is.na(pred) & !role %in% c("UNSURE", "NONE")][, pred_ceo := pred %in% "CEO"]
  }
  S <- rbindlist(lapply(names(runs), function(r) match_run(runs[[r]])[, run := r]))
  common <- S[, .N, by = row_id][N == length(runs), row_id]   # rows matched in every run
  S <- S[row_id %in% common]
  F <- S[, .(lab = paste(sort(row_id[ceo]), collapse = ";"), pred = paste(sort(row_id[pred_ceo]), collapse = ";"),
             lab_n = sum(ceo), pred_n = sum(pred_ceo)), by = .(run, set, org_id, year)]
  F[, right := lab == pred]
  F[, outcome := fcase(right & lab_n == 0, "right: no CEO", right, "right CEO", lab_n == 0, "CEO named, none labeled",
                       pred_n == 0, "CEO missed", pred_n > lab_n & mapply(function(l, p) all(strsplit(l, ";")[[1]] %in% strsplit(p, ";")[[1]]), lab, pred),
                       "extra CEO named", default = "wrong person")]
  summ <- function(s, f) cbind(s[, .(rows = .N, ceo_precision = 100 * sum(pred_ceo & ceo) / sum(pred_ceo),
                                     ceo_recall = 100 * sum(pred_ceo & ceo) / sum(ceo))],
                               f[, .(filings = .N, filing_ceo_right = 100 * mean(right))])
  tab <- rbindlist(lapply(c("ceo-sample", "ceo-holdout", "both"), function(st) rbindlist(lapply(names(runs), function(r) {
    s <- S[run == r & (st == "both" | set == st)]; f <- F[run == r & (st == "both" | set == st)]
    cbind(data.table(set = st, run = r), summ(s, f))
  }))))
  # paired organization bootstrap: new minus old, filing CEO right
  set.seed(58)
  w <- dcast(F, set + org_id + year ~ run, value.var = "right")
  boot <- rbindlist(lapply(c("ceo-sample", "ceo-holdout", "both"), function(st) {
    x <- w[st == "both" | set == st]; og <- unique(x$org_id)
    v  <- c("new, no ranker", "new", "new + SR", "new, swap")
    dz <- function(z) sapply(v, function(k) 100 * (mean(z[[k]]) - mean(z$old)))
    pt <- dz(x)
    bs <- t(replicate(2000, { o <- sample(og, replace = TRUE); dz(x[data.table(org_id = o), on = "org_id", allow.cartesian = TRUE]) }))
    data.table(set = st, comparison = paste(v, "- old"), diff_pts = round(pt, 1),
               ci_lo = round(apply(bs, 2, quantile, .025), 1), ci_hi = round(apply(bs, 2, quantile, .975), 1),
               fixed = sapply(v, function(k) sum(!x$old & x[[k]])), broken = sapply(v, function(k) sum(x$old & !x[[k]])))
  }))
  # staffed filings (F-044, as 40-round0-score.R): 3+ employees (Part I line
  # 5; on a 990-EZ, or when missing, the paid Part VII people) and at least
  # one Part VII person paid by the organization at 35+ hours a week
  p1f <- file.path(OUT, "filing-part1.csv")
  K <- rbindlist(lapply(c("ceo-sample", "ceo-holdout"), function(s) fread(file.path(REPO, s, "row-key.csv"), colClasses = "character")[, set := s]))
  if (!file.exists(p1f)) {
    p1 <- rbindlist(lapply(sort(unique(K$year)), function(y) {
      d <- open_dataset(sprintf("nccs-efile/public/efile_v3_1/F9-P01-T00-SUMMARY-%s.parquet", y), filesystem = s3fs())
      as.data.table(collect(filter(select(d, OBJECTID, F9_01_ACT_GVRN_EMPL_TOT), OBJECTID %in% !!unique(K$OBJECTID))))
    }), fill = TRUE)[!duplicated(OBJECTID)]
    fwrite(p1[, .(OBJECTID, employees = suppressWarnings(as.numeric(F9_01_ACT_GVRN_EMPL_TOT)))], p1f)
  }
  p1 <- fread(p1f, colClasses = c(OBJECTID = "character"))
  stf <- K[, .(pay = max(as.numeric(pay), na.rm = TRUE), hrs = max(as.numeric(hrs), na.rm = TRUE), ez = form[1] %in% c("990EZ", "990-EZ")),
           by = .(set, org_id, year, OBJECTID, pk = toupper(gsub("\\s+", " ", trimws(person))))][
    , .(paid_p7 = sum(pay > 0), fulltime = any(pay > 0 & hrs >= 35), ez = ez[1]), by = .(set, org_id, year, OBJECTID)]
  stf[p1, on = "OBJECTID", employees := i.employees]
  stf[, staffed := fifelse(ez | is.na(employees), as.numeric(paid_p7), employees) >= 3 & fulltime]
  F[stf, on = c("set", "org_id", "year"), staffed := i.staffed]
  w[stf, on = c("set", "org_id", "year"), staffed := i.staffed]
  staffed <- rbindlist(lapply(c(TRUE, FALSE), function(sf) {
    x <- w[staffed == sf]; og <- unique(x$org_id); v <- names(runs)
    dz <- function(z) sapply(v[-1], function(k) 100 * (mean(z[[k]]) - mean(z$old)))
    bs <- t(replicate(2000, { o <- sample(og, replace = TRUE); dz(x[data.table(org_id = o), on = "org_id", allow.cartesian = TRUE]) }))
    data.table(staffed = sf, filings = nrow(x), orgs = length(og), run = v,
               right = round(sapply(v, function(k) 100 * mean(x[[k]])), 1),
               diff_vs_old = c(NA, round(dz(x), 1)), ci_lo = c(NA, round(apply(bs, 2, quantile, .025), 1)),
               ci_hi = c(NA, round(apply(bs, 2, quantile, .975), 1)))
  }))
  cat("\n== staffed filings (3+ employees and a full-time paid person) vs the rest ==\n"); print(staffed)
  fwrite(staffed, file.path(RES, paste0("vintage-ceo-staffed", LBL, ".csv")))
  oc <- dcast(F[, .N, by = .(set, run, outcome)], set + outcome ~ run, value.var = "N", fill = 0)
  cat("\n== CEO labels against the hand labels (rows matched in every run) ==\n"); print(tab[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 1) else v)])
  cat("\n== filing CEO right: change from the S3 panel (paired org bootstrap, 2,000 draws) ==\n"); print(boot)
  cat("\n== filing outcomes ==\n"); print(oc)
  # random organizations: how much did the CEO change?
  rid <- orgs[set == "random", EIN2]
  fc <- function(d) d[ein %in% rid & role.primary == TRUE, .(ceos = paste(sort(unique(TABLE_ID[role.final %in% "CEO"])), collapse = ";"),   # by row: person.id is not stable across versions
                                                           n = uniqueN(TABLE_ID[role.final %in% "CEO"])), by = .(object.id, taxyr)]
  a <- fc(runs$old); b <- fc(runs$new); b2 <- fc(runs$`new + SR`)
  m <- merge(merge(a, b, by = c("object.id", "taxyr"), suffixes = c(".old", ".new")), b2[, .(object.id, ceos.sr = ceos, n.sr = n)], by = "object.id")
  conf <- runs$new[ein %in% rid, .(band = org.ceo.confidence[1]), by = object.id]
  m[conf, on = "object.id", band := i.band]
  pop <- m[, .(filings = .N, ceo_named_old = 100 * mean(n.old > 0), ceo_named_new = 100 * mean(n.new > 0),
               multi_ceo_old = 100 * mean(n.old > 1), multi_ceo_new = 100 * mean(n.new > 1),
               same_ceo_new = 100 * mean(ceos.old == ceos.new), same_ceo_new_sr = 100 * mean(ceos.old == ceos.sr))]
  byband <- m[, .(filings = .N, share = 100 * .N / nrow(m), same_ceo = 100 * mean(ceos.old == ceos.new)), by = band][order(band)]
  cat("\n== 1,000 random organizations, all years: S3 panel vs now ==\n"); print(pop[, lapply(.SD, round, 1)]); print(byband[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 1) else v)])
  fwrite(tab, file.path(RES, paste0("vintage-ceo-labels", LBL, ".csv"))); fwrite(boot, file.path(RES, paste0("vintage-ceo-diff", LBL, ".csv")))
  fwrite(oc, file.path(RES, paste0("vintage-ceo-outcomes", LBL, ".csv"))); fwrite(rbind(cbind(band = "ALL", pop[, .(filings, same_ceo = same_ceo_new)]), byband[, .(band, filings, same_ceo)], fill = TRUE),
                                                                 file.path(RES, "vintage-ceo-random.csv"))
  fwrite(F, file.path(OUT, paste0("filings-scored", LBL, ".csv"))); fwrite(m, file.path(OUT, "random-filings.csv"))
}
