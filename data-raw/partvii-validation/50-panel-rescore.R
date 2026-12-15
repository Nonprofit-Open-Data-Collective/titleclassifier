# 50-panel-rescore.R: re-run the current step 09 on a labeling round, and
# score the CEOs an organization had over its whole timeline (F-052)
#
#   LAB_ROUND=0 Rscript data-raw/partvii-validation/50-panel-rescore.R run
#   LAB_ROUND=0 Rscript data-raw/partvii-validation/50-panel-rescore.R distinct [holdout]
#   PEOPLE_FILE=<PARTVII>/round0/people-current.parquet LAB_ROUND=0 \
#     Rscript data-raw/partvii-validation/40-round0-score.R holdout      # the per-filing score
#
# run: classify the round's filings with the working-tree package. The
#   network inputs are the ones the lab can supply: network.x from Schedule R
#   ties in the same tax year (schedr/SR-P02-*), and network.role from the
#   networked990 pilot (n990-pilot/filing-network.csv, 2022-23 only). Writes
#   <PARTVII>/round<N>/people-current.parquet (one row per Part VII line).
#
# distinct: the per-organization CEO score. Every person labeled CEO in any
#   year of an organization's timeline is one "true CEO"; every person step 09
#   names CEO in any year is one "named CEO". People are matched across years
#   by synthid's EMP_ID. Years are ignored: the score asks whether the real
#   chief executives were found, not when.
#     recall    = true CEOs named / true CEOs      (the share of real CEOs found)
#     precision = true CEOs named / named CEOs     (the share of named CEOs that are real)
#   Reported pooled over CEOs, and as the mean over organizations; with an
#   organization-cluster bootstrap. Without "holdout", the development
#   organizations only; with it, the holdout organizations only.
#
# breakdown: each true CEO's years as CEO, by tenure and by status.
#   tenure: the years a person is labeled CEO in the panel (1, 2-3, 4-6, 7-10, 11+).
#   status, per CEO-year: interim (ceo_note interim, or INTERIM / ACTING in the
#   title), outgoing (ceo_note outgoing), co (ceo_note co), founder (FOUNDER in
#   the title), incoming (the person's first CEO year when an earlier panel year
#   had another CEO), regular (any other year). A year can carry several.
#   found = the person is named CEO in at least one year; year recall = the
#   share of their CEO years in which step 09 names them.

suppressMessages({ library(data.table); library(arrow) })
source("data-raw/partvii-validation/lab-eval-helpers.R")
PV    <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
ROUND <- as.integer(Sys.getenv("LAB_ROUND", "0"))
LAB   <- file.path(PV, "lab-panel"); KEYD <- file.path(PV, sprintf("round%d", ROUND))
RES   <- "data-raw/partvii-validation/panel-results"
args  <- commandArgs(trailingOnly = TRUE)
STAGE <- args[1]
HOLD  <- "holdout" %in% args
OUTP  <- Sys.getenv("PEOPLE_FILE", file.path(KEYD, "people-current.parquet"))

if (identical(STAGE, "run")) {
  suppressMessages(devtools::load_all(quiet = TRUE))
  rk  <- fread(file.path(KEYD, "row-key.csv"))
  cls <- as.data.table(dplyr::collect(dplyr::filter(open_dataset(file.path(LAB, "classified.parquet")), OBJECTID %in% unique(rk$OBJECTID))))
  old <- grep("^(role\\.|org\\.leadership|org\\.ceo\\.|org\\.volunteer|org\\.leader\\.|org\\.board\\.|org\\.network\\.|diag\\.)", names(cls), value = TRUE)
  cls[, (old) := NULL]
  sr <- rbindlist(lapply(list.files(file.path(PV, "schedr"), "^SR-P02.*parquet$", full.names = TRUE), function(f)
    as.data.table(read_parquet(f, col_select = c("ORG_EIN", "TAX_YEAR", "SR_02_RLTD_ORG_EIN")))))
  sr[, `:=`(taxyr = as.integer(TAX_YEAR), rel = gsub("\\D", "", SR_02_RLTD_ORG_EIN))]
  ties <- unique(rbind(sr[, .(e9 = ORG_EIN, taxyr)], sr[, .(e9 = rel, taxyr)]))[, tie := 1]
  fk <- unique(rk[, .(OBJECTID, e9 = gsub("\\D", "", ein), taxyr)])[ties, on = c("e9", "taxyr"), tie := i.tie]
  cls[fk, on = "OBJECTID", network.x := fifelse(is.na(i.tie), 0, 1)]
  nf <- file.path(PV, "n990-pilot", "filing-network.csv")
  if (file.exists(nf)) cls[fread(nf), on = "OBJECTID", network.role := i.net_role]
  r <- as.data.table(resolve_roles(as.data.frame(cls)))
  # RERANK=1: the panel steps as a user would run them: continuity, then the
  # CEO ranker on the low band (F-060). RERANK=swap or RERANK=replace picks
  # the ranker's mode (F-062); RERANK=1 uses the package default (swap).
  if (nzchar(Sys.getenv("RERANK"))) {
    emp <- as.data.table(read_parquet(file.path(LAB, "people.parquet"), col_select = c("OBJECTID", "TABLE_ID", "EMP_ID")))
    r[emp, on = c("OBJECTID", "TABLE_ID"), EMP_ID := i.EMP_ID]; r[is.na(EMP_ID), EMP_ID := person.id]
    r <- as.data.table(ceo_rerank(ceo_panel_continuity(as.data.frame(r), person = "EMP_ID"), person = "EMP_ID",
                                    mode = if (Sys.getenv("RERANK") %in% c("swap", "replace")) Sys.getenv("RERANK") else "swap"))
    cat("re-ranked filings:", r[grepl("re-ranked", org.ceo.review), uniqueN(OBJECTID)], "\n")
  }
  out <- r[, .(role.final = role.final[1], role.board = role.board[1], role.ceo = role.ceo[1],
               org.ceo.confidence = org.ceo.confidence[1]), by = .(OBJECTID, TABLE_ID)]
  write_parquet(out, OUTP)
  cat(sprintf("round %d: %d filings, %d rows -> %s\n", ROUND, uniqueN(out$OBJECTID), nrow(out), OUTP))

} else if (identical(STAGE, "distinct")) {
  lab  <- fread(file.path(KEYD, Sys.getenv("LABELS_FILE", "consensus.csv")), select = c("row_id", "ceo"))
  lab[, ceo := ceo %in% c(TRUE, "TRUE", "Y")]
  rk   <- fread(file.path(KEYD, "row-key.csv"), select = c("row_id", "ein", "OBJECTID", "TABLE_ID"))
  orgs <- fread(file.path(LAB, sprintf("label-round%d-orgs.csv", ROUND)), select = c("ein", "holdout", "p_label"))
  emp  <- as.data.table(read_parquet(file.path(LAB, "people.parquet"), col_select = c("OBJECTID", "TABLE_ID", "EMP_ID")))
  base <- as.data.table(read_parquet(file.path(LAB, "people.parquet"), col_select = c("OBJECTID", "TABLE_ID", "role.final")))
  runs <- list(`model 0` = base)
  if (file.exists(OUTP)) runs[["step 09 now"]] <- as.data.table(read_parquet(OUTP, col_select = c("OBJECTID", "TABLE_ID", "role.final")))
  x <- lab[rk, on = "row_id"][orgs, on = "ein", nomatch = 0][holdout == HOLD]
  x[emp, on = c("OBJECTID", "TABLE_ID"), EMP_ID := i.EMP_ID]
  stopifnot(!anyNA(x$EMP_ID))
  score_run <- function(pred, name) {
    y <- copy(x)[pred, on = c("OBJECTID", "TABLE_ID"), named := i.role.final %in% "CEO"]
    y[is.na(named), named := FALSE]
    po <- y[, .(true = any(ceo), named = any(named)), by = .(ein, EMP_ID)]
    org <- po[, .(n_true = sum(true), n_named = sum(named), hit = sum(true & named)), by = ein]
    org[orgs, on = "ein", w := 1 / i.p_label]
    s <- function(o) o[, .(true_ceos = sum(n_true), named_ceos = sum(n_named), found = sum(hit),
                           recall = 100 * sum(hit) / sum(n_true), precision = 100 * sum(hit) / sum(n_named),
                           org_recall = 100 * mean(hit[n_true > 0] / n_true[n_true > 0]),
                           org_precision = 100 * mean(hit[n_named > 0] / n_named[n_named > 0]),
                           all_found = 100 * mean(hit[n_true > 0] == n_true[n_true > 0]),
                           exact = 100 * mean(hit == n_true & hit == n_named))]
    pt <- s(org)
    set.seed(52)
    bs <- rbindlist(lapply(1:1000, function(i) s(org[sample(.N, replace = TRUE)])))
    ci <- function(v) paste0(sprintf("%.1f", quantile(bs[[v]], .025, na.rm = TRUE)), "-", sprintf("%.1f", quantile(bs[[v]], .975, na.rm = TRUE)))
    cbind(data.table(run = name, set = if (HOLD) "holdout" else "development", orgs = nrow(org)),
          pt[, lapply(.SD, function(v) round(v, 1))],
          data.table(recall_ci = ci("recall"), precision_ci = ci("precision")))
  }
  res <- rbindlist(lapply(names(runs), function(k) score_run(runs[[k]], k)))
  cat(sprintf("\n== distinct CEOs per organization, round %d, %s ==\n", ROUND, if (HOLD) "holdout" else "development"))
  print(res)
  f <- file.path(RES, sprintf("eval-distinct-ceo-round%d%s.csv", ROUND, if (HOLD) "-holdout" else ""))
  fwrite(res, f); cat("wrote", f, "\n")
} else if (identical(STAGE, "breakdown")) {
  lab  <- fread(file.path(KEYD, Sys.getenv("LABELS_FILE", "consensus.csv")), select = c("row_id", "ceo", "ceo_note"), colClasses = list(character = "ceo_note"))
  lab[, ceo := ceo %in% c(TRUE, "TRUE", "Y")]
  rk   <- fread(file.path(KEYD, "row-key.csv"), select = c("row_id", "ein", "taxyr", "OBJECTID", "TABLE_ID", "title_raw"))
  orgs <- fread(file.path(LAB, sprintf("label-round%d-orgs.csv", ROUND)), select = c("ein", "holdout"))
  emp  <- as.data.table(read_parquet(file.path(LAB, "people.parquet"), col_select = c("OBJECTID", "TABLE_ID", "EMP_ID")))
  base <- as.data.table(read_parquet(file.path(LAB, "people.parquet"), col_select = c("OBJECTID", "TABLE_ID", "role.final")))
  runs <- list(`model 0` = base)
  if (file.exists(OUTP)) runs[["step 09 now"]] <- as.data.table(read_parquet(OUTP, col_select = c("OBJECTID", "TABLE_ID", "role.final")))
  x <- lab[rk, on = "row_id"][orgs, on = "ein", nomatch = 0][holdout == HOLD]
  x[emp, on = c("OBJECTID", "TABLE_ID"), EMP_ID := i.EMP_ID]
  x[is.na(ceo_note), ceo_note := ""]
  # one row per person-year
  py <- x[, .(ceo = any(ceo), note = paste(unique(ceo_note[ceo & nzchar(ceo_note)]), collapse = ";"),
              title = paste(unique(toupper(title_raw)), collapse = " | "), rows = list(paste(OBJECTID, TABLE_ID))),
          by = .(ein, EMP_ID, taxyr)]
  py <- py[ceo == TRUE]
  setorder(py, ein, taxyr)
  py[, tenure := .N, by = .(ein, EMP_ID)]
  first_ceo_year <- py[, .(first = min(taxyr)), by = .(ein, EMP_ID)]
  org_first <- py[, .(org_first = min(taxyr)), by = ein]
  py[first_ceo_year, on = c("ein", "EMP_ID"), first := i.first][org_first, on = "ein", org_first := i.org_first]
  py[, `:=`(interim = grepl("interim", note) | grepl("\\bINTERIM\\b|\\bACTING\\b", title),
            outgoing = grepl("outgoing", note), co = grepl("\\bco\\b", note),
            founder = grepl("FOUNDER", title), incoming = taxyr == first & first > org_first)]
  py[, regular := !(interim | outgoing | co | founder | incoming)]
  py[, tenure_bin := cut(tenure, c(0, 1, 3, 6, 10, Inf), labels = c("1 year", "2-3 years", "4-6 years", "7-10 years", "11+ years"))]
  out <- rbindlist(lapply(names(runs), function(k) {
    pr <- runs[[k]][role.final %in% "CEO", paste(OBJECTID, TABLE_ID)]
    y <- copy(py); y[, named := vapply(rows, function(v) any(v %in% pr), TRUE)]
    pers <- y[, .(tenure_bin = tenure_bin[1], years = .N, hit = sum(named)), by = .(ein, EMP_ID)]
    t1 <- pers[, .(group = as.character(tenure_bin), ceos = .N, ceo_years = sum(years), found = round(100 * mean(hit > 0), 1),
                   year_recall = round(100 * sum(hit) / sum(years), 1)), by = tenure_bin][order(tenure_bin)][, tenure_bin := NULL]
    t1[, by := "tenure"]
    st <- rbindlist(lapply(c("regular", "incoming", "outgoing", "interim", "co", "founder"), function(v) {
      z <- y[get(v) == TRUE]
      zp <- z[, .(hit = any(named)), by = .(ein, EMP_ID)]
      data.table(group = v, ceos = nrow(zp), ceo_years = nrow(z), found = round(100 * mean(zp$hit), 1),
                 year_recall = round(100 * mean(z$named), 1), by = "status (CEO-years)")
    }))
    tot <- data.table(group = "all", ceos = nrow(pers), ceo_years = sum(pers$years), found = round(100 * mean(pers$hit > 0), 1),
                      year_recall = round(100 * sum(pers$hit) / sum(pers$years), 1), by = "all")
    cbind(run = k, set = if (HOLD) "holdout" else "development", rbind(tot, t1, st))
  }))
  cat(sprintf("\n== true CEOs by tenure and status, round %d, %s ==\n", ROUND, if (HOLD) "holdout" else "development"))
  print(dcast(out, by + group ~ run, value.var = c("ceos", "ceo_years", "found", "year_recall"))[, c(1, 2, 3, 5, 7, 8, 9, 10)])
  f <- file.path(RES, sprintf("eval-ceo-tenure-status-round%d%s.csv", ROUND, if (HOLD) "-holdout" else ""))
  fwrite(out, f); cat("wrote", f, "\n")
} else stop("stage: run, distinct or breakdown")
