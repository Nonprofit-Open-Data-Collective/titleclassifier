# 53-lab-low-band.R: the refinement lab on step 09's CEO picks (F-058)
#
#   NET_OUT=<PARTVII>/net-features-v2 LABELS_FILE=consensus-network.csv \
#     Rscript data-raw/partvii-validation/51-network-features.R resolve build
#   Rscript data-raw/partvii-validation/53-lab-low-band.R foundation
#   Rscript data-raw/partvii-validation/53-lab-low-band.R baseline
#
# The problem (REFINEMENT-LAB-FRAMEWORK.md section 1): a filing (group), the
# people listed in its Part VII (items), a CEO label on each person; pick zero,
# one or (rarely) two. Severity: swap 5, miss 3, extra 1, a CEO named in a
# board-run filing 0.1.
#
# foundation: one row per person per filing (rounds 0 and 1, development
#   organizations; the holdout is never read), with
#   - person features: pay (own, related), hours (own, related), boxes, title
#     families, step 09's own position;
#   - field features: the person against the rest of the roster (pay and
#     hours ranks, gaps to the next person, how many hold a CEO-type title);
#   - filing features: form, staffed, Schedule R position, shared pay and people
#     (51-network-features.R), networked990 role (2022-23);
#   - panel features: the same person (synthid EMP_ID) named CEO by step 09
#     in other years of the organization, and how long they have been listed;
#   - step 09's echo: its pick, path, band and reason, after the cross-year
#     continuity step (ceo_panel_continuity());
#   - the label (network labels, F-056/F-057) and a 5-fold split by organization.
#   Writes <PARTVII>/lab-lowband/{cand.rds, filings.rds}.
# lab_decide() / lab_score(): the one evaluator every paradigm uses.
# baseline: step 09 replayed on the same frame, by band (RESULTS.csv row 1).

suppressMessages({ library(data.table); library(arrow) })
options(width = 200)
args <- commandArgs(trailingOnly = TRUE)
PV  <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
NF  <- Sys.getenv("NET_OUT", file.path(PV, "net-features-v2"))
LAB <- file.path(PV, "lab-lowband"); dir.create(LAB, showWarnings = FALSE)
num <- function(x) { x <- suppressWarnings(as.numeric(x)); x[is.na(x)] <- 0; x }
SEV <- c(swap = 5, miss = 3, extra = 1, board_run = 0.1, right = 0, right_none = 0)

# ---- the evaluator ----------------------------------------------------------
# cand: one row per (OBJECTID, person.id) with l (label) and a score column p.
# A filing names its top person when p >= t1, and also the second when
# p >= t2 (co-CEOs); no one otherwise.
lab_decide <- function(cand, p = "p", t1 = 0.5, t2 = 0.9) {
  d <- cand[, .(OBJECTID, person.id, l, s = get(p))]
  d[, r := frank(-s, ties.method = "first"), by = OBJECTID]
  d[, pick := (r == 1 & s >= t1) | (r == 2 & s >= t2)]
  d
}
lab_err <- function(d) d[, .(lab_has = any(l), s_has = any(pick), hit = any(l & pick), wrong = any(pick & !l)), by = OBJECTID][
  , err := fcase(!lab_has & !s_has, "right_none", lab_has & hit & !wrong, "right", lab_has & !hit & s_has, "swap",
                 lab_has & !s_has, "miss", lab_has & hit & wrong, "extra", !lab_has & s_has, "board_run")][]
lab_score <- function(e, by = NULL) e[, .(filings = .N, right = round(100 * mean(err %in% c("right", "right_none")), 1),
  swap = sum(err == "swap"), miss = sum(err == "miss"), extra = sum(err == "extra"), board_run = sum(err == "board_run"),
  loss_per_100 = round(100 * mean(SEV[err]), 1)), by = by]

if ("foundation" %in% args) {
  p <- readRDS(file.path(NF, "people.rds")); f <- readRDS(file.path(NF, "filings.rds"))
  r <- rbindlist(lapply(0:1, function(R) readRDS(file.path(NF, sprintf("resolved-round%d.rds", R)))), fill = TRUE)[!is.na(org_id)]
  suppressMessages(devtools::load_all(quiet = TRUE))
  # the continuity step, as the package runs it, on the whole panel
  emp <- as.data.table(read_parquet(file.path(PV, "lab-panel/people.parquet"), col_select = c("OBJECTID", "TABLE_ID", "EMP_ID")))
  r[emp, on = c("OBJECTID", "TABLE_ID"), EMP_ID := i.EMP_ID]
  r[is.na(EMP_ID), EMP_ID := person.id]
  rc <- as.data.table(ceo_panel_continuity(as.data.frame(r), person = "EMP_ID"))
  band2 <- unique(rc[, .(OBJECTID, band2 = org.ceo.confidence, why2 = org.ceo.review)])
  pe <- unique(r[, .(OBJECTID, person.id, EMP_ID)])[, .SD[1], by = .(OBJECTID, person.id)]
  p[pe, on = c("OBJECTID", "person.id"), EMP_ID := i.EMP_ID]
  p[band2, on = "OBJECTID", `:=`(band2 = i.band2, why2 = i.why2)]
  # step 09 internals (diagnostics = TRUE), one per person
  dg <- grep("^diag\\.", names(r), value = TRUE)
  di <- r[, lapply(.SD, function(v) if (is.logical(v)) any(v, na.rm = TRUE) else v[1]), by = .(OBJECTID, person.id), .SDcols = dg]
  p <- merge(p, di, by = c("OBJECTID", "person.id"), all.x = TRUE)

  # title families (the person's titles, all rows)
  t <- toupper(p$title); t0 <- gsub("VICE[- ]?PRESIDENT|\\bVP\\b|\\bSVP\\b|\\bEVP\\b|VICE[- ]?CHAIR", " ", t)
  p[, `:=`(
    t_ceo = grepl("\\bCEO\\b|CHIEF EXECUTIVE", t0), t_pres = grepl("\\bPRES(IDENT)?\\b", t0),
    t_ed = grepl("EXECUTIVE DIRECTOR|\\bEXEC(\\.)? DIR", t0), t_admin = grepl("ADMINISTRATOR|SUPERINTENDENT|HEAD OF SCHOOL|PRINCIPAL", t0),
    t_gm = grepl("GENERAL MANAGER|MANAGING DIRECTOR", t0), t_chair = grepl("CHAIR", t0), t_vice = grepl("VICE|\\bVP\\b|\\bSVP\\b|\\bEVP\\b", t),
    t_cfo = grepl("\\bCFO\\b|FINANC|TREASURER|CONTROLLER", t), t_coo = grepl("\\bCOO\\b|OPERATING|OPERATIONS", t),
    t_sec = grepl("SECRETARY", t), t_dir = grepl("\\bDIRECTOR\\b|TRUSTEE|BOARD MEMBER", t),
    t_former = grepl("FORMER|PAST|RETIRED|EMERIT", t), t_interim = grepl("INTERIM|ACTING", t),
    t_date = grepl("\\d{1,2}/\\d{2,4}|THRU|THROUGH|UNTIL|BEGAN|EFFECTIVE|START|\\bAS OF\\b|SINCE", t),
    t_qual = grepl("(PRESIDENT|CEO|DIRECTOR)[ ,-]+(OF|FOR|-|,)\\s*[A-Z]", t0) | grepl("MARKET|REGION|DIVISION|CAMPUS|HOSPITAL", t),
    t_founder = grepl("FOUNDER", t), t_n = lengths(strsplit(title, " | ", fixed = TRUE)))]
  p[, t_head := t_ceo | t_pres | t_ed | t_admin | t_gm]
  # field: the person against the roster
  p[, `:=`(tot = own + rel, hrs_rank = frank(-hrs, ties.method = "min"), n_head = sum(t_head), n_ceo_t = sum(t_ceo),
           own_max = max(own), rel_max = max(rel), hrs_max = max(hrs), n_ft = sum(hrs >= 35)), by = OBJECTID]
  p[, `:=`(own_pct = fifelse(own_max > 0, own / own_max, 0), rel_pct = fifelse(rel_max > 0, rel / rel_max, 0),
           hrs_pct = fifelse(hrs_max > 0, hrs / hrs_max, 0))]
  p[, `:=`(own_gap = own - max(c(0, own[-which.max(own)])),
           head_own_rank = { v <- fifelse(t_head, own, -1); frank(-v, ties.method = "min") }), by = OBJECTID]
  # panel: the same person in other years of the organization
  p[, yr := as.integer(taxyr)]
  pan <- p[!is.na(EMP_ID), .(OBJECTID, org_id, EMP_ID, yr, s9 = ceo, band = band2)]
  nb <- function(k) { x <- copy(pan)[, yr := yr + k]; x[, .(org_id, EMP_ID, yr, s9, band)] }
  for (k in c(-1, 1)) {
    x <- nb(k); nmv <- if (k < 0) "next" else "prev"
    p[x, on = c("org_id", "EMP_ID", "yr"), (paste0("ceo09_", nmv)) := i.s9 & i.band %in% c("high", "medium")]
    p[x, on = c("org_id", "EMP_ID", "yr"), (paste0("listed_", nmv)) := TRUE]
  }
  for (v in c("ceo09_prev", "ceo09_next", "listed_prev", "listed_next")) p[is.na(get(v)), (v) := FALSE]
  ten <- pan[, .(first = min(yr), n_years = uniqueN(yr), n_ceo09 = sum(s9 & band %in% c("high", "medium"))), by = .(org_id, EMP_ID)]
  p[ten, on = c("org_id", "EMP_ID"), `:=`(tenure = yr - i.first, n_years = i.n_years, n_ceo09_hm = i.n_ceo09 - (ceo & band2 %in% c("high", "medium")))]
  # filing features
  fcols <- c("OBJECTID", "n_people", "n_paid", "n_board", "rel_pay_share", "rel_pay_share_staff", "n_shared_staff", "n_shared_board",
             "share_shared_board", "top_paid_by_rel", "n_rel_only", "sr_n_related", "sr_n_controlled", "sr_position", "net_role")
  p <- merge(p, f[, ..fcols], by = "OBJECTID", all.x = TRUE)
  p[, `:=`(form_ez = formtype %in% c("990EZ", "990-EZ"), staffed = n_paid >= 3 & n_ft >= 1, s9_pick = ceo,
           y = as.integer(l))]
  # 5 folds by organization
  set.seed(2026); orgs <- unique(p$org_id); fo <- data.table(org_id = orgs, fold = sample(rep(1:5, length.out = length(orgs))))
  p[fo, on = "org_id", fold := i.fold]
  saveRDS(p, file.path(LAB, "cand.rds"))
  fl <- p[, .(org_id = org_id[1], round = round[1], taxyr = taxyr[1], band = band2[1], why = why2[1], band09 = band[1], lead = lead[1],
              fold = fold[1], n_lab = sum(l), sr_position = sr_position[1], staffed = staffed[1], form_ez = form_ez[1]), by = OBJECTID]
  saveRDS(fl, file.path(LAB, "filings.rds"))
  cat("candidates", nrow(p), "filings", nrow(fl), "orgs", uniqueN(p$org_id), "features", ncol(p), "\n")
  print(fl[, .N, by = .(round, band)][order(round, band)])
}

if ("baseline" %in% args) {
  p <- readRDS(file.path(LAB, "cand.rds")); fl <- readRDS(file.path(LAB, "filings.rds"))
  p[, p9 := as.numeric(s9_pick)]
  d <- lab_decide(p, "p9", t1 = 0.5, t2 = 0.5)
  e <- lab_err(d)[fl, on = "OBJECTID"]
  cat("step 09 (with continuity bands), rounds 0 and 1, development:\n")
  print(lab_score(e)); print(lab_score(e, "band")[order(band)]); print(lab_score(e, c("round", "band"))[order(round, band)])
  w <- e[, .(n = .N, right = sum(err %in% c("right", "right_none")))][, lo := round(100 * (function(x, n, z = 1.96)
         (x / n + z^2 / (2 * n) - z * sqrt(x / n * (1 - x / n) / n + z^2 / (4 * n^2))) / (1 + z^2 / n))(right, n), 1)]
  res <- lab_score(e, "band")[, model := "step 09 baseline"]
  fwrite(res, file.path(LAB, "RESULTS.csv"))
  saveRDS(e, file.path(LAB, "baseline-err.rds"))
  cat("low-band errors by reason:\n"); print(e[band == "low" & !err %in% c("right", "right_none"), .N, by = .(why = substr(why, 1, 70), err)][order(-N)][1:25])
}
