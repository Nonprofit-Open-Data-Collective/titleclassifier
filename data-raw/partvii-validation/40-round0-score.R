# 40-round0-score.R
# Model 0 (today's step 09) scored against the round-0 labels: 200 whole
# organization timelines drawn with known probabilities (36-label-round0.R),
# labeled by the tiered review (38, 39; FINDINGS.md F-042).
#
# Unlike the legacy label sets, round-0 is a probability sample of the panel,
# so every number is given twice: unweighted (the 200 timelines as drawn) and
# weighted by 1 / p_label (the population of the panel frame).
#
# Matching is exact: the round-0 row key carries OBJECTID + TABLE_ID, the
# Part VII line. Step 04 can split one line into several titles; a line is
# CEO / BOARD for the model if any of its split rows is.
# CEOs are compared as persons within a filing (normalized name), so a person
# listed twice in one filing is one CEO, not two.
#
# Development numbers use the folds only; the 40 holdout timelines are scored
# only when asked (`Rscript ... holdout`).
#
#   Rscript data-raw/partvii-validation/40-round0-score.R [holdout | holdout-only]

suppressMessages({ library(data.table); library(arrow) })
source("data-raw/partvii-validation/lab-eval-helpers.R")
PV  <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
ROUND <- as.integer(Sys.getenv("LAB_ROUND", "0"))   # the labeling round (0, 1, ...)
LAB <- file.path(PV, "lab-panel"); KEYD <- file.path(PV, sprintf("round%d", ROUND))
RES <- "data-raw/partvii-validation/panel-results"
use_holdout <- any(c("holdout", "holdout-only") %in% commandArgs(trailingOnly = TRUE))
only_holdout <- "holdout-only" %in% commandArgs(trailingOnly = TRUE)   # the holdout organizations alone

lab <- fread(file.path(KEYD, Sys.getenv("LABELS_FILE", "consensus.csv")), colClasses = list(character = c("board_role", "ceo_note")))
lab[, ceo := ceo %in% c(TRUE, "TRUE", "Y")]
orgs <- fread(file.path(LAB, sprintf("label-round%d-orgs.csv", ROUND)))
lab[orgs, on = "ein", `:=`(holdout = i.holdout, w = 1 / i.p_label)]
keep <- if (only_holdout) TRUE else if (use_holdout) c(FALSE, TRUE) else FALSE
lab <- lab[holdout %in% keep]
lab[, open := tier %in% c("3: open", "pending tier 2")]

# model 0, one row per Part VII line
pp <- as.data.table(read_parquet(Sys.getenv("PEOPLE_FILE", file.path(LAB, "people.parquet")),   # PEOPLE_FILE: score another run
        col_select = c("OBJECTID", "TABLE_ID", "role.final", "role.board", "role.ceo")))
pp <- pp[OBJECTID %in% lab$OBJECTID]
PRI <- c("CEO", "BOARD", "OFFICER", "MANAGER", "PROFESSIONAL", "STAFF")
pp[, r := fcoalesce(role.final, "STAFF")]
m0 <- pp[, .(role_p = PRI[min(match(r, PRI), na.rm = TRUE)], p_board = any(r == "BOARD"),
             board_p = fcoalesce(role.board[r == "BOARD"][1], ""), ceo_path = role.ceo[r == "CEO"][1]),
         by = .(OBJECTID, TABLE_ID)]
x <- merge(lab, m0, by = c("OBJECTID", "TABLE_ID"), all.x = TRUE)
cat(sprintf("round-0 rows %d (%d orgs, %d filings); matched to model 0: %.1f%%; rows still open: %d\n",
            nrow(x), uniqueN(x$ein), uniqueN(x$OBJECTID), 100 * mean(!is.na(x$role_p)), sum(x$open)))
x[is.na(role_p), `:=`(role_p = "STAFF", p_board = FALSE, board_p = "")]
x[, `:=`(pkey = lab_norm(person), p_ceo = role_p == "CEO")]

# 1. CEO per filing, as persons
fe <- x[, {
  L <- unique(pkey[ceo]); S <- unique(pkey[p_ceo])
  .(lab_has = length(L) > 0, s_has = length(S) > 0, hit = length(intersect(L, S)) > 0,
    s_wrong = length(setdiff(S, L)) > 0, n_lab = length(L), open = any(open & (ceo | p_ceo)), w = w[1])
}, by = .(ein, org_id, taxyr, OBJECTID)]
fe[, err := fcase(!lab_has & !s_has, "right: none", lab_has & hit & !s_wrong, "right",
                  lab_has & !hit & s_has, "swap", lab_has & !s_has, "miss",
                  lab_has & hit & s_wrong, "extra", !lab_has & s_has, "CEO in board-run")]
fe[, `:=`(ok = err %in% c("right", "right: none"), loss = LAB_SEVERITY[err])]
wm <- function(v, w) sum(v * w) / sum(w)
ceo_tab <- function(d, by = NULL) d[, {
  ci <- lab_boot(as.numeric(ok), ein)
  .(filings = .N, orgs = uniqueN(ein), ceo_right = round(100 * mean(ok), 1), ci_lo = round(100 * ci[1], 1), ci_hi = round(100 * ci[2], 1),
    ceo_right_w = round(100 * wm(ok, w), 1), swap = sum(err == "swap"), miss = sum(err == "miss"), extra = sum(err == "extra"),
    board_run = sum(err == "CEO in board-run"), loss_per_100 = round(100 * mean(loss), 1), loss_per_100_w = round(100 * wm(loss, w), 1)) }, by = by]
ceo_all <- ceo_tab(fe)
ceo_closed <- ceo_tab(fe[open == FALSE])

# the staffed threshold (F-044): a filing reports at least 3 employees and at
# least one full-time paid person. Below it, a volunteer-run organization may
# or may not have a CEO, and the data often cannot say which: those filings
# are still labeled, trained on and scored, but the performance figures are
# also given with them left out.
#   employees: Part I line 5 (F9_01_ACT_GVRN_EMPL_TOT); a 990-EZ reports none,
#              so it counts the paid Part VII people instead
#   full-time: a Part VII person paid by this organization and working 35+
#              hours a week (Part VII lists officers and the best paid, so a
#              full-time employee below them is not seen)
p1f <- file.path(KEYD, "filing-part1.csv")
if (!file.exists(p1f)) {
  fs <- S3FileSystem$create(anonymous = TRUE, region = "us-east-1")
  rk0 <- fread(file.path(KEYD, "row-key.csv"))
  p1 <- rbindlist(lapply(sort(unique(rk0$taxyr)), function(y) {
    d <- open_dataset(sprintf("nccs-efile/public/efile_v3_1/F9-P01-T00-SUMMARY-%d.parquet", y), filesystem = fs)
    as.data.table(dplyr::collect(dplyr::filter(dplyr::select(d, OBJECTID, F9_01_ACT_GVRN_EMPL_TOT),
                                               OBJECTID %in% !!unique(rk0$OBJECTID))))
  }), fill = TRUE)[!duplicated(OBJECTID)]
  fwrite(p1[, .(OBJECTID, employees = suppressWarnings(as.numeric(F9_01_ACT_GVRN_EMPL_TOT)))], p1f)
}
p1 <- fread(p1f)
rk <- fread(file.path(KEYD, "row-key.csv"))[OBJECTID %in% fe$OBJECTID]
rk[, pkey := lab_norm(person)]
st <- rk[, .(pay = max(pay), hrs = max(hrs), ez = toupper(formtype[1]) %in% c("990EZ", "990-EZ")), by = .(OBJECTID, pkey)][
  , .(paid_p7 = sum(pay > 0), fulltime = any(pay > 0 & hrs >= 35), ez = ez[1]), by = OBJECTID]
st[p1, on = "OBJECTID", employees := i.employees]
st[, emp_n := fifelse(ez | is.na(employees), as.numeric(paid_p7), employees)]
st[, staffed := emp_n >= 3 & fulltime]
fe[st, on = "OBJECTID", `:=`(staffed = i.staffed, employees = i.emp_n)]
fe[is.na(staffed), staffed := FALSE]
ceo_staffed <- ceo_tab(fe[staffed == TRUE])
ceo_unstaffed <- ceo_tab(fe[staffed == FALSE])

# 2. by CEO regime of the labeled timeline
reg <- fe[order(taxyr), {
  k <- pmin(n_lab, 2); mode <- as.integer(names(which.max(table(k))))
  .(regime = fcase(all(k == 0), "zero", k[1] == 0 & k[.N] >= 1, "zero -> one", k[1] >= 1 & k[.N] == 0, "one -> zero",
                   mode >= 2, "multiple", default = "one")) }, by = ein]
fe[reg, on = "ein", regime := i.regime]
ceo_reg <- ceo_tab(fe, "regime")[order(-filings)]
ceo_reg_st <- ceo_tab(fe[staffed == TRUE], "regime")[order(-filings)]

# 3. confidence by step 09 path (precision of a named CEO, as persons)
cp <- x[p_ceo == TRUE, .(correct = any(ceo), w = w[1]), by = .(OBJECTID, pkey, ceo_path = fcoalesce(ceo_path, "?"))]
cp[fe, on = "OBJECTID", staffed := i.staffed]
conf_tab <- function(cp) {
  conf <- cp[, .(named = .N, correct = sum(correct), precision_w = round(100 * wm(correct, w), 1)), by = ceo_path]
  conf[, `:=`(precision = round(100 * correct / named, 1), lo95 = round(100 * lab_wilson_lo(correct, named), 1))]
  conf[, auto_accept_99 := fifelse(lo95 >= 99, "yes", fifelse(precision >= 99, "not yet proven", "no"))]
  setcolorder(conf, c("ceo_path", "named", "correct", "precision", "lo95", "precision_w", "auto_accept_99")); setorder(conf, -named)
  conf
}
conf <- conf_tab(cp)
conf_st <- conf_tab(cp[staffed == TRUE])

# 4. board seats (BOARD or DUAL) and board role, row level
x[, lab_board := role %in% c("BOARD", "DUAL")]
board <- x[, .(rows = .N, seats = sum(lab_board),
               recall = round(100 * sum(lab_board & p_board) / sum(lab_board), 1),
               precision = round(100 * sum(lab_board & p_board) / sum(p_board), 1),
               recall_w = round(100 * sum((lab_board & p_board) * w) / sum(lab_board * w), 1),
               precision_w = round(100 * sum((lab_board & p_board) * w) / sum(p_board * w), 1))]
brole <- x[lab_board & p_board & nzchar(board_role), .(rows = .N, agree = round(100 * mean(toupper(board_p) == board_role), 1))]

# 5. role agreement and confusion (rows = label, cols = model)
rr <- x[role %in% PRI, .(rows = .N, agree = round(100 * mean(role == role_p), 1), agree_w = round(100 * wm(role == role_p, w), 1)), by = .(tier = substr(tier, 1, 1))]
confusion <- dcast(x[role %in% c(PRI, "DUAL", "UNSURE")], role ~ role_p, fun.aggregate = length)

cat("\n== model 0 (step 09) on round-0, ", if (only_holdout) "holdout only" else if (use_holdout) "folds + holdout" else "folds only", " ==\n", sep = "")
cat("\nCEO task per filing (persons; CI = org-cluster bootstrap; _w = weighted to the panel frame):\n"); print(ceo_all)
cat("\nsame, filings with no open CEO question:\n"); print(ceo_closed)
cat("\nby the labeled timeline's CEO regime:\n"); print(ceo_reg)
cat("\nconfidence by step 09 path (auto-accept needs the Wilson lower bound >= 99%):\n"); print(conf)
cat(sprintf("\n== staffed filings only (3+ employees and a full-time paid person): %d of %d filings, %d orgs ==\n",
            fe[staffed == TRUE, .N], nrow(fe), fe[staffed == TRUE, uniqueN(ein)]))
cat("CEO task, staffed:\n"); print(ceo_staffed)
cat("CEO task, below the threshold (reported apart):\n"); print(ceo_unstaffed)
cat("by regime, staffed:\n"); print(ceo_reg_st)
cat("confidence by path, staffed:\n"); print(conf_st)
cat("\nboard seats:\n"); print(board); cat("board role where both say board:\n"); print(brole)
cat("\nrole agreement by label tier (1 = labelers agreed, 2 = adjudicated, 3 = human, 4 = relabeled by policy):\n"); print(rr)
cat("\nconfusion (rows = label, cols = model):\n"); print(confusion)
cat("\nerror filings (first 25):\n")
print(head(fe[ok == FALSE][order(-loss), .(org_id, taxyr, err, regime)], 25))

tag <- paste0(if (only_holdout) "-holdout-only" else if (use_holdout) "-with-holdout" else "",
              if (nzchar(Sys.getenv("PEOPLE_FILE"))) paste0("-", sub("\\.parquet$", "", basename(Sys.getenv("PEOPLE_FILE")))) else "",
              if (nzchar(Sys.getenv("LABELS_FILE"))) paste0("-", sub("\\.csv$", "", basename(Sys.getenv("LABELS_FILE")))) else "")
fwrite(rbind(ceo_all[, subset := "all"], ceo_closed[, subset := "no open question"], ceo_reg[, subset := paste("regime:", regime)][, regime := NULL],
             ceo_staffed[, subset := "staffed"], ceo_unstaffed[, subset := "below staffed threshold"],
             ceo_reg_st[, subset := paste("staffed, regime:", regime)][, regime := NULL]),
       file.path(RES, sprintf("eval-model0-round%d-ceo%s.csv", ROUND, tag)))
fwrite(rbind(conf[, scope := "all"], conf_st[, scope := "staffed"]), file.path(RES, sprintf("eval-model0-round%d-confidence%s.csv", ROUND, tag)))
fwrite(cbind(board, brole_rows = brole$rows, brole_agree = brole$agree), file.path(RES, sprintf("eval-model0-round%d-board%s.csv", ROUND, tag)))
fwrite(confusion, file.path(RES, sprintf("eval-model0-round%d-confusion%s.csv", ROUND, tag)))
fwrite(fe[ok == FALSE], file.path(KEYD, sprintf("model0-errors%s.csv", tag)))
