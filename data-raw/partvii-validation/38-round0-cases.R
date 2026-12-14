# 38-round0-cases.R
# Blind case files for the round-0 labels (36-label-round0.R; FINDINGS.md
# F-042): the 200 round-0 organizations, every year they filed (TY2010-2024),
# in the F-031 case format, for the tiered review:
#   tier 1  two independent blind labelers (A = Opus 5.5, B = Sonnet 5.5)
#   tier 2  an adjudicator (Opus 5.5) for the rows they disagree on, who sees
#           both labels and notes but never step 09
#   tier 3  a human queue for what the adjudicator marks unresolved
#
# The labeling workspace lives OUTSIDE the repository and apart from the lab
# panel's step 09 output, so labelers cannot come across any role labels:
#   PARTVII_DIR/round0-labeling/LABELING-GUIDE-round0.md
#   PARTVII_DIR/round0-labeling/cases/batch-NN.md      (org ids R001-R200)
#   PARTVII_DIR/round0-labeling/labels-A/, labels-B/, adjudication/
# The row key (row_id -> OBJECTID, TABLE_ID, EIN) is PARTVII_DIR/round0/row-key.csv.
#
#   Rscript data-raw/partvii-validation/38-round0-cases.R

suppressMessages({ library(data.table); library(arrow) })
PV   <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
LAB  <- file.path(PV, "lab-panel")
ROUND <- as.integer(Sys.getenv("LAB_ROUND", "0"))   # the labeling round (0, 1, ...)
WS   <- file.path(PV, sprintf("round%d-labeling", ROUND)); KEYD <- file.path(PV, sprintf("round%d", ROUND))
for (d in c(file.path(WS, c("cases", "labels-A", "labels-B", "adjudication")), KEYD)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
HERE <- "data-raw/partvii-validation"
ROWS_PER_BATCH <- 350

r0 <- fread(file.path(LAB, sprintf("label-round%d-orgs.csv", ROUND)))
orgs <- fread(file.path(LAB, "orgs.csv"))[ein %in% r0$ein, .(ein, ntee, subsection, org.name)]
# blind ids, strata mixed: R001... in round 0, S001... in round 1
set.seed(2038 + ROUND); r0 <- r0[sample(.N)]; r0[, org_id := sprintf("%s%03d", LETTERS[18 + ROUND], .I)]
orgs[r0, on = "ein", org_id := i.org_id]

cols <- c("ein", "taxyr", "OBJECTID", "TABLE_ID", "formtype", "F9_07_COMP_DTK_NAME_PERS", "F9_07_COMP_DTK_NAME_ORG_L1",
          "F9_07_COMP_DTK_NAME_ORG_L2", "F9_07_COMP_DTK_TITLE", "F9_07_COMP_DTK_COMP_ORG", "F9_07_COMP_DTK_COMP_RLTD",
          "F9_07_COMP_DTK_COMP_OTH", "F9_07_COMP_DTK_AVE_HOUR_WEEK", "F9_07_COMP_DTK_AVE_HOUR_WEEK_RL",
          "F9_07_COMP_DTK_POS_INDIV_TRUST_X", "F9_07_COMP_DTK_POS_INST_TRUST_X", "F9_07_COMP_DTK_POS_OFF_X",
          "F9_07_COMP_DTK_POS_KEY_EMPL_X", "F9_07_COMP_DTK_POS_HIGH_COMP_X", "F9_07_COMP_DTK_POS_FORMER_X")
ds <- open_dataset(file.path(LAB, "classified.parquet"))
raw <- as.data.table(dplyr::collect(dplyr::filter(dplyr::select(ds, dplyr::all_of(cols)), ein %in% !!r0$ein)))
raw <- raw[!duplicated(raw[, .(OBJECTID, TABLE_ID)])]   # one row per Part VII line (step 04 splits titles)
raw[, taxyr := as.integer(taxyr)]
raw[r0, on = "ein", org_id := i.org_id]

# Part I context per filing: mission, employees, total expenses
fs <- S3FileSystem$create(anonymous = TRUE, region = "us-east-1")
p1 <- rbindlist(lapply(sort(unique(as.integer(raw$taxyr))), function(y) {
  d <- open_dataset(sprintf("nccs-efile/public/efile_v3_1/F9-P01-T00-SUMMARY-%d.parquet", y), filesystem = fs)
  as.data.table(dplyr::collect(dplyr::filter(dplyr::select(d, OBJECTID, F9_01_ACT_GVRN_ACT_MISSION, F9_01_ACT_GVRN_EMPL_TOT,
                                                           F9_01_EXP_TOT_CY), OBJECTID %in% !!unique(raw$OBJECTID))))
}), fill = TRUE)[!duplicated(OBJECTID)]
fil <- unique(raw[, .(org_id, ein, taxyr, OBJECTID, formtype)])
fil <- p1[fil, on = "OBJECTID"]
# an organization filing twice in a year (amended): keep the later filing
setorder(fil, org_id, taxyr, OBJECTID); fil <- fil[, .SD[.N], by = .(org_id, taxyr)]
raw <- raw[OBJECTID %chin% fil$OBJECTID]

num <- function(x) { x <- suppressWarnings(as.numeric(x)); x[is.na(x)] <- 0; x }
box <- function(x) ifelse(toupper(trimws(as.character(x))) %in% c("X", "1", "TRUE"), "Y", "-")
raw[, `:=`(pay = num(F9_07_COMP_DTK_COMP_ORG), pay_rltd = num(F9_07_COMP_DTK_COMP_RLTD), pay_oth = num(F9_07_COMP_DTK_COMP_OTH),
           hrs = num(F9_07_COMP_DTK_AVE_HOUR_WEEK), hrs_rltd = num(F9_07_COMP_DTK_AVE_HOUR_WEEK_RL),
           ez = toupper(formtype) %in% c("990EZ", "990-EZ"),
           person = fifelse(nzchar(fcoalesce(F9_07_COMP_DTK_NAME_PERS, "")), F9_07_COMP_DTK_NAME_PERS,
                            trimws(paste(fcoalesce(F9_07_COMP_DTK_NAME_ORG_L1, ""), fcoalesce(F9_07_COMP_DTK_NAME_ORG_L2, "")))))]
setorder(raw, org_id, taxyr, -pay, -hrs, TABLE_ID)
raw[, row_id := sprintf("%s-%d-%03d", org_id, taxyr, seq_len(.N)), by = .(org_id, taxyr)]
fwrite(raw[, .(row_id, org_id, ein, taxyr, OBJECTID, TABLE_ID, formtype, person, title_raw = F9_07_COMP_DTK_TITLE, pay, hrs)],
       file.path(KEYD, "row-key.csv"))

money <- function(x) formatC(round(x), format = "d", big.mark = ",")
cell  <- function(x) gsub("\\|", "/", gsub("[\r\n]+", " ", trimws(fcoalesce(as.character(x), ""))))
case_md <- function(o) {
  g <- orgs[org_id == o]; f <- fil[org_id == o][order(taxyr)]
  ms <- f$F9_01_ACT_GVRN_ACT_MISSION[nzchar(fcoalesce(f$F9_01_ACT_GVRN_ACT_MISSION, ""))]
  mission <- if (length(ms)) cell(substr(tail(ms, 1), 1, 400)) else ""
  sub <- if (is.na(g$subsection)) "unknown" else paste0("501(c)(", g$subsection, ")")
  lines <- c(sprintf("## %s  -  %s", o, cell(g$org.name)), "",
             sprintf("NTEE %s; %s. Filed %d of the years 2010-2024.%s", fcoalesce(g$ntee, "unknown"), sub, nrow(f),
                     if (nzchar(mission)) paste0(" Mission: ", mission) else ""), "")
  for (y in f$taxyr) {
    fy <- f[taxyr == y]; x <- raw[org_id == o & taxyr == y]; ez <- x$ez[1]
    b <- function(v) if (ez) "-" else box(v)
    lines <- c(lines, sprintf("### %s  -  tax year %d, form %s; total expenses $%s; employees %s", o, y, fy$formtype,
                              if (is.na(num(fy$F9_01_EXP_TOT_CY)) || is.na(fy$F9_01_EXP_TOT_CY)) "n/a" else money(num(fy$F9_01_EXP_TOT_CY)),
                              if (is.na(fy$F9_01_ACT_GVRN_EMPL_TOT)) "n/a" else fy$F9_01_ACT_GVRN_EMPL_TOT), "",
               "| row_id | name | title (raw) | pay | related pay | other | h/wk | rel h/wk | T | I | O | K | H | F |",
               "|---|---|---|---|---|---|---|---|---|---|---|---|---|---|",
               x[, sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s |", row_id, cell(person),
                           cell(F9_07_COMP_DTK_TITLE), money(pay), money(pay_rltd), money(pay_oth), hrs, hrs_rltd,
                           b(F9_07_COMP_DTK_POS_INDIV_TRUST_X), b(F9_07_COMP_DTK_POS_INST_TRUST_X), b(F9_07_COMP_DTK_POS_OFF_X),
                           b(F9_07_COMP_DTK_POS_KEY_EMPL_X), b(F9_07_COMP_DTK_POS_HIGH_COMP_X), b(F9_07_COMP_DTK_POS_FORMER_X))], "")
  }
  lines
}
# batches: whole organizations, filled to about ROWS_PER_BATCH rows
sz <- raw[, .N, by = org_id][order(org_id)]
sz[, batch := { b <- 1L; acc <- 0L; out <- integer(.N)
  for (i in seq_len(.N)) { if (acc > 0 && acc + N[i] > ROWS_PER_BATCH) { b <- b + 1L; acc <- 0L }; acc <- acc + N[i]; out[i] <- b }; out }]
for (b in unique(sz$batch)) {
  o <- sz[batch == b, org_id]; n <- sz[batch == b, sum(N)]
  md <- c(sprintf("# CEO and board labeling, round %d: batch %02d (%d organizations, %d rows)", ROUND, b, length(o), n), "",
          sprintf("Label every row following `../LABELING-GUIDE-round%d.md`. Columns T, I, O, K, H, F are the Part VII boxes:", ROUND),
          "individual trustee, institutional trustee, officer, key employee, highly compensated, former. 990-EZ filings have no boxes (`-`).",
          "Pay is reportable compensation from this organization; related pay is from related organizations.", "",
          unlist(lapply(o, case_md)))
  writeLines(md, file.path(WS, "cases", sprintf("batch-%02d.md", b)), useBytes = TRUE)
}
fwrite(sz, file.path(KEYD, "batches.csv"))

# the guide. Round 1 on: the round's guide in this folder (round 1 carries
# the human decisions after round 0, F-042)
if (ROUND >= 1) {
  file.copy(file.path(HERE, sprintf("LABELING-GUIDE-round%d.md", ROUND)),
            file.path(WS, sprintf("LABELING-GUIDE-round%d.md", ROUND)), overwrite = TRUE)
} else {
# round 0: the F-031 guide, retitled for timelines of up to 15 years
g <- readLines(file.path(HERE, "ceo-sample", "LABELING-GUIDE-ceo.md"))
g[1] <- "# Labeling guide: CEO and board, round 0 (2010-2024)"
g <- sub("^This guide is for the CEO / board sample \\(FINDINGS.md F-031\\)\\. It is the v2 role$",
         "This guide is for the round-0 labels of the refinement lab. It is the v2 role", g)
g <- sub("^Each case is one organization with its Part VII for five tax years, 2019-2023\\.$",
         "Each case is one organization with its Part VII for every year it filed, up to 15 tax years (2010-2024). Years it did not file are absent.", g)
writeLines(g, file.path(WS, "LABELING-GUIDE-round0.md"), useBytes = TRUE)
}

cat(sprintf("round %d: %d organizations, %d filings, %d rows to label, %d batches (rows per batch %d-%d)\n",
            ROUND, uniqueN(raw$org_id), nrow(fil), nrow(raw), uniqueN(sz$batch),
            min(sz[, sum(N), by = batch]$V1), max(sz[, sum(N), by = batch]$V1)))
