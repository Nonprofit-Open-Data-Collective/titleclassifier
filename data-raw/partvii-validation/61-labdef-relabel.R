# 61-labdef-relabel.R
# Put ceo-sample and ceo-holdout on the lab's CEO definition where the two
# guides differ most (F-062, 60-label-definitions.R): filings labeled with no
# CEO although a paid president is listed. Under the lab guide
# (LABELING-GUIDE-round1.md, rule 4 and the decisions after round 1) a paid
# president is the CEO unless they are a titular president on a small
# stipend at few hours, and a membership organization's paid officer who runs
# it is the CEO.
#
#   Rscript data-raw/partvii-validation/61-labdef-relabel.R select     # queue + case file
#   (labelers A and B, blind, write labdef-relabel/labels-{A,B}.csv)
#   Rscript data-raw/partvii-validation/61-labdef-relabel.R reconcile  # agreement, adjudication queue
#   (the adjudicator writes labdef-relabel/adjudicated.csv)
#   Rscript data-raw/partvii-validation/61-labdef-relabel.R apply      # consensus-labdef.csv in each set
#   ADJ=A Rscript ... apply   # sensitivity: labeler A on every disagreement (consensus-labdefA.csv)
#
# Only the CEO mark of the queued filings changes. Every other row and filing
# keeps the old consensus, so the revised sets are "old labels, with the lab's
# definition applied to the 74 disputed filings".

suppressMessages(library(data.table))
STAGE <- commandArgs(trailingOnly = TRUE)[1]
HERE  <- "data-raw/partvii-validation"
OUT   <- file.path(HERE, "labdef-relabel")
dir.create(OUT, showWarnings = FALSE)
SETS  <- c("ceo-sample", "ceo-holdout")

# consensus.csv (26-ceo-score.R) holds only rows where the two labelers
# agreed on everything, plus decided disagreements; none were decided, so 193
# ceo-sample rows and 45 holdout rows are missing, 26 of them CEOs both
# labelers named (the role split was CEO vs DUAL). restore() puts back every
# missing row where the labelers agree on the CEO flag; rows where they
# disagree on it stay out. Written as consensus-restored.csv.
restore <- function(s) {
  g <- fread(file.path(HERE, s, "consensus-original.csv"), colClasses = "character")
  t <- function(x) toupper(x) %in% c("TRUE", "Y")
  A <- fread(file.path(HERE, s, "labels-A.csv"), colClasses = "character"); B <- fread(file.path(HERE, s, "labels-B.csv"), colClasses = "character")
  K <- fread(file.path(HERE, s, "row-key.csv"), colClasses = "character"); st <- fread(file.path(HERE, s, "sample.csv"), colClasses = "character")
  m <- merge(A[, .(row_id, roleA = role, boardA = board_role, ceoA = t(ceo))], B[, .(row_id, roleB = role, ceoB = t(ceo))], by = "row_id")
  m <- m[!row_id %in% g$row_id & ceoA == ceoB]
  m[, role := fcase(ceoA & roleA %in% c("CEO", "DUAL"), roleA, ceoA & roleB %in% c("CEO", "DUAL"), roleB, ceoA, "CEO",
                    !roleA %in% c("UNSURE", "NONE"), roleA, default = roleB)]
  r <- K[m, on = "row_id"][st, on = "org_id", stratum := i.stratum]
  r <- r[!is.na(org_id), .(row_id, org_id, year, OBJECTID, person, title_raw, pay, hrs, stratum, role,
                           board_role = fifelse(role %in% c("BOARD", "DUAL"), boardA, ""), ceo = fifelse(ceoA, "TRUE", "FALSE"),
                           source = "restored: labelers agree on CEO flag")]
  cat(s, ": restored rows:", nrow(r), "of which CEO:", sum(r$ceo == "TRUE"), "\n")
  rbind(g, r, fill = TRUE)[order(row_id)]
}

load_consensus <- function()rbindlist(lapply(SETS, function(s)
  fread(file.path(HERE, s, "consensus-original.csv"), colClasses = "character")[, set := s]), fill = TRUE)

if (identical(STAGE, "select")) {
  G <- load_consensus()
  G[, `:=`(ceo = toupper(ceo) %in% c("TRUE", "Y"), pay = as.numeric(pay), t = toupper(title_raw))]
  pres <- function(t) grepl("\\bPRES(IDENT)?\\b", gsub("VICE[- ]?PRES[A-Z]*|\\bVP\\b|PRESIDENT[- ]ELECT|PAST PRES[A-Z]*|FORMER[^,;/]*", " ", t))
  F <- G[!role %in% c("UNSURE", "NONE"), .(n_ceo = sum(ceo), paid_pres = any(pres(t) & !ceo & pay > 0),
                                         stratum = stratum[1]), by = .(set, org_id, year)]
  Q <- F[n_ceo == 0 & paid_pres][order(set, org_id, year)]
  cat("queued filings:", nrow(Q), "from", uniqueN(Q$org_id), "organizations\n"); print(Q[, .N, by = .(set, stratum)])
  fwrite(Q[, .(set, org_id, year, stratum)], file.path(OUT, "queue.csv"))
  # case file: each queued organization's whole section from the original
  # case files (all its years, as context), with the queued years named
  sec <- rbindlist(lapply(SETS, function(s) rbindlist(lapply(list.files(file.path(HERE, s, "cases"), full.names = TRUE), function(f) {
    x <- readLines(f, encoding = "UTF-8"); h <- grep("^## [OH][0-9]+", x)
    data.table(org_id = sub("^## ([OH][0-9]+).*", "\\1", x[h]), text = mapply(function(a, b) paste(x[a:b], collapse = "\n"), h, c(h[-1] - 1, length(x))))
  }))))
  sec <- unique(sec, by = "org_id")
  q <- Q[, .(years = paste(year, collapse = ", ")), by = org_id]
  body <- sec[q, on = "org_id"][, paste0(text, "\n\n**Decide for:** ", org_id, ", tax years ", years, "\n")]
  head <- c("# CEO relabel under the lab guide (74 filings)", "",
    "Columns T, I, O, K, H, F are the Part VII boxes: individual trustee, institutional trustee, officer,",
    "key employee, highly compensated, former. 990-EZ filings have no boxes (`-`). Pay is reportable",
    "compensation from this organization; related pay is from related organizations.", "",
    "Every year of each organization is shown as context. Decide only the years listed under **Decide for**.", "")
  writeLines(c(head, body), file.path(OUT, "cases.md"), useBytes = TRUE)
  cat("wrote", file.path(OUT, "cases.md"), "\n")

} else if (identical(STAGE, "reconcile")) {
  Q <- fread(file.path(OUT, "queue.csv"), colClasses = "character")
  rd <- function(w) { x <- fread(file.path(OUT, sprintf("labels-%s.csv", w)), colClasses = "character")
    x[, ceo_rows := vapply(strsplit(gsub("\\s", "", ceo_rows), ";"), function(v) paste(sort(v[nzchar(v)]), collapse = ";"), "")]
    x[toupper(ceo_rows) %in% c("NONE", ""), ceo_rows := "NONE"]; x }
  A <- rd("A"); B <- rd("B")
  M <- merge(Q, A[, .(org_id, year, A = ceo_rows, A_note = note)], by = c("org_id", "year"), all.x = TRUE)
  M <- merge(M, B[, .(org_id, year, B = ceo_rows, B_note = note)], by = c("org_id", "year"), all.x = TRUE)
  stopifnot(!anyNA(M$A), !anyNA(M$B))
  M[, agree := A == B]
  cat(sprintf("A = B on %d of %d filings (%.1f%%)\n", sum(M$agree), nrow(M), 100 * mean(M$agree)))
  cat("both say a CEO:", M[agree & A != "NONE", .N], " both say none:", M[agree & A == "NONE", .N], "\n")
  fwrite(M, file.path(OUT, "reconcile.csv")); fwrite(M[agree == FALSE], file.path(OUT, "adjudication-queue.csv"))

} else if (identical(STAGE, "apply")) {
  M <- fread(file.path(OUT, "reconcile.csv"), colClasses = "character")
  J <- if (file.exists(file.path(OUT, "adjudicated.csv"))) fread(file.path(OUT, "adjudicated.csv"), colClasses = "character") else data.table(org_id = character(), year = character(), ceo_rows = character())
  M[J, on = c("org_id", "year"), final := i.ceo_rows]
  SFX <- if (identical(Sys.getenv("ADJ"), "A")) { M[, final := A]; "-labdefA" } else "-labdef"
  M[agree == "TRUE", final := A]
  stopifnot(!anyNA(M$final))
  new_ceo <- unlist(strsplit(M[final != "NONE", final], ";"))
  for (s in SETS) {
    # base: every open row decided (62-decide-open-rows.R) when available,
    # else the rows the labelers agree on restored
    dfile <- file.path(HERE, s, "consensus-decided.csv")
    g <- restore(s); fwrite(g, file.path(HERE, s, "consensus-restored.csv"))
    if (file.exists(dfile)) { g <- fread(dfile, colClasses = "character"); cat(s, ": base is consensus-decided.csv\n") }
    hit <- g$row_id %in% new_ceo
    stopifnot(all(new_ceo[grepl(if (s == "ceo-sample") "^O" else "^H", new_ceo)] %in% g$row_id))
    # in a relabeled filing the relabel alone sets the CEO flag
    q <- g[, paste(org_id, year)] %in% M[, paste(org_id, year)] & !hit & toupper(g$ceo) == "TRUE"
    if (any(q)) { cat(s, ": CEO marks removed in relabeled filings:", sum(q), "\n"); g[q, `:=`(ceo = "FALSE", source = "lab-definition relabel")] }
    # a board seat holder who is now the CEO is DUAL; anyone else, CEO
    g[hit,`:=`(role = fifelse(role %in% c("BOARD", "DUAL"), "DUAL", "CEO"), ceo = "TRUE", source = "lab-definition relabel")]
    fwrite(g, file.path(HERE, s, paste0("consensus", SFX, ".csv")))
    cat(s, ": CEO marks added:", sum(hit), "\n")
  }
  print(M[, .N, by = .(set, now_has_ceo = final != "NONE")])
} else stop("stage: select, reconcile or apply")
