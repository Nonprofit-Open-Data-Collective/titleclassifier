# 65-coceo-relabel.R
# Relabel, under the lab's CEO definition, the filings of ceo-sample and
# ceo-holdout where the ranker's swap mode and swap + drop (t_keep, F-063)
# disagree. Those are filings where step 09 named two or more CEOs in the low
# band. The older labels keep real pairs of CEOs (multi-CEO systems,
# orchestras, ministries); the lab labels name one filer CEO and tag the rest
# (LABELING-GUIDE-round1.md; NETWORK-GUIDE.md, version 2 tags). Which
# definition holds decides whether swap + drop should be the default.
#
#   Rscript data-raw/partvii-validation/58-vintage-compare.R score      # and LABELS=decided: filings-scored*.csv
#   Rscript data-raw/partvii-validation/65-coceo-relabel.R select     # queue + case file
#   (labelers A and B, blind, write coceo-relabel/labels-{A,B}.csv)
#   Rscript data-raw/partvii-validation/65-coceo-relabel.R reconcile  # agreement, adjudication queue
#   (the adjudicator writes coceo-relabel/adjudicated.csv)
#   Rscript data-raw/partvii-validation/65-coceo-relabel.R apply      # consensus-coceo.csv in each set
#   LABELS=coceo Rscript data-raw/partvii-validation/58-vintage-compare.R score
#
# Only the CEO marks of the queued filings change; the base is
# consensus-decided.csv (62-decide-open-rows.R). The case files are the
# original blind ones: no labels and no model output.

suppressMessages(library(data.table))
STAGE <- commandArgs(trailingOnly = TRUE)[1]
HERE  <- "data-raw/partvii-validation"
OUT   <- file.path(HERE, "coceo-relabel")
dir.create(OUT, showWarnings = FALSE)
PV    <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
SETS  <- c("ceo-sample", "ceo-holdout")

if (identical(STAGE, "select")) {
  # filings where swap and swap + drop give different CEO sets, under either label version
  q <- rbindlist(lapply(c("", "-decided"), function(lb) {
    F <- fread(file.path(PV, "vintage", paste0("filings-scored", lb, ".csv")), colClasses = c(year = "character"))
    d <- dcast(F[run %in% c("new, swap", "new, swap + drop")], set + org_id + year ~ run, value.var = "pred")
    d[`new, swap` != `new, swap + drop`, .(set, org_id, year)]
  }))
  Q <- unique(q)[order(set, org_id, year)]
  st <- rbindlist(lapply(SETS, function(s) fread(file.path(HERE, s, "sample.csv"), colClasses = "character")[, .(org_id, stratum)]))
  Q[st, on = "org_id", stratum := i.stratum]
  cat("queued filings:", nrow(Q), "from", uniqueN(Q$org_id), "organizations\n"); print(Q[, .N, by = .(set, stratum)])
  fwrite(Q, file.path(OUT, "queue.csv"))
  # case file: each queued organization's whole section (all its years, as context)
  sec <- rbindlist(lapply(SETS, function(s) rbindlist(lapply(list.files(file.path(HERE, s, "cases"), full.names = TRUE), function(f) {
    x <- readLines(f, encoding = "UTF-8"); h <- grep("^## [OH][0-9]+", x)
    data.table(org_id = sub("^## ([OH][0-9]+).*", "\\1", x[h]), text = mapply(function(a, b) paste(x[a:b], collapse = "\n"), h, c(h[-1] - 1, length(x))))
  }))))
  sec <- unique(sec, by = "org_id")
  qq <- Q[, .(years = paste(year, collapse = ", ")), by = org_id]
  stopifnot(all(qq$org_id %in% sec$org_id))
  body <- sec[qq, on = "org_id"][, paste0(text, "\n\n**Decide for:** ", org_id, ", tax years ", years, "\n")]
  head <- c(sprintf("# CEO relabel under the lab guide (%d filings)", nrow(Q)), "",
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
  n_of <- function(v) ifelse(v == "NONE", 0L, lengths(strsplit(v, ";")))
  M[, `:=`(agree = A == B, nA = n_of(A), nB = n_of(B))]
  cat(sprintf("A = B on %d of %d filings (%.1f%%)\n", sum(M$agree), nrow(M), 100 * mean(M$agree)))
  print(M[, .N, by = .(agree, nA, nB)][order(-N)])
  fwrite(M, file.path(OUT, "reconcile.csv")); fwrite(M[agree == FALSE], file.path(OUT, "adjudication-queue.csv"))

} else if (identical(STAGE, "apply")) {
  M <- fread(file.path(OUT, "reconcile.csv"), colClasses = "character")
  J <- if (file.exists(file.path(OUT, "adjudicated.csv"))) fread(file.path(OUT, "adjudicated.csv"), colClasses = "character") else data.table(org_id = character(), year = character(), ceo_rows = character())
  M[J, on = c("org_id", "year"), final := i.ceo_rows]
  M[agree == "TRUE", final := A]
  stopifnot(!anyNA(M$final))
  new_ceo <- unlist(strsplit(M[final != "NONE", final], ";"))
  for (s in SETS) {
    g <- fread(file.path(HERE, s, "consensus-decided.csv"), colClasses = "character")
    inq <- g[, paste(org_id, year)] %in% M[, paste(org_id, year)]
    hit <- g$row_id %in% new_ceo
    stopifnot(all(new_ceo[grepl(if (s == "ceo-sample") "^O" else "^H", new_ceo)] %in% g$row_id))
    # in a relabeled filing the relabel alone sets the CEO flag; a dropped CEO keeps
    # a board seat as BOARD, else becomes OFFICER
    q <- inq & !hit & toupper(g$ceo) %in% c("TRUE", "Y")
    g[q, `:=`(ceo = "FALSE", role = fifelse(role == "DUAL", "BOARD", fifelse(role == "CEO", "OFFICER", role)), source = "co-CEO relabel")]
    g[hit & !toupper(ceo) %in% c("TRUE", "Y"), `:=`(role = fifelse(role %in% c("BOARD", "DUAL"), "DUAL", "CEO"), source = "co-CEO relabel")]
    g[hit, ceo := "TRUE"]
    fwrite(g, file.path(HERE, s, "consensus-coceo.csv"))
    cat(s, ": CEO marks removed:", sum(q), " added or kept:", sum(hit), "\n")
  }
  print(M[, .N, by = .(set, ceos = fifelse(final == "NONE", 0L, lengths(strsplit(final, ";"))))][order(set, ceos)])
} else stop("stage: select, reconcile or apply")
