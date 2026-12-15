# 62-decide-open-rows.R
# Decide the rows the two labelers of ceo-sample and ceo-holdout disagreed on
# (26-ceo-score.R writes them to <set>/disagreements.csv "for a person to
# decide"; none had been decided, so 193 + 45 rows were missing from
# consensus.csv, 26 of them agreed CEOs; F-062). Decided under the sets' own
# guide, LABELING-GUIDE-ceo.md, by blind adjudicators who see the case file,
# both labelers' calls and notes, and the agreed labels of the filing's other
# rows, but no classifier output.
#
#   Rscript data-raw/partvii-validation/62-decide-open-rows.R cases   # decide-open/part-{1,2,3}.md
#   (adjudicators write decide-open/decisions-{1,2,3}.csv)
#   Rscript data-raw/partvii-validation/62-decide-open-rows.R apply   # decisions into disagreements.csv;
#                                                                     # <set>/consensus-decided.csv
# consensus-decided.csv is consensus.csv plus the decided rows, built as
# 26-ceo-score.R builds it; rerunning 26 with the labelers' batch files and
# classified output folds the same decisions into consensus.csv itself.

suppressMessages(library(data.table))
STAGE <- commandArgs(trailingOnly = TRUE)[1]
HERE <- "data-raw/partvii-validation"; OUT <- file.path(HERE, "decide-open")
SETS <- c("ceo-sample", "ceo-holdout")
roles  <- c("CEO", "OFFICER", "MANAGER", "PROFESSIONAL", "STAFF", "BOARD", "DUAL", "UNSURE", "NONE")
broles <- c("CHAIR", "VICE CHAIR", "SECRETARY", "SECRETARY TREASURER", "TREASURER", "MEMBER")

if (identical(STAGE, "cases")) {
  D <- rbindlist(lapply(SETS, function(s) fread(file.path(HERE, s, "disagreements.csv"), colClasses = "character")[, set := s]))
  D[, org_id := sub("-.*", "", row_id)]
  # year sections of the original case files
  Y <- rbindlist(lapply(SETS, function(s) rbindlist(lapply(list.files(file.path(HERE, s, "cases"), full.names = TRUE), function(f) {
    x <- readLines(f, encoding = "UTF-8"); h <- grep("^### [OH][0-9]+ .*tax year [0-9]{4}", x); o <- grep("^## [OH][0-9]+", x)
    end <- vapply(h, function(a) min(c(h[h > a], o[o > a], length(x) + 1)) - 1, 1)
    data.table(org_id = sub("^### ([OH][0-9]+).*", "\\1", x[h]), year = sub(".*tax year ([0-9]{4}).*", "\\1", x[h]),
               text = mapply(function(a, b) paste(x[a:b], collapse = "\n"), h, end))
  }))))
  Oh <- rbindlist(lapply(SETS, function(s) rbindlist(lapply(list.files(file.path(HERE, s, "cases"), full.names = TRUE), function(f) {
    x <- readLines(f, encoding = "UTF-8"); o <- grep("^## [OH][0-9]+", x)
    data.table(org_id = sub("^## ([OH][0-9]+).*", "\\1", x[o]), head = paste(x[o], x[o + 2], sep = "\n\n"))
  }))))
  C <- rbindlist(lapply(SETS, function(s) fread(file.path(HERE, s, "consensus.csv"), colClasses = "character")))
  orgs <- unique(D[, .(set, org_id)])
  orgs[, part := c(rep(1:2, length.out = sum(set == "ceo-sample")), rep(3L, sum(set == "ceo-holdout")))[order(set != "ceo-sample")]]
  orgs[set == "ceo-sample", part := rep(1:2, length.out = .N)]; orgs[set == "ceo-holdout", part := 3L]
  for (p in 1:3) {
    oo <- orgs[part == p, org_id]; body <- character()
    for (o in oo) {
      body <- c(body, Oh[org_id == o, head][1], "")
      for (y in sort(unique(D[org_id == o, year]))) {
        agreed <- C[org_id == o & year == y, .(row_id, role, board_role, ceo)]
        dd <- D[org_id == o & year == y]
        body <- c(body, Y[org_id == o & year == y, text][1], "",
          "Agreed labels of the other rows in this filing (row_id: role / board role / CEO):", "",
          paste0("- ", agreed$row_id, ": ", agreed$role, " / ", agreed$board_role, " / ", ifelse(toupper(agreed$ceo) == "TRUE", "CEO", "-")), "",
          "**Rows to decide:**", "",
          paste0("- **", dd$row_id, "** (", dd$person, ", ", dd$title_raw, "): A = ", dd$A_role, " / ", dd$A_board, " / ", ifelse(dd$A_ceo == "Y", "CEO", "-"),
                 " (", dd$A_notes, "); B = ", dd$B_role, " / ", dd$B_board, " / ", ifelse(dd$B_ceo == "Y", "CEO", "-"), " (", dd$B_notes, ")"), "")
      }
    }
    writeLines(c(sprintf("# Open rows to decide, part %d (%d rows)", p, D[org_id %in% oo, .N]), "", body), file.path(OUT, sprintf("part-%d.md", p)), useBytes = TRUE)
    cat("part", p, ":", length(oo), "organizations,", D[org_id %in% oo, .N], "rows\n")
  }

} else if (identical(STAGE, "apply")) {
  X <- rbindlist(lapply(list.files(OUT, "^decisions-[0-9]+[.]csv$", full.names = TRUE), fread, colClasses = "character"))
  X[, `:=`(decision_role = toupper(trimws(decision_role)), decision_board_role = toupper(trimws(decision_board_role)),
           decision_ceo = ifelse(toupper(trimws(decision_ceo)) %in% c("Y", "TRUE", "YES"), "Y", ""))]
  stopifnot(!anyDuplicated(X$row_id), all(X$decision_role %in% roles), all(X$decision_board_role %in% c(broles, "")))
  for (s in SETS) {
    dp <- file.path(HERE, s, "disagreements.csv"); D <- fread(dp, colClasses = "character", na.strings = NULL)
    k <- match(D$row_id, X$row_id)
    if (anyNA(k)) stop(s, ": undecided rows: ", paste(head(D$row_id[is.na(k)]), collapse = ", "))
    for (c in c("decision_role", "decision_board_role", "decision_ceo", "decision_notes")) D[, (c) := X[[c]][k]]
    fwrite(D, dp)
    K <- fread(file.path(HERE, s, "row-key.csv"), colClasses = "character"); st <- fread(file.path(HERE, s, "sample.csv"), colClasses = "character")
    K[st, on = "org_id", stratum := i.stratum]
    G <- fread(file.path(HERE, s, "consensus.csv"), colClasses = "character")
    dec <- K[match(D$row_id, row_id), .(row_id, org_id, year, OBJECTID, person, title_raw, pay, hrs, stratum,
              role = D$decision_role, board_role = D$decision_board_role, ceo = ifelse(D$decision_ceo == "Y", "TRUE", "FALSE"), source = "decided")]
    G <- rbind(G, dec)[order(row_id)]
    fwrite(G, file.path(HERE, s, "consensus-decided.csv"))
    cat(s, ": decided", nrow(D), "rows; CEO", sum(D$decision_ceo == "Y"), "; consensus-decided rows", nrow(G), "of", nrow(K), "\n")
    print(D[, .N, by = .(A_ceo, B_ceo, decision_ceo)])
  }
} else stop("stage: cases or apply")
