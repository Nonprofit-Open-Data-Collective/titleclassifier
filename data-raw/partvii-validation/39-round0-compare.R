# 39-round0-compare.R
# Tiered review for the round-0 labels (38-round0-cases.R; FINDINGS.md F-042).
#
#   check     validate every labels-A / labels-B batch CSV: one line per row_id,
#             allowed values, at most one CEO per filing unless co / outgoing
#   compare   tier 1: rows where A and B agree on role, board role and the CEO
#             flag are accepted; the rest go to tier 2. Writes
#             round0-labeling/adjudication/queue-NN.csv (both labels and notes)
#   assemble  after tier 2 (adjudication/decided-NN.csv) and tier 3
#             (adjudication/human-decisions.csv, from 41): the final labels,
#             with the rows the adjudicator left unresolved as the tier-3
#             human queue, to PARTVII_DIR/round0/consensus.csv, human-queue.csv
#
#   Rscript data-raw/partvii-validation/39-round0-compare.R [check|compare|assemble] [batches]

suppressMessages(library(data.table))
PV  <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
ROUND <- as.integer(Sys.getenv("LAB_ROUND", "0"))   # the labeling round (0, 1, ...)
WS  <- file.path(PV, sprintf("round%d-labeling", ROUND)); KEYD <- file.path(PV, sprintf("round%d", ROUND))
args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else "compare"
key <- fread(file.path(KEYD, "row-key.csv")); bt <- fread(file.path(KEYD, "batches.csv"))
key[bt, on = "org_id", batch := i.batch]
want <- if (length(args) > 1) as.integer(unlist(strsplit(args[-1], "[, ]+"))) else sort(unique(bt$batch))

ROLES <- c("CEO", "OFFICER", "MANAGER", "PROFESSIONAL", "STAFF", "BOARD", "DUAL", "UNSURE", "NONE")
BROLES <- c("CHAIR", "VICE CHAIR", "SECRETARY", "SECRETARY TREASURER", "TREASURER", "MEMBER")
read_lab <- function(who, b) {
  f <- file.path(WS, paste0("labels-", who), sprintf("batch-%02d.csv", b))
  if (!file.exists(f)) return(NULL)
  x <- fread(f, colClasses = "character", fill = TRUE)
  x[, (names(x)) := lapply(.SD, function(v) trimws(fcoalesce(v, "")))]
  x[, `:=`(role = toupper(role), board_role = toupper(board_role), ceo = toupper(ceo) %in% c("Y", "YES", "TRUE"),
           ceo_note = tolower(ceo_note), batch = b, who = who)]
  x
}
check <- function(x, b) {
  k <- key[batch == b]
  p <- character()
  if (is.null(x)) return("missing")
  if (length(setdiff(k$row_id, x$row_id))) p <- c(p, sprintf("%d rows missing", length(setdiff(k$row_id, x$row_id))))
  if (length(setdiff(x$row_id, k$row_id))) p <- c(p, sprintf("%d unknown row_ids", length(setdiff(x$row_id, k$row_id))))
  if (anyDuplicated(x$row_id)) p <- c(p, "duplicated row_ids")
  if (any(!x$role %in% ROLES)) p <- c(p, sprintf("bad role: %s", paste(head(unique(x$role[!x$role %in% ROLES]), 3), collapse = ",")))
  if (any(nzchar(x$board_role) & !x$board_role %in% BROLES)) p <- c(p, "bad board_role")
  x[k, on = "row_id", OBJECTID := i.OBJECTID]
  # a transition notes only the outgoing CEO; co-CEOs are all "co": all but one noted
  multi <- x[, .(n = sum(ceo), noted = sum(ceo_note[ceo] %in% c("co", "outgoing", "interim"))), by = OBJECTID][n > 1 & noted < n - 1]
  if (nrow(multi)) p <- c(p, sprintf("%d filings with 2+ CEOs and no co/outgoing note", nrow(multi)))
  if (!length(p)) "ok" else paste(p, collapse = "; ")
}

if (mode == "check") {
  for (b in want) cat(sprintf("batch %02d  A: %s | B: %s\n", b, check(read_lab("A", b), b), check(read_lab("B", b), b)))
}

if (mode == "compare") {
  all <- rbindlist(lapply(want, function(b) {
    a <- read_lab("A", b); bb <- read_lab("B", b)
    if (is.null(a) || is.null(bb)) return(NULL)
    m <- merge(a[, .(row_id, role_A = role, board_A = board_role, ceo_A = ceo, note_A = ceo_note, conf_A = confidence, why_A = notes)],
               bb[, .(row_id, role_B = role, board_B = board_role, ceo_B = ceo, note_B = ceo_note, conf_B = confidence, why_B = notes)],
               by = "row_id", all = TRUE)
    m[, batch := b]
  }))
  if (!nrow(all)) stop("no batch has both labelers' files yet")
  all[, `:=`(agree_role = role_A == role_B, agree_board = board_A == board_B, agree_ceo = ceo_A == ceo_B)]
  all[, agree := agree_role & agree_board & agree_ceo]
  # A low-confidence row from either labeler also goes to tier 2
  all[, to_tier2 := !agree | tolower(conf_A) == "low" | tolower(conf_B) == "low"]
  for (b in unique(all$batch)) {
    q <- all[batch == b & to_tier2 == TRUE]
    if (nrow(q)) fwrite(q[, .(row_id, role_A, board_A, ceo_A = fifelse(ceo_A, "Y", ""), note_A, conf_A, why_A,
                              role_B, board_B, ceo_B = fifelse(ceo_B, "Y", ""), note_B, conf_B, why_B)],
                        file.path(WS, "adjudication", sprintf("queue-%02d.csv", b)))
  }
  key2 <- key[, .(row_id, OBJECTID, org_id)]
  all[key2, on = "row_id", `:=`(OBJECTID = i.OBJECTID, org_id = i.org_id)]
  fa <- all[, .(ceo_set_agree = all(agree_ceo)), by = OBJECTID]
  cat(sprintf("batches compared: %d; rows %d\n", uniqueN(all$batch), nrow(all)))
  cat(sprintf("agreement: role %.1f%%, board role %.1f%%, CEO flag %.1f%%, all three %.1f%%; filings with the same CEO set %.1f%%\n",
              100 * mean(all$agree_role), 100 * mean(all$agree_board), 100 * mean(all$agree_ceo), 100 * mean(all$agree), 100 * mean(fa$ceo_set_agree)))
  cat(sprintf("to tier 2: %d rows (%.1f%%) in %d filings\n", sum(all$to_tier2), 100 * mean(all$to_tier2), all[to_tier2 == TRUE, uniqueN(OBJECTID)]))
  print(head(all[agree_role == FALSE, .N, by = .(role_A, role_B)][order(-N)], 15))
  fwrite(all, file.path(KEYD, "tier1-compare.csv"))
}

if (mode == "assemble") {
  t1 <- fread(file.path(KEYD, "tier1-compare.csv"), colClasses = list(character = c("board_A", "board_B")))
  dec <- rbindlist(lapply(list.files(file.path(WS, "adjudication"), "^decided-\\d+\\.csv$", full.names = TRUE),
                          fread, colClasses = "character"), fill = TRUE)
  t1[, `:=`(role = role_A, board_role = fcoalesce(board_A, ""), ceo = ceo_A, ceo_note = fcoalesce(note_A, ""), tier = "1: A = B")]
  if (nrow(dec)) {
    dec[, `:=`(role = toupper(trimws(role)), board_role = toupper(trimws(fcoalesce(board_role, ""))),
               ceo = toupper(trimws(ceo)) %in% c("Y", "YES", "TRUE"), resolved = tolower(trimws(resolved)) %in% c("y", "yes", "true"))]
    t1[dec, on = "row_id", `:=`(role = i.role, board_role = i.board_role, ceo = i.ceo, ceo_note = fcoalesce(i.ceo_note, ""),
                                tier = fifelse(i.resolved, "2: adjudicated", "3: open"), adj_note = i.notes)]
  }
  # tier 3: the human policy decisions (41-round0-human.R), applied last
  hf <- file.path(WS, "adjudication", "human-decisions.csv")
  if (file.exists(hf)) {
    hd <- fread(hf, colClasses = "character")
    hd[, ceo := ceo == "Y"]
    t1[hd, on = "row_id", `:=`(role = i.role, board_role = i.board_role, ceo = i.ceo, ceo_note = i.ceo_note,
                               tier = i.tier, adj_note = i.notes)]
  }
  t1[to_tier2 == TRUE & tier == "1: A = B", tier := "pending tier 2"]
  t1[key, on = "row_id", `:=`(ein = i.ein, taxyr = i.taxyr, TABLE_ID = i.TABLE_ID, person = i.person, title_raw = i.title_raw)]
  fwrite(t1[, .(row_id, org_id, ein, taxyr, OBJECTID, TABLE_ID, person, title_raw, role, board_role, ceo, ceo_note, tier)],
         file.path(KEYD, "consensus.csv"))
  fwrite(t1[tier %in% c("3: open", "pending tier 2")], file.path(KEYD, "human-queue.csv"))
  print(t1[, .N, by = tier])
}
