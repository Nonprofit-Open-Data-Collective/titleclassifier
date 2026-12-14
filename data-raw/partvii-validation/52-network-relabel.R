# 52-network-relabel.R: relabel the network organizations under the network
# CEO definitions (NETWORK-CEO-DEFINITIONS.md, approved 2026-12-14; F-056).
#
#   Rscript data-raw/partvii-validation/52-network-relabel.R select     # network orgs, candidate rows, case files
#   (labelers A and B, then the adjudicator, write to PARTVII/network-labeling/)
#   Rscript data-raw/partvii-validation/52-network-relabel.R reconcile  # A vs B, adjudication queue
#   Rscript data-raw/partvii-validation/52-network-relabel.R apply      # network-labels.csv for scoring
#
# Network organizations: rounds 0 and 1, holdout included (it is scored once,
# at the end), with in any year (a) a Schedule R Part II tie in either
# direction, (b) two or more people paid or working for related
# organizations, or (c) a networked990 role of apex, intermediate or member.
#
# Candidate rows, the only rows relabeled: executive-level titles, rows the
# current labels call CEO, DUAL or OFFICER, and paid rows with related pay
# or hours. Labelers see the organization's whole case section (every row,
# for context) from the round's existing blind case files, and write one line
# per candidate row: role, ceo, ceo_note, net_tag (filer / system / affiliate
# / unit / blank), confidence, notes. They never see step 09.

suppressMessages({ library(data.table); library(arrow) })
args <- commandArgs(trailingOnly = TRUE)
PV <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
WS <- file.path(PV, "network-labeling")
for (d in file.path(WS, c("cases", "labels-A", "labels-B", "adjudication"))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
num <- function(x) { x <- suppressWarnings(as.numeric(x)); x[is.na(x)] <- 0; x }
EXEC <- "\\bCEO\\b|CHIEF EXEC|\\bPRES(IDENT)?\\b|EXECUTIVE DIRECTOR|\\bEXEC(UTIVE)? DIR|\\bED\\b|ADMINISTRATOR|SUPERINTENDENT|GENERAL MANAGER|MANAGING DIRECTOR|\\bHEAD\\b|PRINCIPAL|\\bDEAN\\b|CHANCELLOR|\\bCOO\\b|CHIEF OPERATING|MARKET|REGION|CAMPUS|\\bSITE\\b"

if ("select" %in% args) {
  key <- rbindlist(lapply(0:1, function(R) fread(file.path(PV, sprintf("round%d/row-key.csv", R)))[, round := R]), fill = TRUE)
  cons <- rbindlist(lapply(0:1, function(R) fread(file.path(PV, sprintf("round%d/consensus.csv", R)), colClasses = "character")), fill = TRUE)
  key[cons, on = "row_id", `:=`(role = i.role, ceo = toupper(i.ceo) %in% c("TRUE", "Y"))]
  cols <- c("OBJECTID", "TABLE_ID", "F9_07_COMP_DTK_COMP_RLTD", "F9_07_COMP_DTK_AVE_HOUR_WEEK_RL")
  cl <- as.data.table(open_dataset(file.path(PV, "lab-panel/classified.parquet")) |> dplyr::filter(OBJECTID %in% !!unique(key$OBJECTID)) |>
                        dplyr::select(dplyr::all_of(cols)) |> dplyr::collect())
  cl <- unique(cl, by = c("OBJECTID", "TABLE_ID"))
  key[cl, on = c("OBJECTID", "TABLE_ID"), `:=`(rel = num(i.F9_07_COMP_DTK_COMP_RLTD), hrel = num(i.F9_07_COMP_DTK_AVE_HOUR_WEEK_RL))]
  key[is.na(rel), rel := 0]; key[is.na(hrel), hrel := 0]
  sr <- rbindlist(lapply(list.files(file.path(PV, "schedr"), "^SR-P02.*parquet$", full.names = TRUE), function(f)
    as.data.table(read_parquet(f, col_select = c("ORG_EIN", "TAX_YEAR", "SR_02_RLTD_ORG_EIN")))))
  e9 <- unique(gsub("\\D", "", key$ein))
  tie <- unique(c(sr[ORG_EIN %in% e9, ORG_EIN], gsub("\\D", "", sr$SR_02_RLTD_ORG_EIN)[gsub("\\D", "", sr$SR_02_RLTD_ORG_EIN) %in% e9]))
  fn <- fread(file.path(PV, "n990-pilot/filing-network.csv"))
  o <- key[, .(round = round[1], ein = ein[1], sr = gsub("\\D", "", ein[1]) %in% tie), by = org_id]
  sh <- key[(rel > 0 | hrel > 0), .(n = uniqueN(person)), by = .(org_id, OBJECTID)][, .(shared2 = any(n >= 2)), by = org_id]
  o[sh, on = "org_id", shared2 := i.shared2][is.na(shared2), shared2 := FALSE]
  o[unique(fn[net_role %in% c("apex", "intermediate", "member"), .(org_id)])[, n990 := TRUE], on = "org_id", n990 := i.n990][is.na(n990), n990 := FALSE]
  orgs <- fread(file.path(PV, "lab-panel/label-round0-orgs.csv"), select = c("ein", "holdout"))
  o[orgs, on = "ein", holdout := i.holdout][is.na(holdout), holdout := FALSE]
  o[, network := sr | shared2 | n990]
  net <- o[network == TRUE]
  cat(sprintf("network organizations: %d of %d (round 0: %d, of which holdout %d; round 1: %d)\n", nrow(net), nrow(o),
              net[round == 0, .N], net[round == 0 & holdout == TRUE, .N], net[round == 1, .N]))
  print(net[, .N, by = .(sr, shared2, n990)])
  k <- key[org_id %in% net$org_id]
  k[, cand := grepl(EXEC, toupper(title_raw)) & !grepl("VICE PRES|\\bVP\\b|\\bSVP\\b|\\bEVP\\b|ASSISTANT|ASST|DEPUTY|PAST PRES|PRESIDENT[- ]ELECT", toupper(title_raw)) |
              role %in% c("CEO", "DUAL", "OFFICER") | ceo | (num(pay) > 0 & (rel > 0 | hrel > 0))]
  cat(sprintf("rows in their filings: %d; candidate rows to relabel: %d; filings %d\n", nrow(k), k[cand == TRUE, .N], uniqueN(k$OBJECTID)))
  fwrite(net, file.path(WS, "network-orgs.csv"))
  fwrite(k[cand == TRUE, .(row_id, org_id, round, taxyr)], file.path(WS, "candidate-rows.csv"))
  saveRDS(k, file.path(WS, "rows.rds"))
}

if ("cases" %in% args) {
  k <- readRDS(file.path(WS, "rows.rds")); net <- fread(file.path(WS, "network-orgs.csv"))
  cols <- c("OBJECTID", "TABLE_ID", "org.name", "ntee_code_clean", "subsection_code", "F9_07_COMP_DTK_COMP_ORG", "F9_07_COMP_DTK_COMP_RLTD",
            "F9_07_COMP_DTK_COMP_OTH", "F9_07_COMP_DTK_AVE_HOUR_WEEK", "F9_07_COMP_DTK_AVE_HOUR_WEEK_RL", "F9_07_COMP_DTK_POS_INDIV_TRUST_X",
            "F9_07_COMP_DTK_POS_INST_TRUST_X", "F9_07_COMP_DTK_POS_OFF_X", "F9_07_COMP_DTK_POS_KEY_EMPL_X", "F9_07_COMP_DTK_POS_HIGH_COMP_X",
            "F9_07_COMP_DTK_POS_FORMER_X")
  cl <- as.data.table(open_dataset(file.path(PV, "lab-panel/classified.parquet")) |> dplyr::filter(OBJECTID %in% !!unique(k$OBJECTID)) |>
                        dplyr::select(dplyr::any_of(cols)) |> dplyr::collect())
  cl <- unique(cl, by = c("OBJECTID", "TABLE_ID"))
  k <- merge(k, cl, by = c("OBJECTID", "TABLE_ID"), all.x = TRUE)
  box <- function(x) ifelse(toupper(trimws(as.character(x))) %in% c("X", "1", "TRUE"), "Y", "-")
  money <- function(x) formatC(round(x), format = "d", big.mark = ",")
  cell <- function(x) gsub("\\|", "/", gsub("[\r\n]+", " ", trimws(fcoalesce(as.character(x), ""))))
  k[, `:=`(own = num(F9_07_COMP_DTK_COMP_ORG), oth = num(F9_07_COMP_DTK_COMP_OTH), h = num(F9_07_COMP_DTK_AVE_HOUR_WEEK),
           ez = grepl("EZ", formtype))]
  k[is.na(own) | (own == 0 & num(pay) > 0), own := num(pay)]; k[h == 0 & num(hrs) > 0, h := num(hrs)]
  k[, show := cand | own > 0 | rel > 0 | toupper(F9_07_COMP_DTK_POS_OFF_X) %in% c("X", "1", "TRUE")]
  # Schedule R Part II related organizations, by filing
  sr <- rbindlist(lapply(list.files(file.path(PV, "schedr"), "^SR-P02.*parquet$", full.names = TRUE), function(f) {
    d <- as.data.table(read_parquet(f, col_select = dplyr::any_of(c("OBJECTID", "SR_02_RLTD_ORG_NAME_L1", "SR_02_RLTD_ORG_CTRL_NAME_L1"))))
    d[OBJECTID %in% k$OBJECTID] }), fill = TRUE)
  srs <- sr[, .(rel = paste(unique(paste0(cell(SR_02_RLTD_ORG_NAME_L1), fifelse(nzchar(cell(SR_02_RLTD_ORG_CTRL_NAME_L1)),
                                                                                  paste0(" [controlled by ", cell(SR_02_RLTD_ORG_CTRL_NAME_L1), "]"), "")))[1:min(.N, 15)], collapse = "; "),
                n = .N), by = OBJECTID]
  sec <- function(oid) {
    d <- k[org_id == oid]; setorder(d, taxyr, row_id)
    md <- c(sprintf("## %s  -  %s", oid, cell(d$org.name[1])), "",
            sprintf("NTEE %s; 501(c)(%s). Filed %d years.", cell(d$ntee_code_clean[1]), cell(d$subsection_code[1]), uniqueN(d$taxyr)), "")
    for (ob in unique(d$OBJECTID)) {
      x <- d[OBJECTID == ob]; s <- srs[OBJECTID == ob]
      md <- c(md, sprintf("### %s  -  tax year %s, form %s", oid, x$taxyr[1], x$formtype[1]), "",
              if (nrow(s)) sprintf("Schedule R related organizations (%d): %s%s", s$n, s$rel, if (s$n > 15) "; ..." else "") else "Schedule R: none listed.", "",
              "| relabel | row_id | name | title (raw) | pay | related pay | other | h/wk | rel h/wk | T | I | O | K | H | F |",
              "|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|")
      y <- x[show == TRUE]
      for (i in seq_len(nrow(y))) { z <- y[i]; b <- function(v) if (z$ez) "-" else box(v)
        md <- c(md, sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s | %s |", if (z$cand) "**yes**" else "", z$row_id,
                            cell(z$person), cell(z$title_raw), money(z$own), money(z$rel), money(z$oth), z$h, z$hrel,
                            b(z$F9_07_COMP_DTK_POS_INDIV_TRUST_X), b(z$F9_07_COMP_DTK_POS_INST_TRUST_X), b(z$F9_07_COMP_DTK_POS_OFF_X),
                            b(z$F9_07_COMP_DTK_POS_KEY_EMPL_X), b(z$F9_07_COMP_DTK_POS_HIGH_COMP_X), b(z$F9_07_COMP_DTK_POS_FORMER_X))) }
      hid <- x[show == FALSE]
      if (nrow(hid)) md <- c(md, "", sprintf("Not shown: %d unpaid board or other rows (%s).", nrow(hid),
                                             paste(head(unique(cell(hid$title_raw)), 6), collapse = ", ")))
      md <- c(md, "")
    }
    md
  }
  sz <- k[show == TRUE, .N, by = org_id][order(org_id)]
  sz[, batch := { b <- 1L; acc <- 0L; out <- integer(.N); for (i in seq_len(.N)) { if (acc > 0 && acc + N[i] > 700) { b <- b + 1L; acc <- 0L }; acc <- acc + N[i]; out[i] <- b }; out }]
  for (b in unique(sz$batch)) {
    o <- sz[batch == b, org_id]
    md <- c(sprintf("# Network relabel: batch %02d (%d organizations, %d rows shown, %d to relabel)", b, length(o), sz[batch == b, sum(N)],
                    k[org_id %in% o & cand == TRUE, .N]), "",
            "Write one CSV line for every row marked **yes** in the relabel column, following `../NETWORK-GUIDE.md`.", "")
    for (oid in o) md <- c(md, sec(oid))
    writeLines(md, file.path(WS, "cases", sprintf("batch-%02d.md", b)), useBytes = TRUE)
  }
  fwrite(sz, file.path(WS, "batches.csv"))
  print(sz[, .(orgs = .N, rows_shown = sum(N)), by = batch][, cand := sapply(batch, function(b) k[org_id %in% sz[batch == b, org_id] & cand == TRUE, .N])][])
}

rd_labels <- function(who) {
  fs <- list.files(file.path(WS, paste0("labels-", who)), "^batch-\\d+\\.csv$", full.names = TRUE)
  x <- rbindlist(lapply(fs, fread, colClasses = "character", fill = TRUE), fill = TRUE)
  x[, `:=`(role = toupper(trimws(role)), board_role = toupper(trimws(fcoalesce(board_role, ""))),
           ceo = toupper(trimws(fcoalesce(ceo, ""))) %in% c("Y", "YES", "TRUE"), ceo_note = tolower(trimws(fcoalesce(ceo_note, ""))),
           net_tag = tolower(trimws(fcoalesce(net_tag, ""))))]
  unique(x, by = "row_id")
}

if ("reconcile" %in% args) {
  cand <- fread(file.path(WS, "candidate-rows.csv")); bt <- fread(file.path(WS, "batches.csv"))
  A <- rd_labels("A"); B <- rd_labels("B")
  # labeler B first applied title rules by script to batches 01-03 and to S041
  # in batch 06; those files were set aside (labels-B-scripted/) and the
  # batches relabeled by judgment
  cat(sprintf("candidates %d; A labeled %d (missing %d); B labeled %d (missing %d)\n", nrow(cand), A[row_id %in% cand$row_id, .N],
              sum(!cand$row_id %in% A$row_id), B[row_id %in% cand$row_id, .N], sum(!cand$row_id %in% B$row_id)))
  m <- merge(cand, A, by = "row_id", all.x = TRUE); m <- merge(m, B, by = "row_id", all.x = TRUE, suffixes = c("_A", "_B"))
  m[, agree := role_A == role_B & ceo_A == ceo_B & net_tag_A == net_tag_B]
  m[is.na(agree), agree := FALSE]
  cat(sprintf("agree on role, ceo and net_tag: %.1f%%; ceo %.1f%%; net_tag %.1f%%; role %.1f%%\n", 100 * mean(m$agree),
              100 * m[, mean(ceo_A == ceo_B, na.rm = TRUE)], 100 * m[, mean(net_tag_A == net_tag_B, na.rm = TRUE)], 100 * m[, mean(role_A == role_B, na.rm = TRUE)]))
  print(dcast(m[, .N, by = .(net_tag_A, net_tag_B)], net_tag_A ~ net_tag_B, fill = 0))
  m[bt, on = "org_id", batch := i.batch]
  fwrite(m, file.path(WS, "compare.csv"))
  q <- m[agree == FALSE]
  for (b in sort(unique(q$batch))) {
    fwrite(q[batch == b, .(row_id, role_A, board_role_A, ceo_A, ceo_note_A, net_tag_A, notes_A, role_B, board_role_B, ceo_B, ceo_note_B, net_tag_B, notes_B)],
           file.path(WS, "adjudication", sprintf("queue-%02d.csv", b)))
  }
  cat("adjudication rows:", nrow(q), "in", uniqueN(q$batch), "batches\n"); print(q[, .N, by = batch][order(batch)])
}

if ("apply" %in% args) {
  m <- fread(file.path(WS, "compare.csv"), colClasses = "character")
  dec <- rbindlist(lapply(list.files(file.path(WS, "adjudication"), "^decided-\\d+\\.csv$", full.names = TRUE), fread, colClasses = "character", fill = TRUE), fill = TRUE)
  fin <- m[agree == "TRUE", .(row_id, role = role_A, board_role = board_role_A, ceo = ceo_A == "TRUE", ceo_note = ceo_note_A, net_tag = net_tag_A, tier = "1: agree")]
  if (nrow(dec)) fin <- rbind(fin, dec[, .(row_id, role = toupper(trimws(role)), board_role = toupper(trimws(fcoalesce(board_role, ""))),
                                           ceo = toupper(trimws(fcoalesce(ceo, ""))) %in% c("Y", "YES", "TRUE"), ceo_note = tolower(trimws(fcoalesce(ceo_note, ""))),
                                           net_tag = tolower(trimws(fcoalesce(net_tag, ""))), tier = "2: adjudicated")])
  fin <- unique(fin, by = "row_id")
  cat(sprintf("final network labels: %d rows (%d agreed, %d adjudicated); candidates without a final label: %d\n", nrow(fin),
              fin[tier == "1: agree", .N], fin[tier != "1: agree", .N], sum(!m$row_id %in% fin$row_id)))
  fwrite(fin, file.path(WS, "network-labels.csv"))
  # consensus-network.csv per round: the old consensus with network rows replaced and a net_tag column
  for (R in 0:1) {
    KEYD <- file.path(PV, sprintf("round%d", R))
    cs <- fread(file.path(KEYD, "consensus.csv"), colClasses = list(character = c("board_role", "ceo_note")))
    cs[, ceo := toupper(as.character(ceo)) %in% c("TRUE", "Y")]
    old <- copy(cs)
    cs[, net_tag := ""]
    # rows a human decided (tier 3) or a human policy relabeled (tier 4) keep
    # their role and CEO label; they take only the network tag
    keep <- cs[grepl("^[34]", tier), row_id]
    cs[fin[!row_id %in% keep], on = "row_id", `:=`(role = i.role, board_role = i.board_role, ceo = i.ceo, ceo_note = i.ceo_note, net_tag = i.net_tag, tier = paste0("N", i.tier))]
    cs[fin[row_id %in% keep], on = "row_id", net_tag := i.net_tag]
    ch <- merge(old[, .(row_id, ceo0 = ceo, role0 = role)], cs[, .(row_id, ceo, role)], by = "row_id")
    cat(sprintf("round %d: rows relabeled %d; ceo flips %d (to Y %d, to blank %d); role changes %d\n", R, cs[row_id %in% fin$row_id, .N],
                ch[ceo0 != ceo, .N], ch[!ceo0 & ceo, .N], ch[ceo0 & !ceo, .N], ch[role0 != role, .N]))
    fwrite(cs, file.path(KEYD, "consensus-network.csv"))
  }
}

# ---- consistency: the years the candidate filter left out (F-058) -------------------
# A person who is CEO or tagged in a relabeled year was sometimes left
# unlabeled in other years (their row did not pass the candidate filter that
# year). An adjudicator saw each such person's whole timeline and decided
# those rows (consistency/decided-*.csv), and flagged already-decided rows
# that contradict the person's other years (consistency/flags-*.csv). Both
# are applied to round{0,1}/consensus-network.csv; human (tier 3) and policy
# (tier 4) rows keep their role and CEO label, as in apply.
if ("consistency" %in% args) {
  CD <- file.path(WS, "consistency")   # run after apply: apply rewrites consensus-network.csv
  dec <- rbindlist(lapply(list.files(CD, "^decided-.*csv$", full.names = TRUE), fread, colClasses = "character"))
  flg <- rbindlist(lapply(list.files(CD, "^flags-.*csv$", full.names = TRUE), fread, colClasses = "character"))
  flg <- flg[, .(row_id, role = proposed_role, ceo = proposed_ceo, net_tag = proposed_net_tag,
                 board_role = fifelse(grepl("CHAIR", reason), "CHAIR", NA_character_),
                 ceo_note = fifelse(grepl("outgoing", reason), "outgoing", NA_character_))]
  dec <- rbind(dec[, .(row_id, role, board_role, ceo, ceo_note, net_tag, src = "decided")], flg[, src := "flag"], fill = TRUE)
  dec <- dec[!duplicated(row_id, fromLast = TRUE)]
  for (R in 0:1) {
    f  <- file.path(PV, sprintf("round%d/consensus-network.csv", R))
    cs <- fread(f, colClasses = "character")
    old <- copy(cs)
    d  <- dec[row_id %in% cs$row_id]
    keep <- cs[grepl("^[34]", tier), row_id]
    d[, ceo := fifelse(ceo %in% c("Y", "TRUE"), "TRUE", "FALSE")]
    cs[d[!row_id %in% keep], on = "row_id", `:=`(role = i.role, ceo = i.ceo, net_tag = fcoalesce(i.net_tag, ""),
        board_role = fifelse(is.na(i.board_role), board_role, i.board_role),
        ceo_note = fifelse(is.na(i.ceo_note), ceo_note, i.ceo_note), tier = "N3: consistency")]
    cs[d[row_id %in% keep], on = "row_id", net_tag := fcoalesce(i.net_tag, "")]
    m <- merge(old[, .(row_id, ceo0 = ceo, role0 = role, tag0 = net_tag)], cs[, .(row_id, ceo, role, net_tag)], by = "row_id")
    cat(sprintf("round %d: rows decided %d; ceo flips %d (to Y %d); role changes %d; tag changes %d\n", R, nrow(d),
                m[ceo0 != ceo, .N], m[ceo0 != ceo & ceo == "TRUE", .N], m[role0 != role, .N], m[tag0 != net_tag, .N]))
    fwrite(cs, f)
  }
}
