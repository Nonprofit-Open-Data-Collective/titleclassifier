# Round-1 tier 3/4: the human policy decisions of 2026-12-14.
#
# Settles the rows the adjudicators left open and relabels settled rows the
# decisions change. Writes round1-labeling/adjudication/human-decisions.csv,
# which `LAB_ROUND=1 39-round0-compare.R assemble` applies last: open rows get
# tier "3: human", settled rows changed by policy get tier "4: policy".
#
# Decisions (on top of the round-0 rules A-E in 41-round0-human.R):
#   U  Membership organizations (union locals, veterans posts, lodges, fairs):
#      a paid secretary, treasurer, financial secretary, adjutant or business
#      manager who runs the organization beside an unpaid or stipended president
#      is the CEO; the president is BOARD CHAIR. (Applied to every filing with a
#      row the adjudicators tagged [U]; the paid officer with the most pay, then
#      hours, gets the seat.)
#   S  S072 2023-24: the system COO, the only executive listed, is the CEO.
#   P  Parent-system executives with a board seat at a subsidiary are DUAL, even
#      when the parent pays them ("as much power as the local CEO").
#   T  Paid staff with the trustee box are DUAL (staff can sit on the board).
#      Applied to board MEMBERs paid by the filer at 20+ h/wk; board officers on
#      stipends stay BOARD.
#   F  Former board officers listed only for continuing pay are board MEMBERs,
#      not their old office.
#
#   Rscript data-raw/partvii-validation/45-round1-human.R

suppressMessages(library(data.table))
PARTVII <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
WS   <- file.path(PARTVII, "round1-labeling")
KEYD <- file.path(PARTVII, "round1")

key <- fread(file.path(KEYD, "row-key.csv"))
t1  <- fread(file.path(KEYD, "tier1-compare.csv"), colClasses = list(character = c("board_A", "board_B")))
dec <- rbindlist(lapply(list.files(file.path(WS, "adjudication"), "^decided-\\d+\\.csv$", full.names = TRUE),
                        fread, colClasses = "character"), fill = TRUE)
dec[, `:=`(ceo = toupper(trimws(ceo)) %in% c("Y", "YES", "TRUE"),
           resolved = tolower(trimws(resolved)) %in% c("y", "yes", "true"))]

# labels before tier 3: tier 1, overwritten by tier 2
x <- t1[, .(row_id, OBJECTID, role = role_A, board_role = fcoalesce(board_A, ""), ceo = ceo_A, ceo_note = fcoalesce(note_A, ""))]
x[dec, on = "row_id", `:=`(role = toupper(trimws(i.role)), board_role = toupper(trimws(fcoalesce(i.board_role, ""))),
                           ceo = i.ceo, ceo_note = fcoalesce(i.ceo_note, ""), open = !i.resolved, adj_note = i.notes)]
x[is.na(open), open := FALSE]
x[key, on = "row_id", `:=`(org_id = i.org_id, taxyr = i.taxyr, TABLE_ID = i.TABLE_ID, person = i.person,
                           title = toupper(i.title_raw), pay = i.pay, hrs = i.hrs)]
pp <- as.data.table(arrow::read_parquet(file.path(PARTVII, "lab-panel", "people.parquet"),
                                        col_select = c("OBJECTID", "TABLE_ID", "trustee.x", "officer.x")))
x[pp, on = c("OBJECTID", "TABLE_ID"), `:=`(trustee = i.trustee.x %in% 1, officer = i.officer.x %in% 1)]
orig <- copy(x)
why <- character(nrow(x))
set_why <- function(i, w) why[i] <<- ifelse(nzchar(why[i]), paste(why[i], w, sep = "; "), w)

# ---- U: paid officer of a membership organization is the CEO ----------------

x[, u := open & grepl("^\\s*\\[U\\]", fcoalesce(adj_note, ""))]
off_re  <- "SECRETARY|TREASURER|TEASURER|FINANCE|\\bFIN\\b|FIN[-.]|ADJUTANT|BUSINESS MANAGER|BUSINESS AGENT|\\bSEC\\b|\\bTREAS"
pres_re <- "PRESIDENT|COMMANDER|CHAIR|PRESIDING"
x[, cand := grepl(off_re, title) & !grepl(pres_re, title) & !grepl("FORMER|PAST|ASST|ASSISTANT|RECORDING", title) &
             pay > 0 & (hrs >= 20 | pay >= 10000)]
# the filings U covers: every filing of an organization with a [U] row, plus
# U_EXTRA (organizations found by the scan below and reviewed by hand)
U_EXTRA <- c("S030")   # CWA mailers local: paid sec-treas beside a few-hours president (reviewed 2026-12-14)
u_orgs  <- union(x[u == TRUE, unique(org_id)], U_EXTRA)
pres_pay <- x[grepl(pres_re, title) & !grepl("VICE|PAST|FORMER|ELECT", title), .(pres_pay = max(pay)), by = OBJECTID]
x[, pres_pay := pres_pay[x, on = "OBJECTID", x.pres_pay]][is.na(pres_pay), pres_pay := 0]
x[, u_case := cand & pay > 2 * pres_pay]
for (ob in x[org_id %in% u_orgs & u_case == TRUE, unique(OBJECTID)]) {
  cand <- x[OBJECTID == ob & u_case == TRUE][order(-pay, -hrs)]
  i <- which(x$row_id == cand$row_id[1])
  x[i, `:=`(role = fifelse(trustee, "DUAL", "CEO"), ceo = TRUE, ceo_note = "")]
  x[i, board_role := fifelse(role == "DUAL", fifelse(board_role == "", "MEMBER", board_role), "")]
  set_why(i, "U: paid officer runs the organization")
  # a second paid officer (a hand-over year) is the outgoing or incoming one
  if (nrow(cand) > 1) {
    k <- which(x$row_id %in% cand$row_id[-1])
    x[k, `:=`(role = fifelse(trustee, "DUAL", "CEO"), ceo = TRUE, ceo_note = "outgoing")]
    x[k, board_role := fifelse(role == "DUAL", fifelse(board_role == "", "MEMBER", board_role), "")]
    set_why(k, "U: paid officer in a hand-over year")
  }
  # the president (or anyone else holding the seat) steps down to the board
  j <- which(x$OBJECTID == ob & x$ceo & !x$row_id %in% cand$row_id)
  if (length(j)) {
    x[j, `:=`(role = "BOARD", board_role = fifelse(board_role %in% c("", "MEMBER") & grepl(pres_re, title), "CHAIR",
                                                   fifelse(board_role == "", "MEMBER", board_role)),
              ceo = FALSE, ceo_note = "")]
    set_why(j, "U: president presides; the paid officer is the CEO")
  }
}
cat("U-pattern filings elsewhere (reviewed 2026-12-14: charities with a finance officer, or a paid president; not membership cases):\n")
print(x[!org_id %in% u_orgs & u_case == TRUE, .(filings = uniqueN(OBJECTID), example = title[1], pay = max(pay)), by = org_id])

# ---- S: S072 2023-24 system COO -------------------------------------------------
i <- which(x$row_id %in% c("S072-2023-001", "S072-2024-001"))
x[i, `:=`(role = "DUAL", board_role = fifelse(board_role == "", "MEMBER", board_role), ceo = TRUE, ceo_note = "")]
set_why(i, "S: the only executive listed is the CEO")

# ---- R: parent-system CEO where both labelers left the filing with no CEO --------
# (found by a scan of no-CEO filings for an executive title; the filer lists no
# head of its own, so the system or market CEO holds the seat)
pr <- data.table(row_id = c("S184-2015-011", "S184-2015-010", "S184-2020-002", "S184-2023-003",
                            "S184-2024-003", "S184-2024-004", "S191-2019-006"),
                 note   = c("outgoing", "", "", "", "", "outgoing", ""))
i <- match(pr$row_id, x$row_id)
x[i, `:=`(role = fifelse(trustee, "DUAL", "CEO"), ceo = TRUE, ceo_note = pr$note)]
x[i, board_role := fifelse(role == "DUAL", fifelse(board_role == "", "MEMBER", board_role), "")]
set_why(i, "R: parent-system CEO, no local head listed")

# ---- P: parent-system executives on the subsidiary board are DUAL ---------------
exec_re <- "\\b(CEO|CFO|COO|CIO|CNO|CMO|CHIEF|EVP|SVP|EXECUTIVE VICE|SENIOR VICE|EXECUTIVE DIRECTOR|ADMINISTRATOR|PRESIDENT AND CEO)\\b"
med_re  <- "CHIEF OF STAFF|CHIEF OF MEDICAL|MEDICAL STAFF|CHIEF OF (SURGERY|MEDICINE|EMERGENCY)"
i <- which(x$role == "BOARD" & x$trustee & grepl(exec_re, x$title) & !grepl(med_re, x$title) &
           !grepl("FORMER|PAST|RETIRED", x$title))
x[i, role := "DUAL"]; set_why(i, "P: executive (of the filer or its system) with a board seat")

# ---- T: paid staff with the trustee box are DUAL --------------------------------
i <- which(x$role == "BOARD" & x$trustee & x$board_role %in% c("", "MEMBER") & x$pay > 0 & x$hrs >= 20)
x[i, `:=`(role = "DUAL", board_role = "MEMBER")]; set_why(i, "T: paid staff with a board seat")

# ---- F: former board officers are MEMBERs ----------------------------------------
i <- which(x$role %in% c("BOARD", "DUAL") & !x$board_role %in% c("", "MEMBER") &
           grepl("\\b(FORMER|EX|PAST)\\b|EX-", x$title) & !grepl("IMMEDIATE PAST|PAST PRESIDENT AND|PRESIDENT ELECT|EX[- ]?OFFICIO|&EX", x$title))
x[i, board_role := "MEMBER"]; set_why(i, "F: former board officer")

# ---- write the changed rows --------------------------------------------------
x[, why := why]
ch <- x[, changed := role != orig$role | board_role != orig$board_role | ceo != orig$ceo | ceo_note != orig$ceo_note]
out <- x[changed | open, .(row_id, role, board_role, ceo = fifelse(ceo, "Y", ""), ceo_note,
                           tier = fifelse(open, "3: human", "4: policy"), notes = why)]
# open rows the decisions do not touch keep the adjudicator's best label, now settled
out[notes == "", notes := "human: adjudicator's label accepted"]
fwrite(out, file.path(WS, "adjudication", "human-decisions.csv"))
cat("rows written:", nrow(out), "\n"); print(out[, .N, by = .(tier, rule = sub(":.*", "", notes))])
cat("\nU filings:\n"); print(x[org_id %in% u_orgs & (ceo | u_case), .(row_id, person, title, pay, hrs, role, board_role, ceo)])
cat("\nP and T rows by org:\n"); print(x[grepl("^(P|T):", why) | grepl("; (P|T):", why), .N, by = .(org_id, rule = substr(why, 1, 1))][order(-N)])
cat("\nF rows:\n"); print(x[grepl("F:", why), .(row_id, title, board_role = orig$board_role[match(row_id, orig$row_id)])])
