# Round-0 tier 3: the human policy decisions (FINDINGS.md F-042, 2026-12-13).
#
# Settles the 133 rows the adjudicator left open, and relabels settled rows that
# the revised CEO rule (A3, below) changes. Writes
# round0-labeling/adjudication/human-decisions.csv, which
# 39-round0-compare.R assemble applies last: queue rows get tier "3: human",
# settled rows changed by policy get tier "4: policy".
#
# Decisions:
#   A  CEO by title, not hours. A person titled CEO, President & CEO or executive
#      director is the CEO whatever their pay or hours, when no one else in the
#      filing is the CEO (not the head of another organization, rule 8, nor a
#      branch or function ED). A treasurer, secretary or VP is not made CEO by
#      hours or pay; where the labels did that, the president is the CEO.
#      ("For small nonprofits the founder / CEO often are unpaid ... the VP &
#      Treasurer is getting paid because they are probably running the books.")
#   B  Subsidiary head vs system CEO (R142): the filing org's own head is CEO.
#   C  Artistic director beside a managing director (R067): co-CEOs.
#   D  Board roles: president-elect = VICE CHAIR; a president listed beside a
#      separate chairperson = MEMBER; otherwise the adjudicator's defaults.
#   E  Paid job vs board seat: the adjudicator's defaults.
#
#   Rscript data-raw/partvii-validation/41-round0-human.R

suppressMessages(library(data.table))
PARTVII <- Sys.getenv("PARTVII_DIR", "C:/Users/jdlec/Documents/PARTVII")
WS   <- file.path(PARTVII, "round0-labeling")
KEYD <- file.path(PARTVII, "round0")

key <- fread(file.path(KEYD, "row-key.csv"))
t1  <- fread(file.path(KEYD, "tier1-compare.csv"), colClasses = list(character = c("board_A", "board_B")))
dec <- rbindlist(lapply(list.files(file.path(WS, "adjudication"), "^decided-\\d+\\.csv$", full.names = TRUE),
                        fread, colClasses = "character"), fill = TRUE)
dec[, `:=`(ceo = toupper(trimws(ceo)) %in% c("Y", "YES", "TRUE"),
           resolved = tolower(trimws(resolved)) %in% c("y", "yes", "true"))]

# labels before tier 3: tier 1, overwritten by tier 2
x <- t1[, .(row_id, OBJECTID, role = role_A, board_role = fcoalesce(board_A, ""), ceo = ceo_A, ceo_note = fcoalesce(note_A, ""))]
x[dec, on = "row_id", `:=`(role = toupper(trimws(i.role)), board_role = toupper(trimws(fcoalesce(i.board_role, ""))),
                           ceo = i.ceo, ceo_note = fcoalesce(i.ceo_note, ""))]
x[key, on = "row_id", `:=`(org_id = i.org_id, taxyr = i.taxyr, title = toupper(i.title_raw), pay = i.pay, hrs = i.hrs)]
open <- dec[resolved == FALSE, row_id]
x[, `:=`(src = fifelse(row_id %in% open, "queue", ""), why = "")]

set_row <- function(ids, v_role, v_board, v_ceo, v_why, v_note = "") {
  stopifnot(all(ids %in% x$row_id))
  x[row_id %in% ids, `:=`(role = v_role, board_role = v_board, ceo = v_ceo, ceo_note = v_note, why = v_why,
                          src = fifelse(src == "queue", "queue", "policy"))]
}
pres_rows <- function(org, yrs) x[org_id == org & taxyr %in% yrs & grepl("PRESIDENT", title) &
                                    !grepl("VICE|ELECT", title), row_id]

# ---- A: queue rows -----------------------------------------------------------
# R093: VP & treasurer at 30 h is not the CEO; the president is, for the whole run
set_row(x[org_id == "R093" & src == "queue", row_id], "BOARD", "VICE CHAIR", FALSE, "A: VP & treasurer, not CEO by hours")
set_row(pres_rows("R093", 2010:2024), "DUAL", "CHAIR", TRUE, "A: president leads; the VP's hours do not make her CEO")
# R050: paid 40 h treasurer keeps the books; the president is CEO, as in 2015-16 and 2022-24
set_row(x[org_id == "R050" & src == "queue", row_id], "DUAL", "TREASURER", FALSE, "A: paid treasurer, not CEO")
set_row(pres_rows("R050", 2017:2021), "DUAL", "CHAIR", TRUE, "A: president leads, as in the years around")
# R129: paid 30 h secretary/treasurer; the president (CEO 2015-21) stays CEO
set_row(x[org_id == "R129" & taxyr == 2024 & src == "queue", row_id], "DUAL", "TREASURER", FALSE, "A: paid treasurer, not CEO")
set_row(x[org_id == "R129" & taxyr %in% 2022:2023 & src == "queue", row_id], "DUAL", "SECRETARY TREASURER", FALSE, "A: paid secretary/treasurer, not CEO")
set_row(pres_rows("R129", 2022:2024), "DUAL", "CHAIR", TRUE, "A: president leads, as in 2015-21")
# R170: no executive title: a board member, no CEO
set_row(x[org_id == "R170" & src == "queue", row_id], "BOARD", "MEMBER", FALSE, "A: no executive title")
# R019 2024: former ED a year after the successor started: no CEO flag
set_row(x[org_id == "R019" & src == "queue", row_id], "DUAL", "MEMBER", FALSE, "A: former ED, successor in place")
# R059, R192: titled ED / CEO, unpaid, few hours: CEO
set_row(x[org_id == "R059" & src == "queue", row_id], "DUAL", "MEMBER", TRUE, "A: titled executive director")
set_row(x[org_id == "R192" & src == "queue", row_id], "DUAL", "CHAIR", TRUE, "A: titled CEO")
# R052, R147 (titled ED), R167 (president, CEO in the years before), R174 (no
# executive title, president in the filing): the adjudicator's defaults stand

# ---- A: settled rows the title rule changes -----------------------------------
exec_title <- function(t) grepl("\\bCEO\\b|CHIEF EXEC|EXEC(UTIVE|\\.)? ?DIR|^EX DIR", t) &
  !grepl("FORMER|PAST|ASST|ASSISTANT|DEPUTY|ASSOC|VICE|\\bVP\\b|\\bOF\\b|CFO|COO|, [A-Z]+$|- [A-Z]+$", t)
cand <- x[src == "" & ceo == FALSE & exec_title(title)]
has_ceo <- x[ceo == TRUE, unique(OBJECTID)]
cand <- cand[!OBJECTID %in% has_ceo & org_id != "R142"]          # B: R142 is decided below
# R051 2022: the board president is titled "President & CEO" beside an ED who is
# the CEO in 2020-21 and 2023-24; the 2022 list omits the ED. Keep him CHAIR.
cand <- cand[org_id != "R051"]
for (i in seq_len(nrow(cand))) {
  r <- cand[i]
  set_row(r$row_id, fifelse(r$role %in% c("BOARD", "DUAL"), "DUAL", "CEO"),
          fifelse(r$role %in% c("BOARD", "DUAL"), r$board_role, ""), TRUE, "A: titled CEO / ED, no other CEO")
}

# ---- B, C, E: the adjudicator's defaults -------------------------------------
# ---- D: board roles -----------------------------------------------------------
set_row(x[org_id == "R067" & src == "queue" & grepl("ELECT|PRESIDENT EL", title), row_id], "BOARD", "VICE CHAIR", FALSE,
        "D: president-elect = VICE CHAIR")
set_row(x[org_id == "R034" & src == "queue", row_id], "BOARD", "MEMBER", FALSE, "D: president beside a separate chairperson")

# ---- write ------------------------------------------------------------------
x[src == "queue" & why == "", why := "adjudicator default accepted"]
out <- x[src != "", .(row_id, role, board_role, ceo = fifelse(ceo, "Y", "N"), ceo_note, tier = fifelse(src == "queue", "3: human", "4: policy"),
                      notes = why)]
stopifnot(length(open) == x[src == "queue", .N])
fwrite(out, file.path(WS, "adjudication", "human-decisions.csv"))
cat(sprintf("human decisions: %d queue rows, %d settled rows relabeled by policy\n", out[tier == "3: human", .N], out[tier == "4: policy", .N]))
print(x[src == "policy", .(row_id, title = substr(title, 1, 30), pay, hrs, role, board_role, ceo, why)], nrows = 100)
