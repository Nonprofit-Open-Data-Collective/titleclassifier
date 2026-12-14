# Round-0: part-time leadership flags per filing, from the final labels.
#
# Flags (one row per filing, OBJECTID):
#   ceo_part_time    a labeled CEO works under 35 h/wk and is not the top paid
#                    person in the filing (paid > 0 and >= everyone else).
#                    With co-CEOs or a transition, every CEO must qualify.
#   volunteer_org    the staff are mostly unpaid and most board seats work
#                    under 20 h/wk. Staff = listed people with no board seat,
#                    other than the top position; with no staff listed, it
#                    requires that no one but the top position is paid. (Part VII
#                    lists few staff; the Part I employee count would be better.)
#   pt_leader        the top position (the CEO; else the board chair) works
#                    part-time in a volunteer org, or ceo_part_time.
#   board_part_time  no one with a board seat (BOARD or DUAL), the CEO
#                    excepted, works over 20 h/wk.
#   board_part_time_all   the same, counting a CEO who holds a board seat.
#
# Hours are this organization's hours (h/wk); pay is reportable pay from this
# organization. A person listed twice in one filing counts once, with the
# maximum of their hours and pay.
#
# Writes PARTVII_DIR/round0/filing-flags.csv and
# panel-results/round0-flags.csv (rates, and model 0 by flag, folds only).
#
#   Rscript data-raw/partvii-validation/42-round0-flags.R

suppressMessages(library(data.table))
source("data-raw/partvii-validation/lab-eval-helpers.R")
PARTVII <- Sys.getenv("PARTVII_DIR", "C:/Users/jdlec/Documents/PARTVII")
KEYD <- file.path(PARTVII, "round0")
LAB  <- file.path(PARTVII, "lab-panel")
OUT  <- "data-raw/partvii-validation/panel-results"

cs <- fread(file.path(KEYD, "consensus.csv"))
rk <- fread(file.path(KEYD, "row-key.csv"))[, .(row_id, pay, hrs)]
cs <- rk[cs, on = "row_id"]
cs[, `:=`(pay = fcoalesce(as.numeric(pay), 0), hrs = fcoalesce(as.numeric(hrs), 0), pkey = lab_norm(person))]

# one row per person within a filing
pp <- cs[, .(org_id = org_id[1], ein = ein[1], taxyr = taxyr[1], pay = max(pay), hrs = max(hrs), ceo = any(ceo),
             seat = any(role %in% c("BOARD", "DUAL")), chair = any(board_role == "CHAIR")),
         by = .(OBJECTID, pkey)]

fl <- pp[, {
  n_ceo <- sum(ceo)
  others_max_pay <- function(i) if (length(pay[-i])) max(pay[-i]) else 0
  ceo_i <- which(ceo)
  ceo_pt <- n_ceo > 0 && all(vapply(ceo_i, function(i) hrs[i] < 35 && !(pay[i] > 0 && pay[i] >= others_max_pay(i)), TRUE))
  top <- if (n_ceo > 0) ceo_i[which.max(hrs[ceo_i])] else if (any(chair)) which(chair)[1] else NA_integer_
  rest <- if (is.na(top)) seq_len(.N) else setdiff(seq_len(.N), top)
  seats <- which(seat)
  staff <- setdiff(which(!seat), top)
  unpaid_staff <- if (length(staff)) mean(pay[staff] == 0) > 0.5 else all(pay[rest] == 0)
  vol <- unpaid_staff && length(seats) > 0 && mean(hrs[seats] < 20) > 0.5
  bpt <- !any(hrs[seat & !ceo] > 20)
  bpt_all <- !any(hrs[seat] > 20)
  .(org_id = org_id[1], ein = ein[1], taxyr = taxyr[1], persons = .N, n_ceo = n_ceo,
    top_hrs = if (is.na(top)) NA_real_ else hrs[top], top_pay = if (is.na(top)) NA_real_ else pay[top],
    ceo_part_time = ceo_pt, volunteer_org = vol,
    pt_leader = ceo_pt || (vol && !is.na(top) && hrs[top] < 35),
    board_part_time = bpt, board_part_time_all = bpt_all)
}, by = OBJECTID]
setorder(fl, org_id, taxyr)
fwrite(fl, file.path(KEYD, "filing-flags.csv"))

# ---- rates, and model 0 by flag (folds only, as 40-round0-score.R) ----------
orgs <- fread(file.path(LAB, "label-round0-orgs.csv"))
fl[orgs, on = "ein", holdout := i.holdout]
err <- fread(file.path(KEYD, "model0-errors.csv"))
ff <- fl[holdout == FALSE]
ff[unique(err[, .(OBJECTID, err)]), on = "OBJECTID", err := i.err]
ff[is.na(err), err := "right"]  # model0-errors.csv lists only the error filings
ff[, regime := fifelse(n_ceo > 0, "has CEO", "no CEO")]

flags <- c("ceo_part_time", "volunteer_org", "pt_leader", "board_part_time", "board_part_time_all")
tab <- rbindlist(lapply(flags, function(f) {
  ff[, value := get(f)]
  ff[, .(flag = f, filings = .N, orgs = uniqueN(org_id), ceo_right = round(100 * mean(err %in% c("right", "right: none")), 1),
         swap = sum(err == "swap"), miss = sum(err == "miss"), extra = sum(err == "extra"),
         board_run = sum(err == "CEO in board-run")), by = .(value, regime)]
}))
setorder(tab, flag, regime, value)
fwrite(tab, file.path(OUT, "round0-flags.csv"))

cat(sprintf("filings %d (all 200 orgs); folds %d\n\n", nrow(fl), nrow(ff)))
cat("flag rates, all filings:\n")
print(fl[, lapply(.SD, function(v) round(100 * mean(v), 1)), .SDcols = flags])
cat("\nflag rates among filings with a labeled CEO:\n")
print(fl[n_ceo > 0, lapply(.SD, function(v) round(100 * mean(v), 1)), .SDcols = flags])
cat("\nmodel 0 CEO right by flag (folds):\n")
print(tab, nrows = 100)

# ---- step 09's own flags (org.*.parttime, org.volunteer) against the labels ----
# Reruns resolve_roles() on the round-0 filings from the lab panel's step-08
# output, so the flags come from step 09's roles, not the labels.
suppressMessages({ library(arrow); devtools::load_all(".", quiet = TRUE) })
S09 <- c("role.position", "role.final", "role.board", "role.ceo", "role.source", "role.method",
         "role.primary", "org.leadership", "org.type", "org.type.source")
cl <- as.data.frame(open_dataset(file.path(LAB, "classified.parquet")) |>
                      dplyr::filter(OBJECTID %in% !!unique(fl$OBJECTID)) |> dplyr::collect())
old_final <- cl$role.final
r9 <- resolve_roles(cl[, setdiff(names(cl), S09)])
cat(sprintf("\nstep 09 rerun on %d rows: role.final unchanged on %.2f%%\n", nrow(r9), 100 * mean(r9$role.final == old_final, na.rm = TRUE)))
mf <- unique(as.data.table(r9)[, .(OBJECTID, m_ceo_pt = org.ceo.parttime, m_vol = org.volunteer,
                                    m_lead_pt = org.leader.parttime, m_board_pt = org.board.parttime)])
cmp <- merge(fl, mf, by = "OBJECTID")
agree <- data.table(
  flag = c("ceo_part_time", "volunteer_org", "pt_leader", "board_part_time"),
  label_rate = round(100 * c(mean(cmp$ceo_part_time), mean(cmp$volunteer_org), mean(cmp$pt_leader), mean(cmp$board_part_time)), 1),
  step09_rate = round(100 * c(mean(cmp$m_ceo_pt), mean(cmp$m_vol), mean(cmp$m_lead_pt), mean(cmp$m_board_pt)), 1),
  agree = round(100 * c(mean(cmp$ceo_part_time == cmp$m_ceo_pt), mean(cmp$volunteer_org == cmp$m_vol),
                        mean(cmp$pt_leader == cmp$m_lead_pt), mean(cmp$board_part_time == cmp$m_board_pt)), 1))
fwrite(agree, file.path(OUT, "round0-flags-step09.csv"))
cat(sprintf("step 09 flags vs label flags, %d filings (all 200 orgs):\n", nrow(cmp))); print(agree)
