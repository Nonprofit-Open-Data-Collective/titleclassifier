# 51-network-features.R: network features for the low-confidence CEO filings (F-055)
#
#   Rscript data-raw/partvii-validation/51-network-features.R resolve   # step 09 on rounds 0 and 1, with labels
#   Rscript data-raw/partvii-validation/51-network-features.R build     # filing and person features
#   Rscript data-raw/partvii-validation/51-network-features.R probe     # do they separate right from wrong?
#
# Two tiers of features.
#   A. Every year (2010-2024), from the filing itself and Schedule R Part II;
#      a package could compute these:
#      - shared pay: the share of the roster's pay that comes from related
#        organizations (Part VII column E), overall, for paid people and for
#        the board;
#      - shared people: people with related-organization pay or hours, as a
#        count and a share of the paid people and of the board;
#      - position: Schedule R Part II related organizations listed, how many
#        the filer controls (column g, "controlled entity") and how many name
#        the filer as their direct controlling entity (column f) - a parent
#        lists its subsidiaries with itself as controller; a subsidiary lists
#        its parent as a related org with an outside controller.
#      Per person: related pay share, related hours, and the person's rank
#        on related pay.
#   B. 2022-23 only, from the networked990 pilot (48-networked990-pilot.R,
#      a two-hop build, not national): constellation role (apex, member,
#      intermediate, peer, singleton), members, controllers, supporting-org
#      type, governance of the filer's ties (binding control, shared trustees
#      and officers), and per person: an executive at another member (sys_exec),
#      the top executive there (sys_top) or at the apex (apex_top), and a home
#      organization elsewhere in the set.
#
# Labels: rounds 0 and 1, development organizations (holdout left out).
# Outputs: PARTVII/net-features/{people,filings}.rds;
#   panel-results/eval-network-features-*.csv.

suppressMessages({ library(data.table); library(arrow) })
options(width = 200)
args <- commandArgs(trailingOnly = TRUE)
PV  <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
OUT <- Sys.getenv("NET_OUT", file.path(PV, "net-features")); dir.create(OUT, showWarnings = FALSE)   # NET_OUT: another output folder
RES <- "data-raw/partvii-validation/panel-results"
num <- function(x) { x <- suppressWarnings(as.numeric(x)); x[is.na(x)] <- 0; x }
nm  <- function(x) gsub("[^A-Z0-9]", "", toupper(gsub("\\b(INC|INCORPORATED|THE|OF|CORP|CORPORATION|FOUNDATION|FDN)\\b", "", toupper(x))))

if ("resolve" %in% args) {
  suppressMessages(devtools::load_all(quiet = TRUE))
  sr <- rbindlist(lapply(list.files(file.path(PV, "schedr"), "^SR-P02.*parquet$", full.names = TRUE), function(f)
    as.data.table(read_parquet(f, col_select = c("ORG_EIN", "TAX_YEAR", "SR_02_RLTD_ORG_EIN")))))
  sr[, `:=`(taxyr = as.integer(TAX_YEAR), rel = gsub("\\D", "", SR_02_RLTD_ORG_EIN))]
  ties <- unique(rbind(sr[, .(e9 = ORG_EIN, taxyr)], sr[, .(e9 = rel, taxyr)]))[, tie := 1]
  fn <- fread(file.path(PV, "n990-pilot/filing-network.csv"))
  for (R in 0:1) {
    rk <- fread(file.path(PV, sprintf("round%d/row-key.csv", R)))
    cs <- fread(file.path(PV, sprintf("round%d/%s", R, Sys.getenv("LABELS_FILE", "consensus.csv"))))
    rk[cs, on = "row_id", l := toupper(as.character(i.ceo)) %in% c("Y", "TRUE")]
    org <- fread(file.path(PV, sprintf("lab-panel/label-round%d-orgs.csv", R)), select = c("ein", "holdout"))
    rk <- rk[org, on = "ein", nomatch = 0][holdout == FALSE]
    cls <- as.data.table(open_dataset(file.path(PV, "lab-panel/classified.parquet")) |>
                           dplyr::filter(OBJECTID %in% unique(rk$OBJECTID)) |> dplyr::collect())
    drop <- grep("^(role\\.|org\\.leadership|org\\.ceo\\.|org\\.volunteer|org\\.leader\\.parttime|org\\.board\\.parttime|org\\.network\\.|diag\\.)", names(cls), value = TRUE)
    cls[, (drop) := NULL]
    fk <- unique(rk[, .(OBJECTID, e9 = gsub("\\D", "", ein), taxyr)])[ties, on = c("e9", "taxyr"), tie := i.tie]
    cls[fk, on = "OBJECTID", network.x := fifelse(is.na(i.tie), 0, 1)]
    cls[fn, on = "OBJECTID", network.role := i.net_role]
    r <- as.data.table(resolve_roles(as.data.frame(cls), diagnostics = TRUE))
    lp <- merge(r[, .(OBJECTID, TABLE_ID, person.id)], rk[, .(OBJECTID, TABLE_ID, l, org_id, ein)],
                by = c("OBJECTID", "TABLE_ID"))[, .(l = any(l), org_id = org_id[1], ein = ein[1]), by = .(OBJECTID, person.id)]
    r[lp, on = c("OBJECTID", "person.id"), `:=`(l = i.l, org_id = i.org_id, lab_ein = i.ein)]
    r[, round := R]
    saveRDS(r, file.path(OUT, sprintf("resolved-round%d.rds", R)))
    cat("round", R, ":", uniqueN(r$OBJECTID), "filings\n")
  }
}

if ("build" %in% args) {
  r <- rbindlist(lapply(0:1, function(R) readRDS(file.path(OUT, sprintf("resolved-round%d.rds", R)))), fill = TRUE)
  r <- r[!is.na(org_id)]
  # one row per person: the primary row carries role.final; pay and hours summed over the person's rows
  r[, `:=`(own = num(dtk.comp) + num(dtk.comp.oth), rel = num(dtk.comp.rltd), hrs = num(tot.hours), hrel = num(dtk.hours.rltd))]
  p <- r[, .(org_id = org_id[1], ein = lab_ein[1], taxyr = as.integer(taxyr[1]), round = round[1], name = org.name[1],
             title = paste(unique(title.raw), collapse = " | "), own = max(own), rel = max(rel), hrs = max(hrs), hrel = max(hrel),
             tru = any(dtk.indiv.trustee.x %in% 1 | dtk.inst.trustee.x %in% 1), off = any(dtk.officer.x %in% 1),
             key = any(dtk.key.empl.x %in% 1 | dtk.high.comp.x %in% 1), former = any(dtk.former.x %in% 1),
             role = role.final[role.primary][1], ceo_path = role.ceo[role.primary][1], l = any(l, na.rm = TRUE),
             band = org.ceo.confidence[1], why = org.ceo.review[1], lead = org.leadership[1], formtype = formtype[1],
             subsection = subsection_code[1], ntee = substr(ntee_code_clean[1], 1, 1)), by = .(OBJECTID, person.id)]
  p[, `:=`(ceo = role == "CEO", paid = own + rel > 0, staffish = (off | key | own > 0) & !(tru & own == 0))]
  p[, `:=`(rel_share = fifelse(own + rel > 0, rel / (own + rel), 0), shared = rel > 0 | hrel > 0)]
  p[, `:=`(rel_rank = frank(-rel, ties.method = "min"), own_rank = frank(-own, ties.method = "min"),
           tot_rank = frank(-(own + rel), ties.method = "min")), by = OBJECTID]
  # Tier A, per filing
  f <- p[, .(org_id = org_id[1], ein = ein[1], taxyr = taxyr[1], round = round[1], name = name[1], formtype = formtype[1],
             subsection = subsection[1], ntee = ntee[1], band = band[1], why = why[1], lead = lead[1],
             n_people = .N, n_paid = sum(paid), n_board = sum(tru),
             pay_own = sum(own), pay_rel = sum(rel),
             rel_pay_share = fifelse(sum(own + rel) > 0, sum(rel) / sum(own + rel), 0),
             rel_pay_share_staff = fifelse(sum((own + rel)[staffish]) > 0, sum(rel[staffish]) / sum((own + rel)[staffish]), 0),
             rel_pay_share_board = fifelse(sum((own + rel)[tru & !staffish]) > 0, sum(rel[tru & !staffish]) / sum((own + rel)[tru & !staffish]), 0),
             n_shared = sum(shared), n_shared_staff = sum(shared & staffish), n_shared_board = sum(shared & tru & !staffish),
             share_shared_paid = fifelse(sum(paid) > 0, sum(shared & paid) / sum(paid), 0),
             share_shared_board = fifelse(sum(tru) > 0, sum(shared & tru) / sum(tru), 0),
             top_paid_by_rel = { i <- which.max(own + rel); length(i) > 0 && rel[i] > own[i] },
             n_rel_only = sum(own == 0 & rel > 0),
             n_ceo = sum(ceo), n_lab = sum(l), hit = sum(ceo & l)), by = OBJECTID]
  f[, res := fifelse(n_ceo == hit & n_lab == hit, "right", fifelse(n_lab == 0, "extra", fifelse(n_ceo == 0, "miss", fifelse(hit == 0, "swap", "extra"))))]
  # Schedule R Part II position
  yrs <- sort(unique(f$taxyr))
  sr <- rbindlist(lapply(list.files(file.path(PV, "schedr"), "^SR-P02.*parquet$", full.names = TRUE), function(fl)
  { want <- c("OBJECTID", "ORG_EIN", "ORG_NAME_L1", "SR_02_RLTD_ORG_EIN", "SR_02_RLTD_ORG_NAME_L1",
               "SR_02_RLTD_ORG_CTRL_NAME_L1", "SR_02_RLTD_ORG_CTRL_512_X")
    # older years lack some columns: read what is there
    d <- as.data.table(read_parquet(fl, col_select = dplyr::any_of(want)))
    for (v in setdiff(want, names(d))) d[, (v) := NA_character_]
    d[OBJECTID %in% f$OBJECTID] }), fill = TRUE)
  sr[, `:=`(self_ctrl = nchar(nm(SR_02_RLTD_ORG_CTRL_NAME_L1)) > 3 & nm(SR_02_RLTD_ORG_CTRL_NAME_L1) == nm(ORG_NAME_L1),
            ctrl_512 = toupper(SR_02_RLTD_ORG_CTRL_512_X) %in% c("X", "Y", "YES", "1", "TRUE"),
            ctrl_named = nchar(trimws(SR_02_RLTD_ORG_CTRL_NAME_L1)) > 0)]
  own_sr <- sr[OBJECTID %in% f$OBJECTID, .(sr_n_related = .N, sr_n_controlled = sum(ctrl_512), sr_n_self_ctrl = sum(self_ctrl),
                                           sr_n_other_ctrl = sum(ctrl_named & !self_ctrl)), by = OBJECTID]
  f[own_sr, on = "OBJECTID", (names(own_sr)[-1]) := mget(paste0("i.", names(own_sr)[-1]))]
  for (v in names(own_sr)[-1]) f[is.na(get(v)), (v) := 0L]
  f[, sr_position := fcase(sr_n_related == 0, "no schedule R",
                           sr_n_controlled > 0 | sr_n_self_ctrl > 0, "controls others (parent)",
                           sr_n_other_ctrl > 0, "related, controlled elsewhere",
                           default = "related, no control")]
  # Tier B: networked990 (2022-23)
  fn <- fread(file.path(PV, "n990-pilot/filing-network.csv"))
  f[fn, on = "OBJECTID", `:=`(net_role = i.net_role, n_members = i.n_members, support_type = i.support_type, n_ctrl = i.n_ctrl,
                              shared_people_boss = i.shared_people_boss, shared_officers_boss = i.shared_officers_boss)]
  pn <- fread(file.path(PV, "n990-pilot/person-network.csv"))
  pn <- pn[, .(sys_exec = any(sys_exec), sys_top = any(sys_top), apex_top = any(apex_top)), by = .(OBJECTID, TABLE_ID)]
  rid <- unique(r[, .(OBJECTID, TABLE_ID, person.id)])
  pn <- pn[rid, on = c("OBJECTID", "TABLE_ID"), nomatch = 0][, .(sys_exec = any(sys_exec), sys_top = any(sys_top), apex_top = any(apex_top)), by = .(OBJECTID, person.id)]
  p[pn, on = c("OBJECTID", "person.id"), `:=`(sys_exec = i.sys_exec, sys_top = i.sys_top, apex_top = i.apex_top)]
  p[f, on = "OBJECTID", `:=`(res = i.res, n990 = !is.na(i.net_role))]
  saveRDS(p, file.path(OUT, "people.rds")); saveRDS(f, file.path(OUT, "filings.rds"))
  cat("people", nrow(p), "filings", nrow(f), "; with networked990", f[!is.na(net_role), .N], "\n")
}

if ("probe" %in% args) {
  source("data-raw/partvii-validation/lab-eval-helpers.R")
  p <- readRDS(file.path(OUT, "people.rds")); f <- readRDS(file.path(OUT, "filings.rds"))
  f[, ok := res == "right"]; f[, w := c(right = 0, swap = 5, miss = 3, extra = 1)[res]]
  bin <- function(x, br, lb) cut(x, br, lb, include.lowest = TRUE, right = FALSE)
  f[, `:=`(rel_pay_bin = bin(rel_pay_share, c(0, 1e-9, .25, .75, 1.01), c("none", "under 25%", "25-75%", "75%+")),
           shared_staff_bin = bin(n_shared_staff, c(0, 1, 2, 4, Inf), c("0", "1", "2-3", "4+")),
           shared_board_bin = bin(share_shared_board, c(0, 1e-9, .5, 1.01), c("none", "under half", "half+")))]
  tab <- function(d, by, scope) d[, .(filings = .N, orgs = uniqueN(org_id), right = round(100 * mean(ok), 1),
                                      lo95 = round(100 * lab_wilson_lo(sum(ok), .N), 1), loss_per_100 = round(100 * mean(w), 1),
                                      swap = sum(res == "swap"), miss = sum(res == "miss"), extra = sum(res == "extra")), by = by][
                                  order(get(by[1]))][, `:=`(feature = by[1], scope = scope)][]
  feats <- c("sr_position", "rel_pay_bin", "shared_staff_bin", "shared_board_bin", "top_paid_by_rel", "net_role")
  out <- rbindlist(lapply(feats, function(v) {
    a <- tab(f, v, "all bands"); b <- tab(f[band == "low"], v, "low band"); x <- rbind(a, b); setnames(x, v, "level"); x[, level := as.character(level)] }))
  print(out[, .(scope, feature, level, filings, orgs, right, loss_per_100, swap, miss, extra)], nrows = 200)
  fwrite(out, file.path(RES, "eval-network-features-filings.csv"))

  # person level: in filings with a labeled CEO and a CEO pick, does the feature point to the true CEO?
  cat("\n=== person level: true CEO vs wrongly named CEO vs other paid people (filings with an error) ===\n")
  e <- p[res %in% c("swap", "miss", "extra")]
  e[, grp := fcase(l & ceo, "true CEO, named", l & !ceo, "true CEO, missed", ceo & !l, "named, not CEO", paid, "other paid", default = "other unpaid")]
  pv <- e[, .(people = .N, rel_pay_share = round(100 * mean(rel_share), 1), shared = round(100 * mean(shared), 1),
              rel_only = round(100 * mean(own == 0 & rel > 0), 1), top_on_total = round(100 * mean(tot_rank == 1), 1),
              top_on_own = round(100 * mean(own_rank == 1 & own > 0), 1), officer_box = round(100 * mean(off), 1),
              trustee_box = round(100 * mean(tru), 1), ft = round(100 * mean(hrs >= 35), 1), rel_hours = round(100 * mean(hrel > 0), 1),
              sys_exec = round(100 * mean(sys_exec %in% TRUE), 1), sys_top = round(100 * mean(sys_top %in% TRUE), 1),
              apex_top = round(100 * mean(apex_top %in% TRUE), 1), in_n990 = sum(n990)), by = grp][order(grp)]
  print(pv); fwrite(pv, file.path(RES, "eval-network-features-people.csv"))
  cat("\n=== same, swaps only, by schedule R position ===\n")
  f2 <- f[, .(OBJECTID, sr_position)]; e[f2, on = "OBJECTID", sr_position := i.sr_position]
  print(e[res == "swap" & grp %in% c("true CEO, missed", "named, not CEO"), .(people = .N, rel_pay_share = round(100 * mean(rel_share)), rel_only = round(100 * mean(own == 0 & rel > 0)),
          own_top = round(100 * mean(own_rank == 1 & own > 0)), ft = round(100 * mean(hrs >= 35)), officer = round(100 * mean(off))), by = .(sr_position, grp)][order(sr_position, grp)])
}
