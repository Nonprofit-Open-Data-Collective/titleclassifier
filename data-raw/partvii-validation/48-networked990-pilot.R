# 48-networked990-pilot.R
# Pilot: can network structure from the networked990 package (constellations of
# related nonprofits built from NCCS e-file v3_1, 2022-2023) fix CEO errors in
# network filings (FINDINGS F-046 to F-048)? Labeled 2022-23 filings from
# rounds 0 and 1 (folds only; holdout orgs left out, as in 40-round0-score.R).
#
# Stages (run in order; each writes to disk, so later stages can be rerun alone):
#   select  pick the organization universe and write a filtered v3_1 cache
#   build   run networked990 on that cache (data home n990-home)
#   attach  network features per labeled filing and per person row
#   score   model 0 and people-new, by network stratum; routing rules (a)-(c)
#
#   Rscript data-raw/partvii-validation/48-networked990-pilot.R select build attach score
#
# What was downloaded (2026-12-14): NCCS e-file v3_1, s3://nccs-efile/public/efile_v3_1/
# (anonymous), tax years 2022 and 2023, the 36 tables the package reads
# (the 36 table names are in n990-home/download/dl.sh; 1.5 GB) into PARTVII/n990-home/download/<year>/,
# with `aws s3 cp --no-sign-request`.
# Run 2026-12-14: select -> universe 307 seed orgs, 2,755 after hop 1, 5,666 EINs after hop 2;
# 3,792 (2022) and 3,773 (2023) returns. build -> about 8 minutes; 2022: 646 constellations
# (9,181 memberships, largest 1,550), 2023: 602 (8,543, largest 1,051); binding ties 24,628 / 21,827.
# Logs and outputs: PARTVII/n990-pilot/ (select/build/attach/score .log, results.csv,
# rule-deltas.csv, filing-network.csv, person-network.csv, filing-scores.csv, NOTES.md).
# Patch: duckdb 2.0 here rejects networked990's `->` lambdas; n990_load() re-enables them per
# connection (SET lambda_syntax) by replacing n990_connect in memory. The repo is untouched.
# The unified BMF was not downloaded: PARTVII/bmf/bmf/bmf_unified_geocoded.parquet
# (3,698,197 rows; the networked990 catalog on the build machine had 3,698,124).
#
# Restriction (select): the package was NOT run on the national file. The
# universe is the labeled 2022-23 organizations plus two hops over EIN-coded
# ties in the 2022-23 returns: Schedule R Parts II-IV (related exempt orgs,
# partnerships, corporations; both directions: orgs the filer lists and filers
# that list it) and Schedule A Part I line 12g (supported orgs, both
# directions). Every v3_1 table is cut to the returns of those EINs. Hence:
#   - a parent or sibling linked only by name (Schedule R controlling-entity
#     name with no EIN, Schedule O text) and not within two EIN hops is absent;
#   - group-ruling (GEN) federations are not expanded (units under a GEN are not
#     pulled in), so federation constellations are under-built;
#   - person homes (std_set_person_homes) are searched only among the rosters
#     in the universe, not every Part VII roster of the year.
# Not run: build_funding_dependence, build_membership (needs a coefficient file
# that lives only in the build machine's data home; constellations do not use
# it), constellation features, class features.
#
# Dependencies: networked990 (sibling repo, read-only, devtools::load_all),
# synthid and peopleparser (sibling repos, load_all; installed peopleparser is
# 0.0.0.9000, networked990 wants >= 0.2.5, the sibling is 0.2.8), npmatch
# (installed 0.1.1.9000). Nothing was installed from the internet.

suppressMessages({ library(data.table); library(arrow) })
options(width = 200)
args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) args <- c("select", "build", "attach", "score")
source("data-raw/partvii-validation/lab-eval-helpers.R")

PV    <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
HOME  <- file.path(PV, "n990-home")
DL    <- file.path(HOME, "download")        # full v3_1 tables as downloaded
CACHE <- file.path(HOME, "cache")           # filtered to the universe, laid out for ingest_efile_cache()
OUT   <- file.path(PV, "n990-pilot")
GH    <- normalizePath(file.path(getwd(), ".."), winslash = "/")   # 00-GITHUB
BMF   <- file.path(PV, "bmf", "bmf", "bmf_unified_geocoded.parquet")
YEARS <- 2022:2023
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
Sys.setenv(NETWORKED990_HOME = HOME)
tm <- function(label, expr) { t0 <- Sys.time(); v <- force(expr)
  cat(sprintf("%-26s [%5.1f min] %s\n", label, as.numeric(difftime(Sys.time(), t0, units = "mins")),
              paste(format(unlist(v), big.mark = ","), collapse = " / ")))
  flush.console(); invisible(v) }
e9 <- function(x) gsub("\\D", "", as.character(x))

# labeled 2022-23 filings, both rounds, folds only
lab_rows <- function() {
  rbindlist(lapply(0:1, function(r) {
    kd <- file.path(PV, sprintf("round%d", r))
    l <- fread(file.path(kd, "consensus.csv"), colClasses = list(character = c("board_role", "ceo_note")))
    l[, ceo := ceo %in% c(TRUE, "TRUE", "Y")]
    rk <- fread(file.path(kd, "row-key.csv"))
    l[rk, on = "row_id", `:=`(pay = i.pay, hrs = i.hrs, formtype = i.formtype)]
    o <- fread(file.path(PV, "lab-panel", sprintf("label-round%d-orgs.csv", r)))
    l[o, on = "ein", `:=`(holdout = i.holdout, w = 1 / i.p_label)]
    l[, round := r][taxyr %in% YEARS & holdout == FALSE]
  }), fill = TRUE)
}

# ---------------------------------------------------------------------------------------------------
# select: universe and filtered cache
# ---------------------------------------------------------------------------------------------------
if ("select" %in% args) {
  lab <- lab_rows()
  seed <- unique(e9(lab$ein))
  cat(sprintf("labeled 2022-23 filings (folds): %d, orgs %d\n", uniqueN(lab$OBJECTID), length(seed)))
  rd <- function(tab, cols) rbindlist(lapply(YEARS, function(y) {
    f <- file.path(DL, y, sprintf("%s-%d.parquet", tab, y))
    as.data.table(read_parquet(f, col_select = cols))
  }))
  edges <- rbind(
    rd("SR-P02-T01-ID-RLTD-TAX-EXEMPED-ORGS", c("ORG_EIN", "SR_02_RLTD_ORG_EIN"))[, .(a = ORG_EIN, b = SR_02_RLTD_ORG_EIN)],
    rd("SR-P03-T01-ID-RLTD-ORGS-TAXABLE-PARTNERSHIP", c("ORG_EIN", "SR_03_RLTD_ORG_PTR_EIN"))[, .(a = ORG_EIN, b = SR_03_RLTD_ORG_PTR_EIN)],
    rd("SR-P04-T01-ID-RLTD-ORGS-TAXABLE-CORPORATION", c("ORG_EIN", "SR_04_RLTD_ORG_CORP_EIN"))[, .(a = ORG_EIN, b = SR_04_RLTD_ORG_CORP_EIN)],
    rd("SA-P01-T01-PUBLIC-CHARITY-STATUS", c("ORG_EIN", "SA_01_PCSTAT_ORG_EIN"))[, .(a = ORG_EIN, b = SA_01_PCSTAT_ORG_EIN)])
  edges[, `:=`(a = e9(a), b = e9(b))]
  edges <- unique(edges[nchar(a) == 9 & nchar(b) == 9 & a != b])
  hop <- function(s) unique(c(s, edges[a %in% s, b], edges[b %in% s, a]))
  u1 <- hop(seed); u2 <- hop(u1)
  cat(sprintf("universe: seed %d; hop 1 %d; hop 2 %d EINs\n", length(seed), length(u1), length(u2)))
  fwrite(data.table(ein = u2, hop = fifelse(u2 %in% seed, 0L, fifelse(u2 %in% u1, 1L, 2L))), file.path(OUT, "universe.csv"))
  # cut every downloaded table to the returns of the universe (by OBJECTID from the header)
  for (y in YEARS) {
    hd <- as.data.table(read_parquet(file.path(DL, y, sprintf("F9-P00-T00-HEADER-%d.parquet", y)), col_select = c("OBJECTID", "ORG_EIN")))
    oids <- hd[e9(ORG_EIN) %in% u2, unique(OBJECTID)]
    cat(sprintf("%d: returns in universe %d of %d\n", y, length(oids), nrow(hd)))
    dir.create(file.path(CACHE, y), recursive = TRUE, showWarnings = FALSE)
    for (f in list.files(file.path(DL, y), "\\.parquet$", full.names = TRUE)) {
      d <- open_dataset(f)
      if (!"OBJECTID" %in% names(d)) { cat("  no OBJECTID:", basename(f), "\n"); next }
      x <- dplyr::collect(dplyr::filter(d, OBJECTID %in% oids))
      write_parquet(x, file.path(CACHE, y, basename(f)))
    }
  }
}

# ---------------------------------------------------------------------------------------------------
# build: networked990 on the filtered cache
# ---------------------------------------------------------------------------------------------------
n990_load <- function() {
  suppressMessages({
    pkgload::load_all(file.path(GH, "synthid"), quiet = TRUE, export_all = FALSE)
    pkgload::load_all(file.path(GH, "peopleparser"), quiet = TRUE, export_all = FALSE)
    pkgload::load_all(file.path(GH, "networked990"), quiet = TRUE)
  })
  # duckdb 2.0 (installed here) rejects the `x -> f(x)` lambdas networked990 writes; re-enable them on every
  # connection. In-memory patch of the loaded namespace only; the networked990 repo is not changed.
  ns <- asNamespace("networked990")
  f <- function(home = n990_home(), read_only = FALSE) {
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = file.path(home, CATALOG_FILE), read_only = read_only)
    DBI::dbExecute(con, "SET lambda_syntax = 'ENABLE_SINGLE_ARROW'")
    con
  }
  environment(f) <- ns
  unlockBinding("n990_connect", ns); assign("n990_connect", f, envir = ns); lockBinding("n990_connect", ns)
  pe <- as.environment("package:networked990")
  if (exists("n990_connect", envir = pe, inherits = FALSE)) { unlockBinding("n990_connect", pe); assign("n990_connect", f, envir = pe) }
}
if ("build" %in% args) {
  n990_load()
  cat("home:", n990_home(), "\n")
  tm("ingest e-file", length(ingest_efile_cache(CACHE, release = "v3_1", years = YEARS)))
  tm("ingest BMF", ingest_bmf(BMF))
  tm("std_returns", std_returns())
  tm("Schedule O detectors", run_so_detectors(verbose = FALSE))
  tm("entity names", build_entity_names())
  tm("mentions", build_mentions())
  tm("resolution", resolve_entities(verbose = FALSE))
  tm("entities", build_entities())
  tm("claims", build_claims())
  tm("actions", build_actions())
  tm("profile", build_profile())
  tm("pair_year", build_pair_year())
  tm("pair_types", build_pair_types())
  tm("people", build_people())
  tm("person names", build_person_names(workers = 1L, parse_workers = 1L, pkg = file.path(GH, "networked990"), verbose = FALSE))
  tm("interlocks", build_interlocks(verbose = FALSE))
  tm("traits", build_org_traits())
  tm("ties (pass 1)", classify_ties())
  tm("constellations pass 1", form_constellations(tag = "pass1", neighbourhood = FALSE, verbose = FALSE)$constellations)
  con <- n990_connect(read_only = TRUE)
  mem <- as.data.table(DBI::dbGetQuery(con, "SELECT constellation_id AS set_id, panel_year, entity_id FROM std_constellations_pass1"))
  n990_disconnect(con)
  tm("set interlocks c1", build_set_interlocks(mem, tag = "c1", verbose = FALSE))
  tm("ties", classify_ties(set_interlocks = "std_set_pair_interlocks_c1"))
  tm("constellations", form_constellations(verbose = FALSE)$constellations)
  con <- n990_connect(read_only = TRUE)
  mem <- as.data.table(DBI::dbGetQuery(con, "SELECT constellation_id AS set_id, panel_year, entity_id FROM std_constellations"))
  n990_disconnect(con)
  tm("set interlocks (final)", build_set_interlocks(mem, tag = "final", verbose = FALSE))
  con <- n990_connect(read_only = TRUE)
  print(as.data.table(DBI::dbGetQuery(con, "SELECT panel_year, gov_class, COUNT(*) AS n FROM std_tie_governance GROUP BY ALL ORDER BY 1, 2")))
  print(as.data.table(DBI::dbGetQuery(con, "SELECT panel_year, COUNT(DISTINCT constellation_id) AS sets, COUNT(*) AS members, max(n_members) AS largest
                                            FROM std_constellations GROUP BY 1 ORDER BY 1")))
  n990_disconnect(con)
}

# ---------------------------------------------------------------------------------------------------
# attach: network features per labeled filing and per person row
# ---------------------------------------------------------------------------------------------------
EXEC_RE  <- "\\b(CEO|C E O|CHIEF EXECUTIVE|PRESIDENT|EXECUTIVE DIRECTOR|EXEC DIR|EXECUTIVE DIR|ADMINISTRATOR|SUPERINTENDENT|MANAGING DIRECTOR|GENERAL MANAGER|CHIEF OPERATING|COO|CFO|CHIEF FINANCIAL|EXECUTIVE VICE|VICE PRESIDENT|SVP|EVP)\\b"   # networked990 HOME_EXEC_RE
TOP_RE   <- "\\b(CEO|C E O|CHIEF EXECUTIVE|PRESIDENT|EXECUTIVE DIRECTOR|EXEC DIR|EXECUTIVE DIR|ADMINISTRATOR|SUPERINTENDENT|HEAD OF SCHOOL|MANAGING DIRECTOR|GENERAL MANAGER)\\b"
NOT_TOP  <- "VICE|\\bVP\\b|\\bSVP\\b|\\bEVP\\b|PAST|FORMER|\\bEX[- ]|ELECT|ASST|ASSISTANT|DEPUTY|ASSOCIATE|AUXILIARY|GUILD|MEDICAL STAFF|CHAIR"
is_top <- function(t) { t <- toupper(fcoalesce(t, "")); grepl(TOP_RE, t) & !grepl(NOT_TOP, t) }
if ("attach" %in% args) {
  n990_load()
  lab <- lab_rows()
  lab[, `:=`(e = paste0("E", e9(ein)), pkey = lab_norm(person))]
  con <- n990_connect(read_only = TRUE); define_macros(con)
  Q <- function(s) { d <- as.data.table(DBI::dbGetQuery(con, s)); if ("taxyr" %in% names(d)) d[, taxyr := as.integer(taxyr)]; d }
  duckdb::duckdb_register(con, "lf", as.data.frame(unique(lab[, .(OBJECTID, e, taxyr)])))
  cons <- Q("SELECT c.entity_id AS e, c.panel_year AS taxyr, c.constellation_id, c.role AS net_role, c.n_members, c.shared_support_body, c.joint_entity
             FROM std_constellations c JOIN (SELECT DISTINCT e, taxyr FROM lf) l ON l.e = c.entity_id AND l.taxyr = c.panel_year")
  apex <- Q("SELECT constellation_id, entity_id AS apex_id FROM std_constellations WHERE role = 'apex'")
  # binding ties where the other side holds authority over the filer
  ctrl <- Q("SELECT l.e, l.taxyr, CASE WHEN t.a = l.e THEN t.b ELSE t.a END AS ctrl_id, t.gov_basis, t.gov_kind
             FROM (SELECT DISTINCT e, taxyr FROM lf) l JOIN std_tie_governance t ON (t.a = l.e OR t.b = l.e) AND t.panel_year = l.taxyr
             WHERE t.gov_class = 'binding' AND t.gov_direction IS NOT NULL AND t.gov_direction <> l.e")
  # support type of the filer itself (Schedule A Part I)
  sup <- Q("SELECT s.OBJECTID, CASE WHEN g_flag(SA_01_PCSTAT_SUPPORT_T1_X) THEN 'type I' WHEN g_flag(SA_01_PCSTAT_SUPPORT_T2_X) THEN 'type II'
                  WHEN g_flag(SA_01_PCSTAT_SUPPORT_T3_FUNC_X) THEN 'type III FI' WHEN g_flag(SA_01_PCSTAT_SUPPORT_T3_NOFUNC_X) THEN 'type III NFI'
                  WHEN g_flag(SA_01_PCSTAT_SUPPORT_ORG_X) THEN 'untyped' END AS support_type
           FROM raw_sa_p01_t00_public_charity_status s JOIN (SELECT DISTINCT OBJECTID FROM lf) l USING (OBJECTID)")
  sup <- sup[!is.na(support_type), .(support_type = support_type[1]), by = OBJECTID]
  # Part VII rows of the labeled filings, with their package row ids
  ppl <- Q("SELECT p.object_id AS OBJECTID, p.person_row_id, p.entity_id AS e, p.panel_year AS taxyr, p.person_name, p.title,
                   p.comp_org, p.comp_related, p.hours, p.trustee_individual, p.officer, p.former
            FROM std_people p JOIN (SELECT DISTINCT OBJECTID FROM lf) l ON l.OBJECTID = p.object_id")
  # shared people inside the final constellations (any role), and trustees' home orgs
  sil <- Q("SELECT s.set_id AS constellation_id, s.a, s.b, s.panel_year AS taxyr, s.row_a, s.row_b, s.title_a, s.title_b, s.match_kind
            FROM std_set_interlocks_final s")
  homes <- Q("SELECT set_id AS constellation_id, panel_year AS taxyr, entity_id AS e, person_row_id, home_entity_id, home_title, home_in_set
              FROM std_set_person_homes_final")
  # shared officers with the controller (linked-pair interlocks) and within the set (any pair)
  pil <- Q("SELECT a, b, panel_year AS taxyr, n_shared, n_shared_officers, n_shared_trustees FROM std_pair_interlocks")
  spi <- Q("SELECT set_id AS constellation_id, a, b, panel_year AS taxyr, n_shared, n_shared_officers FROM std_set_pair_interlocks_final")
  n990_disconnect(con)

  # ---- filing level
  fl <- unique(lab[, .(OBJECTID, e, ein, org_id, taxyr, round)])
  fl[cons, on = c("e", "taxyr"), `:=`(constellation_id = i.constellation_id, net_role = i.net_role, n_members = i.n_members,
                                      shared_support_body = i.shared_support_body, joint_entity = i.joint_entity)]
  fl[, `:=`(in_constellation = !is.na(constellation_id), net_role = fcoalesce(net_role, "singleton"), n_members = fcoalesce(as.integer(n_members), 1L))]
  fl[sup, on = "OBJECTID", support_type := i.support_type]
  cg <- ctrl[, .(ctrl_ids = paste(unique(ctrl_id), collapse = ";"), ctrl_basis = paste(unique(gov_basis), collapse = ";"), n_ctrl = uniqueN(ctrl_id)), by = .(e, taxyr)]
  fl[cg, on = c("e", "taxyr"), `:=`(ctrl_ids = i.ctrl_ids, ctrl_basis = i.ctrl_basis, n_ctrl = i.n_ctrl)]
  fl[is.na(n_ctrl), n_ctrl := 0L]
  ax <- apex[, .(apex_ids = paste(unique(apex_id), collapse = ";")), by = constellation_id]
  fl[ax, on = "constellation_id", apex_ids := i.apex_ids]
  # shared officers with any controller or apex (max over them), from linked-pair and whole-set interlocks
  boss <- unique(rbind(ctrl[, .(e, taxyr, boss = ctrl_id)],
                       fl[!is.na(apex_ids), .(boss = unlist(strsplit(apex_ids, ";"))), by = .(e, taxyr)]))[e != boss]
  il_all <- rbind(pil[, .(a, b, taxyr, n_shared, n_shared_officers)], spi[, .(a, b, taxyr, n_shared, n_shared_officers)])
  il_all <- rbind(il_all, il_all[, .(a = b, b = a, taxyr, n_shared, n_shared_officers)])
  bo <- merge(boss, il_all, by.x = c("e", "boss", "taxyr"), by.y = c("a", "b", "taxyr"))[
    , .(shared_people_boss = max(n_shared), shared_officers_boss = max(n_shared_officers)), by = .(e, taxyr)]
  fl[bo, on = c("e", "taxyr"), `:=`(shared_people_boss = i.shared_people_boss, shared_officers_boss = i.shared_officers_boss)]
  fl[in_constellation == TRUE & is.na(shared_people_boss), `:=`(shared_people_boss = 0, shared_officers_boss = 0)]

  # ---- person level: is the person an executive (or the top executive) at another member of the set?
  ppl[, pkey := lab_norm(person_name)]
  s2 <- rbind(sil[, .(constellation_id, taxyr, row = row_a, other = b, other_title = title_b)],
              sil[, .(constellation_id, taxyr, row = row_b, other = a, other_title = title_a)])
  s2[, `:=`(other_exec = grepl(EXEC_RE, toupper(fcoalesce(other_title, ""))), other_top = is_top(other_title))]
  s2[fl[, .(constellation_id, apex_ids, ctrl_ids)][!duplicated(constellation_id)], on = "constellation_id", apex_ids := i.apex_ids]
  s2[, other_is_apex := mapply(function(o, a) !is.na(a) && o %in% strsplit(a, ";")[[1]], other, apex_ids)]
  pr <- s2[, .(sys_exec = any(other_exec), sys_top = any(other_top), apex_top = any(other_top & other_is_apex),
               other_orgs = uniqueN(other), other_titles = paste(unique(other_title), collapse = " | ")), by = .(person_row_id = row)]
  hm <- homes[home_in_set == TRUE, .(home_exec_in_set = TRUE, home_titles = paste(unique(home_title), collapse = " | ")), by = person_row_id]
  ppl[pr, on = "person_row_id", `:=`(sys_exec = i.sys_exec, sys_top = i.sys_top, apex_top = i.apex_top, other_orgs = i.other_orgs, other_titles = i.other_titles)]
  ppl[hm, on = "person_row_id", `:=`(home_exec_in_set = i.home_exec_in_set, home_titles = i.home_titles)]
  for (v in c("sys_exec", "sys_top", "apex_top", "home_exec_in_set")) set(ppl, which(is.na(ppl[[v]])), v, FALSE)
  # a controller's top executive listed on this filing (the controller may sit outside the set: joint entities)
  ppl[, ctrl_top := FALSE]
  pk <- ppl[, .(person = any(sys_exec | home_exec_in_set), sys_exec = any(sys_exec | home_exec_in_set), sys_top = any(sys_top),
                apex_top = any(apex_top), other_titles = other_titles[1]), by = .(OBJECTID, pkey)]
  lab2 <- merge(lab, pk[, !"person"], by = c("OBJECTID", "pkey"), all.x = TRUE)
  for (v in c("sys_exec", "sys_top", "apex_top")) set(lab2, which(is.na(lab2[[v]])), v, FALSE)
  cat(sprintf("labeled rows %d; rows matched to a std_people name %d (%.1f%%)\n", nrow(lab2),
              lab2[pkey %in% ppl$pkey, .N], 100 * lab2[, mean(paste(OBJECTID, pkey) %in% ppl[, paste(OBJECTID, pkey)])]))
  fwrite(fl, file.path(OUT, "filing-network.csv"))
  fwrite(lab2, file.path(OUT, "person-network.csv"))
  cat("\nfilings by network role:\n"); print(fl[, .N, by = .(net_role)][order(-N)])
  cat("\nfilings by support type:\n"); print(fl[, .N, by = support_type][order(-N)])
  cat("\nfilings with a binding controller:", fl[n_ctrl > 0, .N], "of", nrow(fl), "\n")
  cat("person rows that are executives at another member (sys_exec):", lab2[sys_exec == TRUE, .N], "; top exec there:", lab2[sys_top == TRUE, .N],
      "; apex top exec:", lab2[apex_top == TRUE, .N], "\n")
}

# ---------------------------------------------------------------------------------------------------
# score: model 0 and people-new by network stratum; routing rules
# ---------------------------------------------------------------------------------------------------
# Rules, applied to a model's CEO picks (persons) per filing:
#   (a) apex, peer, singleton (not in a constellation): keep the model's picks.
#   (b) member or intermediate: drop picks that are executives at another member of the
#       constellation (system executives, from whole-set interlocks or trustee homes) when a
#       local top-executive title (CEO, president, executive director, administrator ...;
#       not vice / past / chair) is held by a paid person who is not a system executive;
#       the best-paid such local executive becomes the CEO if no pick is left.
#   (c) member or intermediate with no local paid top executive: the person who is the
#       top executive at the apex (else at any other member) is the CEO, if listed.
# Scored per filing as persons, exactly as 40-round0-score.R (right / swap / miss / extra /
# CEO in board-run; LAB_SEVERITY), all filings and staffed filings (F-044).
if ("score" %in% args) {
  fl <- fread(file.path(OUT, "filing-network.csv"))
  x <- fread(file.path(OUT, "person-network.csv"), colClasses = list(character = c("board_role", "ceo_note")))
  # model predictions, one flag per Part VII line
  rd_pred <- function(f) {
    pp <- as.data.table(read_parquet(f, col_select = c("OBJECTID", "TABLE_ID", "role.final")))
    pp[OBJECTID %in% x$OBJECTID, .(p = any(role.final %in% "CEO")), by = .(OBJECTID, TABLE_ID)]
  }
  m0 <- rd_pred(file.path(PV, "lab-panel", "people.parquet"))
  mn <- rd_pred(file.path(PV, "round1", "people-new.parquet"))
  x[m0, on = c("OBJECTID", "TABLE_ID"), p_m0 := i.p][is.na(p_m0), p_m0 := FALSE]
  x[mn, on = c("OBJECTID", "TABLE_ID"), p_new := i.p]
  x[round == 0, p_new := NA]
  x[round == 1 & is.na(p_new), p_new := FALSE]
  # staffed (F-044), as 40-round0-score.R
  p1 <- rbindlist(lapply(0:1, function(r) fread(file.path(PV, sprintf("round%d", r), "filing-part1.csv"))))[!duplicated(OBJECTID)]
  st <- x[, .(pay = max(pay), hrs = max(hrs), ez = toupper(formtype[1]) %in% c("990EZ", "990-EZ")), by = .(OBJECTID, pkey)][
    , .(paid_p7 = sum(pay > 0), fulltime = any(pay > 0 & hrs >= 35), ez = ez[1]), by = OBJECTID]
  st[p1, on = "OBJECTID", employees := i.employees]
  st[, staffed := fifelse(ez | is.na(employees), as.numeric(paid_p7), employees) >= 3 & fulltime]
  fl[st, on = "OBJECTID", staffed := i.staffed][is.na(staffed), staffed := FALSE]
  x[fl, on = "OBJECTID", `:=`(net_role = i.net_role, staffed = i.staffed, support_type = i.support_type, n_ctrl = i.n_ctrl)]
  x[, `:=`(top = is_top(title_raw), former = grepl("FORMER|\\bPAST\\b|\\bEX[- ]|RETIRED", toupper(fcoalesce(title_raw, ""))))]
  x[, `:=`(local_top = top & !former & pay > 0 & !sys_exec, local2 = top & !former & pay > 0)]
  sub_role <- c("member", "intermediate")

  # person-level picks -> rules
  route <- function(d, pcol, rules) {
    d <- copy(d); d[, p := get(pcol)]
    per <- d[, .(p = any(p), sys_exec = any(sys_exec), sys_top = any(sys_top), apex_top = any(apex_top),
                 local_top = any(local_top), local2 = any(local2), T = toupper(title_raw[1]), pay = max(pay),
                 net_role = net_role[1]), by = .(OBJECTID, pkey)]
    per[, q := p]
    if ("b" %in% rules) per[net_role %in% sub_role, q := {
      loc <- local_top
      if (any(q & sys_exec) && any(loc)) {
        qq <- q & !sys_exec
        if (!any(qq)) qq <- seq_len(.N) == which(loc)[which.max(pay[loc])]
        qq
      } else q }, by = OBJECTID]
    if ("c" %in% rules) per[net_role %in% sub_role, q := {
      if (!any(local_top) && any(apex_top | sys_top)) { if (any(apex_top)) apex_top else sys_top } else q }, by = OBJECTID]
    # pay-based variants (after the first run: "executive at another member" also flags the local CEO, who is
    # listed on the org's own foundation or parent too). A system executive is one found at another member AND
    # unpaid by this filer; a local executive is a paid, current top title here, whether or not listed elsewhere.
    #   b2: drop unpaid system-executive picks when a paid local top executive exists (best paid if none left)
    #   c2: only a miss (no pick) with no paid local top executive: the one apex (else system) top executive,
    #       a CEO / chief executive title first
    if ("b2" %in% rules) per[net_role %in% sub_role, q := {
      sysu <- sys_exec & pay == 0; loc <- local2
      if (any(q & sysu) && any(loc)) {
        qq <- q & !sysu
        if (!any(qq)) qq <- seq_len(.N) == which(loc)[which.max(pay[loc])]
        qq
      } else q }, by = OBJECTID]
    if ("c2" %in% rules) per[net_role %in% sub_role, q := {
      cand <- if (any(apex_top)) apex_top else sys_top
      if (!any(q) && !any(local2) && any(cand)) {
        sc <- cand * (1 + grepl("\\bCEO\\b|CHIEF EXECUTIVE", T)) ; seq_len(.N) == which.max(sc)
      } else q }, by = OBJECTID]
    per[, .(OBJECTID, pkey, q)]
  }
  per_filing <- function(d, pk) {
    d <- merge(d, pk, by = c("OBJECTID", "pkey"))
    fe <- d[, { L <- unique(pkey[ceo]); S <- unique(pkey[q])
      .(lab_has = length(L) > 0, s_has = length(S) > 0, hit = length(intersect(L, S)) > 0, s_wrong = length(setdiff(S, L)) > 0) },
      by = .(ein, OBJECTID, round, net_role, staffed)]
    fe[, err := fcase(!lab_has & !s_has, "right: none", lab_has & hit & !s_wrong, "right", lab_has & !hit & s_has, "swap",
                      lab_has & !s_has, "miss", lab_has & hit & s_wrong, "extra", !lab_has & s_has, "CEO in board-run")]
    fe[, `:=`(ok = err %in% c("right", "right: none"), loss = unname(LAB_SEVERITY[err]))]
    fe
  }
  variants <- list(list(model = "model0", col = "p_m0", sub = quote(TRUE)), list(model = "people-new", col = "p_new", sub = quote(round == 1)))
  rulesets <- list("none" = character(), "b" = "b", "c" = "c", "b+c" = c("b", "c"), "b2" = "b2", "c2" = "c2", "b2+c2" = c("b2", "c2"))
  fes <- rbindlist(lapply(variants, function(v) {
    d <- x[eval(v$sub)]
    rbindlist(lapply(names(rulesets), function(r) per_filing(d, route(d, v$col, rulesets[[r]]))[, `:=`(model = v$model, rules = r)]))
  }))
  fes[, stratum := fifelse(net_role %in% sub_role, "member/intermediate", fifelse(net_role == "singleton", "singleton", "apex/peer"))]
  fwrite(fes, file.path(OUT, "filing-scores.csv"))
  tab <- function(d, by) d[, .(filings = .N, orgs = uniqueN(ein), right = round(100 * mean(ok), 1), swap = sum(err == "swap"), miss = sum(err == "miss"),
                               extra = sum(err == "extra"), board_run = sum(err == "CEO in board-run"), loss_per_100 = round(100 * mean(loss), 1)), by = by]
  res <- rbind(tab(fes, c("model", "rules", "stratum"))[, scope := "all"], tab(fes, c("model", "rules"))[, `:=`(stratum = "ALL", scope = "all")],
               tab(fes[staffed == TRUE], c("model", "rules", "stratum"))[, scope := "staffed"],
               tab(fes[staffed == TRUE], c("model", "rules"))[, `:=`(stratum = "ALL", scope = "staffed")], use.names = TRUE)
  setorder(res, model, scope, stratum, rules)
  fwrite(res, file.path(OUT, "results.csv"))
  print(res)
  # paired difference in loss per 100 vs no rules, org-cluster bootstrap
  dl <- dcast(fes, model + OBJECTID + ein + stratum + staffed ~ rules, value.var = "loss")
  dd <- rbindlist(lapply(setdiff(names(rulesets), "none"), function(r) rbindlist(lapply(c("all", "staffed"), function(s) {
    d <- dl[if (s == "staffed") staffed == TRUE else TRUE]
    d[, { v <- get(r) - none; ci <- lab_boot(v, ein, B = 2000)
          .(rules = r, scope = s, filings = .N, changed = sum(v != 0), d_loss_per_100 = round(100 * mean(v), 1),
            ci_lo = round(100 * ci[1], 1), ci_hi = round(100 * ci[2], 1)) }, by = model] }))))
  fwrite(dd, file.path(OUT, "rule-deltas.csv"))
  cat("\nchange in loss per 100 filings vs the model alone (negative = better; 95% org-cluster bootstrap):\n"); print(dd)
  # error composition in member/intermediate filings, model 0
  cat("\nmodel 0 errors in member/intermediate filings, by whether a pick or label is a system executive:\n")
  ee <- merge(fes[model == "model0" & rules == "none" & stratum == "member/intermediate" & !ok, .(OBJECTID, err, staffed)],
              x[, .(lab_sys = any(ceo & sys_exec), pick_sys = any(p_m0 & sys_exec), any_local = any(local_top), any_sys = any(sys_exec)), by = OBJECTID], by = "OBJECTID")
  print(ee[, .N, by = .(err, staffed, lab_sys, pick_sys, any_local)][order(err, -N)])
  fwrite(ee, file.path(OUT, "model0-member-errors.csv"))
}
