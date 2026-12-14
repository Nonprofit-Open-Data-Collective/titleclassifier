# 57-tag-scheme-v2.R: the network tag scheme, version 2 (F-061; proposed in F-058)
#
#   Rscript data-raw/partvii-validation/55-person-org-link.R            # link.rds first
#   Rscript data-raw/partvii-validation/57-tag-scheme-v2.R cases        # judgment cases
#   (two adjudicators write network-labeling/v2/decided-NN.csv)
#   Rscript data-raw/partvii-validation/57-tag-scheme-v2.R apply        # write the columns
#
# Version 2 (the user's decision of 2026-12-14):
# - tag_v2 "filer": the CEO, always (version 1 tagged a CEO "system" when the
#   parent's head served as the filer's CEO; the filing rarely shows which).
# - tag_v2 "system": any executive of the parent or system who appears on the
#   filer's Part VII (the head, and also the CFO, general counsel, VPs).
#   Version 1 left many non-head parent officers blank.
# - tag_v2 "affiliate": heads another network entity or a unit of the filer
#   (version 1's "affiliate" and "unit" merged).
# - "" otherwise. There is no region tag.
# Derived from data, not judged:
# - ceo_paid_by (CEO rows): "filer" when own pay >= related pay, else "related".
# - system_level (system rows): "head" for a head title (CEO, president,
#   executive director, ...; not vice), else "officer".
# - separate_org (affiliate rows): TRUE when the title's qualifier names one of
#   the filer's Schedule R related organizations.
# The judged part is which blank non-CEO rows are parent executives. A row is a
# case when a version 1 labeler tagged it "system", or its related pay is at
# least its own pay. Cases are grouped by person (EMP_ID) within the
# organization, with the cross-organization link (55) as evidence.
# Rows written to consensus-network.csv as new columns; net_tag (version 1) stays.

suppressMessages({ library(data.table); library(arrow) })
args <- commandArgs(trailingOnly = TRUE)
PV <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
WS <- file.path(PV, "network-labeling"); V2 <- file.path(WS, "v2"); dir.create(V2, showWarnings = FALSE)
HEAD <- "\\bCEO\\b|CHIEF EXECUTIVE|PRESIDENT|\\bPRES\\b|EXECUTIVE DIRECTOR|ADMINISTRATOR|MANAGING DIRECTOR|GENERAL MANAGER"
head_t <- function(t) { t <- toupper(t); grepl(HEAD, gsub("VICE[- ]?PRESIDENT|\\bVP\\b|\\bSVP\\b|\\bEVP\\b", " ", t)) }

base <- function() {
  L <- rbindlist(lapply(0:1, function(R) fread(file.path(PV, sprintf("round%d/consensus-network.csv", R)), colClasses = "character")[
    , .(row_id, role, ceo, net_tag)]), fill = TRUE)
  rw <- as.data.table(readRDS(file.path(WS, "rows.rds")))[, .(row_id, org_id, ein, OBJECTID, TABLE_ID, taxyr = as.integer(taxyr), person, title_raw,
                                                           pay = as.numeric(pay), rel = as.numeric(rel), hrs = as.numeric(hrs), hrel = as.numeric(hrel))]
  r <- unique(rbindlist(lapply(0:1, function(R) readRDS(file.path(PV, sprintf("net-features-v2/resolved-round%d.rds", R)))[, .(OBJECTID, TABLE_ID, person.id)])))
  lk <- readRDS(file.path(PV, "lab-lowband/link.rds"))
  emp <- as.data.table(read_parquet(file.path(PV, "lab-panel/people.parquet"), col_select = c("OBJECTID", "TABLE_ID", "EMP_ID")))
  x <- merge(merge(L, rw, by = "row_id"), r, by = c("OBJECTID", "TABLE_ID"), all.x = TRUE)
  x <- merge(x, lk, by = c("OBJECTID", "person.id"), all.x = TRUE)
  x[emp, on = c("OBJECTID", "TABLE_ID"), EMP_ID := i.EMP_ID]; x[is.na(EMP_ID), EMP_ID := paste0("row:", row_id)]
  cmp <- fread(file.path(WS, "compare.csv"), colClasses = "character")[, .(row_id, tA = net_tag_A, tB = net_tag_B)]
  x <- merge(x, cmp, by = "row_id", all.x = TRUE)
  for (v in c("x_n_rel", "x_ceo_rel")) set(x, which(is.na(x[[v]])), v, 0L)
  for (v in c("x_ceo_up", "x_ceo_down")) set(x, which(is.na(x[[v]])), v, FALSE)
  x[, ceo := ceo %in% c("TRUE", "Y")]
  x
}

if ("cases" %in% args) {
  x <- base()
  x[, case := net_tag == "" & !ceo & ((tA %in% "system" | tB %in% "system") | (rel > 0 & rel >= pay))]
  k <- x[case == TRUE]
  # one case per person within the organization: the whole timeline
  cs <- k[order(taxyr), .(rows = paste(row_id, collapse = " "), years = paste(unique(taxyr), collapse = ","),
                          titles = paste(unique(title_raw), collapse = " | "), roles = paste(unique(role), collapse = "|"),
                          own_pay = paste(range(pay), collapse = "-"), related_pay = paste(range(rel), collapse = "-"),
                          hours = paste(range(hrs), collapse = "-"), related_hours = paste(range(hrel), collapse = "-"),
                          v1_labelers = paste(unique(na.omit(c(tA, tB))), collapse = "|"),
                          related_orgs_listed = max(x_n_rel), related_org_roles = paste(unique(na.omit(x_rel_roles[nzchar(x_rel_roles)])), collapse = "|"),
                          ceo_of_controlling_org = any(x_ceo_up), ceo_of_controlled_org = any(x_ceo_down),
                          person = person[1]), by = .(org_id, EMP_ID)]
  # context per organization: its CEO and the version 1 system people
  ctx <- x[ceo | net_tag == "system", .(context = paste(unique(paste0(substr(person, 1, 30), " (", title_raw, "; ", net_tag, if (ceo[1]) " CEO" else "", ")")), collapse = "; ")),
           by = org_id]
  cs[ctx, on = "org_id", org_context := substr(i.context, 1, 600)]
  cs[, case_id := sprintf("V%04d", .I)]
  orgs <- unique(cs$org_id); half <- orgs[seq(1, length(orgs), 2)]
  fwrite(cs[org_id %in% half], file.path(V2, "cases-01.csv")); fwrite(cs[!org_id %in% half], file.path(V2, "cases-02.csv"))
  cat("cases (people):", nrow(cs), " rows:", nrow(k), " orgs:", length(orgs), "\n")
}

if ("apply" %in% args) {
  x <- base()
  dec <- rbindlist(lapply(list.files(V2, "^decided-\\d+\\.csv$", full.names = TRUE), fread, colClasses = "character"), fill = TRUE)
  cs  <- rbindlist(lapply(list.files(V2, "^cases-\\d+\\.csv$", full.names = TRUE), fread, colClasses = "character"), fill = TRUE)
  stopifnot(all(dec$tag_v2 %in% c("system", "")), all(cs$case_id %in% dec$case_id))
  cr <- cs[, .(row_id = strsplit(rows, " ", fixed = TRUE)[[1]]), by = case_id][dec, on = "case_id"]
  x[, tag_v2 := fcase(ceo, "filer", net_tag == "system", "system", net_tag %in% c("affiliate", "unit"), "affiliate", default = "")]
  x[cr, on = "row_id", `:=`(tag_v2 = i.tag_v2, v2_note = i.note)]
  x[, ceo_paid_by := fifelse(ceo, fifelse(pay >= rel, "filer", "related"), "")]
  x[, system_level := fifelse(tag_v2 == "system", fifelse(head_t(title_raw), "head", "officer"), "")]
  # separate_org: the title's qualifier names a Schedule R related organization
  sr <- rbindlist(lapply(list.files(file.path(PV, "schedr"), "^SR-P02.*parquet$", full.names = TRUE), function(f)
    as.data.table(read_parquet(f, col_select = c("EIN2", "SR_02_RLTD_ORG_NAME_L1")))))
  stop_w <- c("INC", "THE", "OF", "AND", "CORP", "CORPORATION", "FOUNDATION", "HEALTH", "CENTER", "SERVICES", "INSTITUTE", "LLC", "CO")
  toks <- function(s) { w <- unique(strsplit(gsub("[^A-Z ]", " ", toupper(s)), " +")[[1]]); w[nchar(w) > 2 & !w %in% stop_w] }
  aff <- x[tag_v2 == "affiliate", .(row_id, ein, title_raw)]
  srn <- unique(sr[EIN2 %in% aff$ein, .(ein = EIN2, nm = SR_02_RLTD_ORG_NAME_L1)])
  aff[, separate_org := vapply(seq_len(.N), function(i) {
    q <- sub(".*?\\b(OF|FOR|AT|-|,)\\s+", "", toupper(title_raw[i])); tq <- toks(q)
    if (!length(tq)) return(FALSE)
    any(vapply(srn[ein == aff$ein[i], nm], function(n) sum(tq %in% toks(n)) >= min(2, length(tq)), TRUE)) }, TRUE)]
  # the name match alone is weak (qualifiers are often acronyms or absent): it is
  # kept as separate_org_named, and separate_org also takes version 1's judged
  # affiliate/unit split
  x[aff, on = "row_id", separate_org_named := i.separate_org]
  x[, separate_org := fifelse(tag_v2 == "affiliate", net_tag == "affiliate" | separate_org_named %in% TRUE, NA)]
  x[tag_v2 != "affiliate", separate_org_named := NA]
  cat("tag_v2:\n"); print(x[, .N, by = .(tag_v2)][order(-N)])
  cat("\nversion 1 -> version 2:\n"); print(dcast(x, net_tag ~ tag_v2, fun.aggregate = length, value.var = "row_id"))
  cat("\nsystem_level:\n"); print(x[tag_v2 == "system", .N, by = system_level])
  cat("ceo_paid_by:\n"); print(x[tag_v2 == "filer", .N, by = ceo_paid_by])
  cat("separate_org:\n"); print(x[tag_v2 == "affiliate", .N, by = .(separate_org, separate_org_named)])
  for (R in 0:1) {
    f <- file.path(PV, sprintf("round%d/consensus-network.csv", R)); L <- fread(f, colClasses = "character")
    for (v in c("tag_v2", "ceo_paid_by", "system_level", "separate_org", "separate_org_named")) if (v %in% names(L)) L[, (v) := NULL]
    L[x, on = "row_id", `:=`(tag_v2 = i.tag_v2, ceo_paid_by = i.ceo_paid_by, system_level = i.system_level, separate_org = as.character(i.separate_org), separate_org_named = as.character(i.separate_org_named))]
    for (v in c("tag_v2", "ceo_paid_by", "system_level", "separate_org", "separate_org_named")) set(L, which(is.na(L[[v]])), v, "")
    fwrite(L, f)
  }
  fwrite(x[, .(row_id, org_id, taxyr, title_raw, ceo, net_tag, tag_v2, ceo_paid_by, system_level, separate_org, separate_org_named, v2_note)], file.path(V2, "tags-v2.csv"))
}
