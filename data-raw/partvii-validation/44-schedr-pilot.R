# 44-schedr-pilot.R
# Schedule R pilot: for subsidiaries whose round-1 label puts the parent-system
# CEO in the CEO seat, find the related tax-exempt organizations each filing
# lists on Schedule R Part II (and the filers that list it), pool every related
# organization's Part VII for the same tax year, and measure whether the
# leadership is one duplicated roster (a unified network) or distinct heads
# (an officer on loan to a subsidiary that has its own head elsewhere).
#
# Inputs:  <PARTVII>/schedr/SR-P02-T01-ID-RLTD-TAX-EXEMPED-ORGS-<yr>.parquet
#          (from s3://nccs-efile/public/efile_v2_3/), round-1 row-key and
#          consensus labels; sibling Part VII is read remotely from the same
#          public bucket with DuckDB httpfs.
# Writes:  <PARTVII>/schedr/pilot-network.csv   filer-year x related org
#          <PARTVII>/schedr/pilot-people.csv    pooled rosters
#          <PARTVII>/schedr/pilot-verdict.csv   one row per filer-year
#
#   Rscript data-raw/partvii-validation/44-schedr-pilot.R [S010,S027,...]

suppressMessages({ library(data.table); library(DBI) })
PV   <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
SRD  <- file.path(PV, "schedr"); KEYD <- file.path(PV, "round1")
args <- commandArgs(TRUE)
ids  <- if (length(args)) strsplit(args[1], ",")[[1]] else
  c("S010", "S027", "S053", "S113", "S121", "S184", "S188", "S191", "S193", "S098")

key <- fread(file.path(KEYD, "row-key.csv"))
con_lab <- fread(file.path(KEYD, "consensus.csv"))
pilot <- unique(key[org_id %in% ids, .(org_id, ein = gsub("\\D", "", ein))])

# ---- Schedule R: related exempt orgs, both directions -----------------------
sr <- rbindlist(lapply(list.files(SRD, "^SR-P02.*\\.parquet$", full.names = TRUE), function(f)
  as.data.table(arrow::read_parquet(f, col_select = c("ORG_EIN", "ORG_NAME_L1", "TAX_YEAR",
    "SR_02_RLTD_ORG_EIN", "SR_02_RLTD_ORG_NAME_L1", "SR_02_RLTD_ORG_CTRL_NAME_L1")))))
sr[, `:=`(TAX_YEAR = as.integer(TAX_YEAR), rel = gsub("\\D", "", SR_02_RLTD_ORG_EIN))]
down <- sr[ORG_EIN %in% pilot$ein, .(ein = ORG_EIN, taxyr = TAX_YEAR, rel, rel_name = SR_02_RLTD_ORG_NAME_L1,
                                      ctrl = SR_02_RLTD_ORG_CTRL_NAME_L1, dir = "listed by filer")]
up   <- sr[rel %in% pilot$ein, .(ein = rel, taxyr = TAX_YEAR, rel = ORG_EIN, rel_name = ORG_NAME_L1,
                                 ctrl = NA_character_, dir = "lists filer")]
net <- unique(rbind(down, up)[nchar(rel) == 9 & rel != ein], by = c("ein", "taxyr", "rel"))
net <- merge(net, pilot, by = "ein")
fwrite(net, file.path(SRD, "pilot-network.csv"))
cat("related orgs per filer-year (median):\n"); print(net[, .N, by = .(org_id, taxyr)][, .(med = median(N), max = max(N)), by = org_id])

# ---- pooled Part VII --------------------------------------------------------
raw_f <- file.path(SRD, "pilot-people-raw.csv")
if (file.exists(raw_f) && !nzchar(Sys.getenv("REFRESH"))) pp <- fread(raw_f, colClasses = list(character = "ORG_EIN")) else {
db <- dbConnect(duckdb::duckdb()); invisible(dbExecute(db, "INSTALL httpfs; LOAD httpfs; SET s3_region='us-east-1'"))
eins <- unique(c(pilot$ein, net$rel))
dbWriteTable(db, "eins", data.frame(e = eins))
yrs <- sort(unique(key[org_id %in% ids, taxyr]))
pp <- rbindlist(lapply(yrs, function(y) {
  q <- sprintf("SELECT ORG_EIN, ORG_NAME_L1, TAX_YEAR, OBJECTID, RETURN_TIME_STAMP, coalesce(nullif(trim(F9_07_COMP_DTK_NAME_PERS), ''), nullif(trim(F9_07_COMP_DTK_EXPL_NAME_PERS), ''), nullif(trim(F9_07_COMP_DTK_NAME_ORG_L1), '')) AS person,
                F9_07_COMP_DTK_TITLE AS title, F9_07_COMP_DTK_AVE_HOUR_WEEK AS hrs,
                F9_07_COMP_DTK_COMP_ORG AS pay, F9_07_COMP_DTK_COMP_RLTD AS pay_rltd,
                F9_07_COMP_DTK_POS_INDIV_TRUST_X AS trust_x, F9_07_COMP_DTK_POS_OFF_X AS off_x
                FROM read_parquet('s3://nccs-efile/public/efile_v2_3/F9-P07-T01-COMPENSATION-%d.parquet')
                WHERE ORG_EIN IN (SELECT e FROM eins)", y)
  as.data.table(dbGetQuery(db, q))
}))
# one filing per org-year: the latest return
pp[, TAX_YEAR := as.integer(TAX_YEAR)]
fwrite(pp, raw_f) }
pp <- pp[pp[, .I[OBJECTID == max(OBJECTID)], by = .(ORG_EIN, TAX_YEAR)]$V1]
norm <- function(x) {
  x <- toupper(gsub("[^A-Za-z ]", " ", x))
  x <- gsub("\\b(MD|DO|JR|SR|PHD|DR|MR|MRS|MS|RN|CPA|FACHE|ESQ|II|III|IV|MBA|DNP|MSN|FACP|FACS|REV|SISTER|SR)\\b", " ", x)
  w <- strsplit(trimws(gsub(" +", " ", x)), " ")
  vapply(w, function(v) if (length(v) < 2) paste(v, collapse = " ") else paste(substr(v[1], 1, 1), v[length(v)]), "")
}
pp[, `:=`(pkey = norm(person), pay = as.numeric(pay), pay_rltd = as.numeric(pay_rltd), hrs = as.numeric(hrs),
          ceo_title = grepl("\\b(CEO|C E O|CHIEF EXECUTIVE|EXECUTIVE DIRECTOR|ADMINISTRATOR|PRESIDENT)\\b", toupper(title)) &
                      !grepl("VICE|VP|PAST|FORMER|ASST|ASSISTANT|ELECT", toupper(title)))]
pp <- pp[nzchar(pkey)]
fwrite(pp, file.path(SRD, "pilot-people.csv"))

# ---- per filer-year measures -----------------------------------------------
ceo_lab <- con_lab[org_id %in% ids & toupper(as.character(ceo)) %in% c("Y", "TRUE"), .(ceo_people = paste(unique(person), collapse = "; "),
                    ceo_keys = list(unique(norm(person)))), by = .(org_id, taxyr)]
res <- rbindlist(lapply(seq_len(nrow(pilot)), function(i) {
  e <- pilot$ein[i]; o <- pilot$org_id[i]
  rbindlist(lapply(sort(unique(pp[ORG_EIN == e, TAX_YEAR])), function(y) {
    f <- pp[ORG_EIN == e & TAX_YEAR == y]; rels <- net[ein == e & taxyr == y, unique(rel)]
    s <- pp[ORG_EIN %in% rels & TAX_YEAR == y]
    fk <- unique(f$pkey); sib_orgs <- uniqueN(s$ORG_EIN)
    share <- if (sib_orgs) s[, .(ov = mean(fk %in% pkey)), by = ORG_EIN] else data.table(ov = numeric())
    # heads: people with a CEO-type title anywhere in the network
    heads_f <- unique(f[ceo_title == TRUE, pkey]); heads_s <- unique(s[ceo_title == TRUE, pkey])
    own_head <- setdiff(heads_f, heads_s)          # filer heads no sibling lists
    lab <- ceo_lab[org_id == o & taxyr == y]
    lk <- if (nrow(lab)) lab$ceo_keys[[1]] else character()
    data.table(org_id = o, ein = e, taxyr = y, n_filer = length(fk), n_related_listed = length(rels),
               n_related_found = sib_orgs,
               max_overlap = if (nrow(share)) max(share$ov) else NA_real_,
               n_sib_ge50 = sum(share$ov >= 0.5),
               filer_heads = paste(heads_f, collapse = "; "), own_heads = paste(own_head, collapse = "; "),
               network_heads = uniqueN(c(heads_f, heads_s)),
               label_ceo = if (nrow(lab)) lab$ceo_people else "",
               label_ceo_paid_here = if (length(lk)) any(f[pkey %in% lk, pay] > 0) else NA,
               label_ceo_at_sibs = if (length(lk)) sum(s[, any(pkey %in% lk), by = ORG_EIN]$V1) else NA_integer_)
  }))
}))
# rule: shared roster -> unified; labeled CEO lives elsewhere and roster distinct -> on loan; else local
res[, verdict := fifelse(is.na(max_overlap), "no siblings found",
                 fifelse(max_overlap >= 0.5, "unified network",
                 fifelse(!is.na(label_ceo_at_sibs) & label_ceo_at_sibs > 0 & label_ceo_paid_here %in% FALSE,
                         "officer on loan", "distinct roster")))]
fwrite(res, file.path(SRD, "pilot-verdict.csv"))
print(res[, .(org_id, taxyr, n_filer, n_rel = n_related_listed, found = n_related_found, max_ov = round(max_overlap, 2), sib50 = n_sib_ge50, lab_paid = label_ceo_paid_here, lab_at_sibs = label_ceo_at_sibs, verdict)], nrows = 300)
print(res[, .N, by = .(org_id, verdict)][order(org_id)])
