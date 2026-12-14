# 31-longpanel-crosstime.R
# Cross-time role checks on the full synthid Part VII panel, TY2010-2024
# (FINDINGS.md F-036). This extends the 2019-2023 check in 14-panel-calibrate.R
# from 6,027 panel organizations over 5 years to every e-filer over 15 years.
#
# Source: the synthid build of efile v3.1 on S3, readable without credentials:
#   s3://nccs-efile/dev/synthid/partvii-v3_1/
#     people-by-ein/bucket=NN/   one row per person per filing, with the step 09
#                                roles (role.final, role.board, role.ceo)
#     emp-map/bucket=NN/         PERSON_YEAR_ID -> EMP_ID (within-organization link)
# A bucket is the last two digits of the EIN and holds every year of about
# 8,000 organizations, so each bucket is analyzed on its own and the counts
# are summed. Buckets 14 and 97 have no emp-map: each holds a group return too
# large to link (synthid dev/partvii-panel/deferred-buckets.csv), so they are
# skipped (about 2% of organizations).
#
# The roles are the ones stored in the build: titleclassifier 1ffb8af
# (2026-10-23). Step 09 has changed once since then, the university
# president / chancellor rule (F-034, d7326f3).
#
# Checks (all on people linked by EMP_ID within an organization):
# 1. coverage: years filed per organization and years observed per person;
# 2. role stability between a person's consecutive observations, by role, by
#    tax year and by form (990 / 990-EZ, including switches);
# 3. CEO continuity per organization-year pair, and successions: what the
#    incoming CEO was the year before and what the outgoing CEO became;
# 4. triangulation cases, saved for review:
#    - blips: role A, then B, then A in three consecutive years (A-B-A);
#    - dissent: a person observed 3+ years whose role in one year differs from
#      the role they hold in at least two thirds of their years;
#    - skips: a person seen in t-1 and t+1 but missing from the filing in t.
#
# Writes data-raw/partvii-validation/panel-results/longpanel-*.csv and, in
# PARTVII_DIR/longpanel/, the case files {blips,dissent,persons}/bucket=NN.parquet.
#
#   Rscript data-raw/partvii-validation/31-longpanel-crosstime.R [workers] [buckets]
#   e.g. Rscript ... 8 07,23     (two buckets, for a test)

suppressMessages({ library(data.table); library(arrow); library(future); library(furrr) })
PV   <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
OUT  <- file.path(PV, "longpanel")
RES  <- "data-raw/partvii-validation/panel-results"
S3   <- "dev/synthid/partvii-v3_1"
args <- commandArgs(trailingOnly = TRUE)
NW   <- if (length(args) >= 1) as.integer(args[1]) else max(1L, parallel::detectCores(logical = FALSE) - 1L)
BK   <- if (length(args) >= 2) sprintf("%02d", as.integer(unlist(strsplit(args[-1], "[, ]+")))) else setdiff(sprintf("%02d", 0:99), c("14", "97"))
for (d in file.path(OUT, c("blips", "dissent", "persons"))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
dir.create(RES, showWarnings = FALSE)

PCOLS <- c("PERSON_YEAR_ID", "ein", "taxyr", "formtype", "org.name", "org.ntee", "name", "title.standard",
           "title.raw", "tot.hours", "tot.comp", "trustee.x", "officer.x", "role.final", "role.board", "role.ceo")

one_bucket <- function(b) {
  s3 <- arrow::s3_bucket("nccs-efile", anonymous = TRUE, region = "us-east-1")
  rd <- function(dir, cols) data.table::as.data.table(
    arrow::read_parquet(s3$path(sprintf("%s/%s/bucket=%s/part-0.parquet", S3, dir, b)), col_select = tidyselect::all_of(cols)))
  x <- merge(rd("people-by-ein", PCOLS), rd("emp-map", c("PERSON_YEAR_ID", "EMP_ID")), by = "PERSON_YEAR_ID")
  x[, `:=`(role = data.table::fcoalesce(role.final, "NONE"),
           ceo_type = data.table::fcoalesce(role.ceo, ""),
           title = data.table::fcoalesce(title.standard, ""),
           paid = tot.comp > 0)]
  data.table::setkey(x, ein, EMP_ID, taxyr)

  # ---- 1. coverage ----
  orgs <- x[, .(nyr = data.table::uniqueN(taxyr), span = max(taxyr) - min(taxyr) + 1L,
                ez_years = data.table::uniqueN(taxyr[formtype == "990EZ"])), by = ein]
  pers <- x[, .(nyr = .N, first = min(taxyr), last = max(taxyr),
                n_roles = data.table::uniqueN(role), ceo_years = sum(role == "CEO"),
                mode_role = names(which.max(table(role))), mode_n = max(table(role)),
                n_titles = data.table::uniqueN(title), org.name = org.name[1], name = name[.N]),
            by = .(ein, EMP_ID)]
  pers[, mode_share := mode_n / nyr]
  arrow::write_parquet(pers, file.path(OUT, "persons", sprintf("bucket=%s.parquet", b)))
  cov_org <- orgs[, .N, by = .(nyr, ez_any = ez_years > 0)]
  cov_per <- pers[, .N, by = .(nyr, n_roles = pmin(n_roles, 3L), ever_ceo = ceo_years > 0)]

  # ---- 2. consecutive observations of a person ----
  x[, `:=`(yr1 = data.table::shift(taxyr, -1), role1 = data.table::shift(role, -1),
           ft1 = data.table::shift(formtype, -1), title1 = data.table::shift(title, -1),
           yr_1 = data.table::shift(taxyr), role_1 = data.table::shift(role), title_1 = data.table::shift(title)),
    by = .(ein, EMP_ID)]
  pr <- x[!is.na(yr1)]
  pairs <- pr[, .N, by = .(yr0 = taxyr, gap = pmin(yr1 - taxyr, 3L), ft0 = formtype, ft1,
                           role0 = role, role1, same_title = title == title1)]

  # skips: seen in t-1 and t+1, missing from the filing in t although the org filed
  oy <- unique(x[, .(ein, taxyr)])
  sk <- pr[yr1 - taxyr == 2L, .(ein, EMP_ID, mid = taxyr + 1L, role0 = role, role1)]
  sk[, org_filed := paste(ein, mid) %chin% oy[, paste(ein, taxyr)]]
  skips <- sk[, .N, by = .(org_filed, role0, role1)]

  # ---- 3. CEO continuity and succession ----
  ceo <- x[role == "CEO", .(ids = list(sort(unique(EMP_ID)))), by = .(ein, taxyr)]
  op <- merge(oy, oy[, .(ein, taxyr = taxyr - 1L, nxt = TRUE)], by = c("ein", "taxyr"))
  op <- merge(op, ceo, by = c("ein", "taxyr"), all.x = TRUE)
  op <- merge(op, ceo[, .(ein, taxyr = taxyr - 1L, ids1 = ids)], by = c("ein", "taxyr"), all.x = TRUE)
  op[, `:=`(has0 = lengths(ids) > 0, has1 = lengths(ids1) > 0)]
  op[, same := has0 & has1 & mapply(function(a, b) length(intersect(a, b)) > 0, ids, ids1)]
  ft <- unique(x[, .(ein, taxyr, formtype)])
  op <- merge(op, ft, by = c("ein", "taxyr"))
  ceo_pairs <- op[, .N, by = .(yr0 = taxyr, formtype, has0, has1, same)]
  # successions: both years have a CEO and none carries over
  sc <- op[has0 & has1 & !same]
  look <- x[, .(ein, EMP_ID, taxyr, role)]
  inc <- sc[, .(EMP_ID = unlist(ids1)), by = .(ein, taxyr)]
  inc <- merge(inc, look, by = c("ein", "EMP_ID", "taxyr"), all.x = TRUE)          # role in the year before
  # a person absent the year before: seen earlier in the org ("RETURNING") or never ("NEW")
  inc <- merge(inc, pers[, .(ein, EMP_ID, first)], by = c("ein", "EMP_ID"), all.x = TRUE)
  inc[, prior := data.table::fifelse(!is.na(role), role, data.table::fifelse(first < taxyr, "RETURNING", "NEW"))]
  out <- sc[, .(EMP_ID = unlist(ids)), by = .(ein, taxyr)][, taxyr1 := taxyr + 1L]
  out <- merge(out, look[, .(ein, EMP_ID, taxyr1 = taxyr, role)], by = c("ein", "EMP_ID", "taxyr1"), all.x = TRUE)
  lasty <- pers[, .(ein, EMP_ID, last)]
  out <- merge(out, lasty, by = c("ein", "EMP_ID"), all.x = TRUE)
  out[, after := data.table::fifelse(!is.na(role), role, data.table::fifelse(last > taxyr1, "RETURNS_LATER", "GONE"))]
  succ <- rbind(inc[, .N, by = .(role = prior)][, side := "incoming: role the year before"],
                out[, .N, by = .(role = after)][, side := "outgoing: role the year after"])

  # ---- 4. triangulation cases ----
  bl <- x[!is.na(yr_1) & !is.na(yr1) & yr_1 == taxyr - 1L & yr1 == taxyr + 1L & role_1 == role1 & role != role1]
  bl[, same_title := title_1 == title & title == title1]
  arrow::write_parquet(bl[, .(ein, org.name, EMP_ID, name, taxyr, formtype, role_around = role1, role, ceo_type,
                              role.board, title_before = title_1, title, title_after = title1, title.raw,
                              tot.comp, tot.hours, trustee.x, officer.x, same_title)],
                       file.path(OUT, "blips", sprintf("bucket=%s.parquet", b)))
  blips <- bl[, .N, by = .(role_around = role1, role, same_title, ceo_type, formtype)]
  # dissent from a person's long-run (2/3) consensus role
  cons <- pers[nyr >= 3 & mode_share >= 2 / 3, .(ein, EMP_ID, consensus = mode_role, nyr, mode_share)]
  ds <- merge(x[, .(ein, EMP_ID, org.name, name, taxyr, formtype, role, ceo_type, role.board, title, title.raw,
                    tot.comp, tot.hours, trustee.x, officer.x)], cons, by = c("ein", "EMP_ID"))
  dissent <- ds[, .N, by = .(consensus, role, agree = role == consensus, ceo_type, formtype)]
  arrow::write_parquet(ds[role != consensus], file.path(OUT, "dissent", sprintf("bucket=%s.parquet", b)))

  list(cov_org = cov_org, cov_per = cov_per, pairs = pairs, skips = skips, ceo_pairs = ceo_pairs,
       succ = succ, blips = blips, dissent = dissent,
       meta = data.table(bucket = b, rows = nrow(x), orgs = nrow(orgs), persons = nrow(pers)))
}

t0 <- Sys.time()
plan(multisession, workers = min(NW, length(BK)))
res <- future_map(BK, function(b) tryCatch(one_bucket(b), error = function(e) list(err = data.table(bucket = b, msg = conditionMessage(e)))),
                  .options = furrr_options(seed = NULL, packages = c("data.table", "arrow"), globals = c("one_bucket", "S3", "OUT", "PCOLS")))
plan(sequential)
err <- rbindlist(lapply(res, `[[`, "err"))
if (nrow(err)) { print(err); res <- res[vapply(res, function(r) is.null(r$err), TRUE)] }
glue <- function(k, by) { d <- rbindlist(lapply(res, `[[`, k)); d[, .(N = sum(N)), by = by] }
meta <- rbindlist(lapply(res, `[[`, "meta"))
message(sprintf("%d buckets, %s person-years, %s orgs, %s persons in %.1f min", nrow(meta),
                format(sum(meta$rows), big.mark = ","), format(sum(meta$orgs), big.mark = ","),
                format(sum(meta$persons), big.mark = ","), as.numeric(Sys.time() - t0, units = "mins")))
pct <- function(a, b) round(100 * a / b, 1)

# ---- tables ----
cov_org <- glue("cov_org", c("nyr", "ez_any"))
cov_per <- glue("cov_per", c("nyr", "n_roles", "ever_ceo"))
coverage <- merge(cov_org[, .(orgs = sum(N)), by = .(years = nyr)],
                  cov_per[, .(persons = sum(N), persons_ever_ceo = sum(N[ever_ceo]),
                              persons_2plus_roles = sum(N[n_roles >= 2])), by = .(years = nyr)],
                  by = "years", all = TRUE)[order(years)]
fwrite(coverage, file.path(RES, "longpanel-coverage.csv"))

pairs <- glue("pairs", c("yr0", "gap", "ft0", "ft1", "role0", "role1", "same_title"))
p1 <- pairs[gap == 1L]
w5 <- function(d) d[yr0 %between% c(2019L, 2022L)]     # the 14-panel-calibrate window (2019-2023)
by_role <- merge(p1[, .(pairs = sum(N), same_role = pct(sum(N[role0 == role1]), sum(N))), by = .(role = role0)],
                 w5(p1)[, .(pairs_2019_23 = sum(N), same_role_2019_23 = pct(sum(N[role0 == role1]), sum(N))), by = .(role = role0)],
                 by = "role")[order(-pairs)]
by_year <- p1[, .(pairs = sum(N), same_role = pct(sum(N[role0 == role1]), sum(N)),
                  ceo_same = pct(sum(N[role0 == "CEO" & role1 == "CEO"]), sum(N[role0 == "CEO"]))), by = yr0][order(yr0)]
by_form <- p1[, .(pairs = sum(N), same_role = pct(sum(N[role0 == role1]), sum(N)),
                  same_role_same_title = pct(sum(N[same_title & role0 == role1]), sum(N[same_title]))),
              by = .(form = paste(ft0, "->", ft1))][order(-pairs)]
by_gap <- pairs[, .(pairs = sum(N), same_role = pct(sum(N[role0 == role1]), sum(N))), by = .(gap)][order(gap)]
flips <- p1[role0 != role1, .(N = sum(N), same_title = sum(N[same_title])), by = .(from = role0, to = role1)][order(-N)]
flips[, `:=`(share_of_pairs = round(100 * N / sum(p1$N), 3), same_title_share = pct(same_title, N))]
fwrite(by_role, file.path(RES, "longpanel-stability-by-role.csv"))
fwrite(by_year, file.path(RES, "longpanel-stability-by-year.csv"))
fwrite(rbind(by_form[, .(group = form, pairs, same_role, same_role_same_title)],
             by_gap[, .(group = paste("gap", gap, "yr"), pairs, same_role, same_role_same_title = NA)]),
       file.path(RES, "longpanel-stability-by-form-gap.csv"))
fwrite(flips, file.path(RES, "longpanel-flips.csv"))

cp <- glue("ceo_pairs", c("yr0", "formtype", "has0", "has1", "same"))
ceo_year <- cp[, .(org_year_pairs = sum(N), both_ceo = sum(N[has0 & has1]),
                   same_ceo = pct(sum(N[same]), sum(N[has0 & has1])),
                   ceo_then_none = pct(sum(N[has0 & !has1]), sum(N)),
                   none_then_ceo = pct(sum(N[!has0 & has1]), sum(N))), by = yr0][order(yr0)]
fwrite(ceo_year, file.path(RES, "longpanel-ceo-by-year.csv"))
succ <- glue("succ", c("side", "role"))[, share := pct(N, sum(N)), by = side][order(side, -N)]
fwrite(succ, file.path(RES, "longpanel-ceo-succession.csv"))

skips <- glue("skips", c("org_filed", "role0", "role1"))
fwrite(skips[order(-N)], file.path(RES, "longpanel-skips.csv"))
blips <- glue("blips", c("role_around", "role", "same_title", "ceo_type", "formtype"))
bsum <- blips[, .(N = sum(N), same_title = sum(N[same_title])), by = .(role_around, role)][order(-N)]
bsum[, same_title_share := pct(same_title, N)]
fwrite(bsum, file.path(RES, "longpanel-blips.csv"))
dis <- glue("dissent", c("consensus", "role", "agree", "ceo_type", "formtype"))
dsum <- dis[, .(person_years = sum(N), dissent = sum(N[!agree])), by = .(role = role, ceo_type)]
dsum[, dissent_share := pct(dissent, person_years)]
fwrite(dsum[order(-person_years)], file.path(RES, "longpanel-dissent-by-role.csv"))
dflow <- dis[agree == FALSE, .(N = sum(N)), by = .(consensus, role)][order(-N)]
fwrite(dflow, file.path(RES, "longpanel-dissent-flows.csv"))
fwrite(meta, file.path(RES, "longpanel-buckets.csv"))

# ---- report ----
cat("\n== coverage: years per org / person ==\n"); print(coverage)
cat("\n== same role at next observation, by role (all years vs 2019-23) ==\n"); print(by_role)
cat("\n== by tax year ==\n"); print(by_year)
cat("\n== by form and gap ==\n"); print(by_form); print(by_gap)
cat("\n== top flips ==\n"); print(head(flips, 12))
cat("\n== CEO continuity by year ==\n"); print(ceo_year)
cat("\n== CEO successions ==\n"); print(succ)
cat("\n== skipped years (seen t-1 and t+1, not t) ==\n"); print(head(skips[order(-N)], 8))
cat("\n== A-B-A blips ==\n"); print(head(bsum, 12))
cat("\n== dissent from 3+ year consensus, by role and CEO type ==\n"); print(dsum[order(-person_years)])
