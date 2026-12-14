# 32-lab-panel.R
# A testing panel for the refinement lab (data-dev/REFINEMENT-LAB-FRAMEWORK.md):
# about 3,000 organizations followed over TY2010-2024, with every Part VII row,
# the synthid person links, a sample design with inclusion probabilities, and
# organization-level folds and a locked holdout (FINDINGS.md F-037).
#
# It extends the 2019-2023 calibration sample (12-panel-sample.R) in three ways:
# - 15 years instead of 5, from the full synthid build on S3
#   (s3://nccs-efile/dev/synthid/partvii-v3_1/, readable without credentials);
# - people linked across years by synthid EMP_ID for every organization;
# - the lab's sampling rules (framework section 6): hard strata oversampled,
#   a pure random stream kept apart, and each organization's inclusion
#   probability recorded so population metrics can be re-weighted.
#
# Frame: organizations with Part VII rows in the 98 linked EIN buckets (buckets
# 14 and 97 have no emp-map, 31-longpanel-crosstime.R). Excluded, so the lab
# never tests on data that trained or labeled the current rules:
# - the 2019-2023 calibration sample (12-panel-sample.R), which trained the
#   990-EZ role model (16/19/20) and the silver labels;
# - the form-switch test set (18-switch-labels.R);
# - the CEO / board label sets (ceo-sample, ceo-holdout; F-031, F-033);
# - the 2010-12 labeled set v2 (gold-check/gold-v2.csv).
#
# Components (an organization may fall in more than one):
#   core      2,000 orgs filing 10+ of the 15 years, stratified as in
#             12-panel-sample.R by form profile (990 only / 990-EZ only /
#             switcher) x median expense size x median paid people;
#             sqrt-proportional allocation, floor 10 a cell. Group returns out.
#   orgtype   30 orgs of each CEO-thesaurus organization type (org_type_levels():
#             veterans, fraternal, union, trust, cemetery, university, ...),
#             filing 5+ years: where step 09 finds the CEO least often (F-031).
#   unstable  orgs filing 5+ years where the 15-year panel shows a CEO-related
#             inconsistency (31-longpanel-crosstime.R case files): 150 with a
#             CEO A-B-A blip, 150 with a CEO-related dissent from a person's
#             long-run role and no blip. Skipped if the case files are missing.
#   archetype 40 orgs each of hospital, clinic / health service, college /
#             university, performing arts and museum (NTEE), filing 5+ years
#             and not 990-EZ only: where the CEO is often not the top earner or
#             other directors run programs (F-038).
#   ceoregime 50 orgs each with a CEO-count timeline (step 09 counts, 5+
#             years) of: multiple CEOs in half the years or more; multiple
#             CEOs in 3+ years; a sustained one -> zero; a sustained zero -> one.
#   random    400 orgs, a simple random sample of the whole frame: the pure
#             random stream, never chosen by any rule or model.
#   legacy    the already-labeled organizations (F-031 sample and holdout,
#             gold v2), taken whole as a purposive stratum: labels option (c).
#             They are outside the frame, so pi and weight are NA. The F-031
#             holdout organizations stay in the locked holdout.
# A round-0 labeling draw of 200 filings (one per organization) comes from the
# random component, 40 of them in the holdout, with each filing's labeling
# probability (label-round0.csv).
# Inclusion probability: p_k = n / N of the org's stratum in component k (0 if
# not eligible), combined as pi = 1 - prod(1 - p_k). This treats the component
# draws as independent, which they are (separate seeds); within a component it
# is the exact stratified-SRS probability. weight = 1 / pi.
#
# Holdout and folds are assigned by ORGANIZATION, so no organization's years
# fall on both sides: 20% locked holdout, then 5 folds, stratified by first
# component x form profile, seed 2026.
#
# Writes PARTVII_DIR/lab-panel/:
#   orgs.csv              one row per organization: design, strata, pi, weight,
#                         holdout, fold, profile
#   filings.parquet       one row per filing: form, Part I expenses / revenue,
#                         Part VII counts, CEO counts from step 09
#   people.parquet        one row per person per filing (synthid people-by-ein)
#                         with EMP_ID
#   classified.parquet    every person-title row, all titleclassifier columns
#                         (steps 01-09), with EMP_ID and PERSON_YEAR_ID
#   label-round0.csv      the round-0 filings to label, with p_label
# and data-raw/partvii-validation/lab-panel-cells.csv (allocation by stratum).
#
#   Rscript data-raw/partvii-validation/32-lab-panel.R [workers]

source("tests/regression/regression-helpers.R"); tc_load_package()   # org_type_from_codes()
suppressMessages({ library(data.table); library(arrow); library(future); library(furrr) })
PV   <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
OUT  <- file.path(PV, "lab-panel"); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
LP   <- file.path(PV, "longpanel")
HERE <- "data-raw/partvii-validation"
S3   <- "dev/synthid/partvii-v3_1"
args <- commandArgs(trailingOnly = TRUE)
NW   <- if (length(args)) as.integer(args[1]) else max(1L, parallel::detectCores(logical = FALSE) - 1L)
BK   <- setdiff(sprintf("%02d", 0:99), c("14", "97"))
YEARS <- 2010:2024
SEED <- 2026
s3fs <- function() arrow::s3_bucket("nccs-efile", anonymous = TRUE, region = "us-east-1")
t0 <- Sys.time()

# ---- 1. org-year frame from the people panel -------------------------------------
plan(multisession, workers = NW)
fy <- rbindlist(future_map(BK, function(b) {
  s3 <- arrow::s3_bucket("nccs-efile", anonymous = TRUE, region = "us-east-1")
  x <- data.table::as.data.table(arrow::read_parquet(
    s3$path(sprintf("%s/people-by-ein/bucket=%s/part-0.parquet", S3, b)),
    col_select = c("ein", "taxyr", "formtype", "OBJECTID", "org.name", "tot.comp", "role.final", "role.ceo")))
  x[, .(formtype = formtype[1], OBJECTID = OBJECTID[1], org.name = org.name[1], people = .N,
        paid = sum(tot.comp > 0, na.rm = TRUE), ceos = sum(role.final == "CEO", na.rm = TRUE),
        ceos_inferred = sum(role.ceo %in% c("imputed", "model"))), by = .(ein, taxyr)][, bucket := b]
}, .options = furrr_options(seed = NULL, packages = c("data.table", "arrow"), globals = "S3")))
plan(sequential)
message(sprintf("frame: %s filings from %s organizations (%.1f min)", format(nrow(fy), big.mark = ","),
                format(uniqueN(fy$ein), big.mark = ","), as.numeric(Sys.time() - t0, units = "mins")))

# Part I expenses and revenue, joined on the exact filing (OBJECTID)
num <- function(x) suppressWarnings(as.numeric(x))
p1 <- rbindlist(lapply(YEARS, function(y) data.table::as.data.table(arrow::read_parquet(
  s3fs()$path(sprintf("public/efile_v3_1/F9-P01-T00-SUMMARY-%d.parquet", y)),
  col_select = c("OBJECTID", "F9_01_EXP_TOT_CY", "F9_01_REV_TOT_CY", "RETURN_GROUP_X")))))
p1 <- p1[!duplicated(OBJECTID)]
fy[p1, on = "OBJECTID", `:=`(exp = num(i.F9_01_EXP_TOT_CY), rev = num(i.F9_01_REV_TOT_CY),
                             group_x = toupper(trimws(i.RETURN_GROUP_X)) %in% c("X", "1", "TRUE"))]
size_lv <- c("$0", "$1-150k", "$150k-1m", "$1m-10m", "$10m-100m", "$100m+", "missing")
size_of <- function(e) { s <- as.character(cut(e, c(-Inf, 0.5, 150000, 1e6, 1e7, 1e8, Inf), right = FALSE, labels = size_lv[1:6]))
                         s[is.na(e)] <- "missing"; s }
fy[, size := size_of(exp)]
message(sprintf("Part I expenses found for %.1f%% of filings", 100 * mean(!is.na(fy$exp))))

# ---- 2. organization profile ------------------------------------------------------
org <- fy[, .(bucket = bucket[1], org.name = org.name[.N], n_years = .N, first = min(taxyr), last = max(taxyr),
              n_ez = sum(formtype == "990EZ"), med_exp = median(exp, na.rm = TRUE),
              med_paid = median(as.numeric(paid)), max_people = max(people), ceo_years = sum(ceos > 0),
              inferred_ceo_years = sum(ceos_inferred > 0), multi_ceo_years = sum(ceos > 1),
              group_return = any(group_x)), by = ein]
org[, form_profile := fcase(n_ez == 0, "990 only", n_ez == n_years, "990-EZ only", default = "switcher")]
org[, size := size_of(med_exp)]
org[, paid_bin := fcase(med_paid < 0.5, "0", med_paid < 1.5, "1", med_paid < 4.5, "2-4", default = "5+")]
org[, horizon := fcase(n_years == 1, "1", n_years <= 4, "2-4", n_years <= 9, "5-9", default = "10-15")]
bmf <- readRDS(file.path(PV, "bmf", "bmf-ntee.rds"))
org[as.data.table(bmf), on = c(ein = "EIN2"), `:=`(ntee = i.ntee_code_clean, subsection = as.integer(i.subsection_code))]
org[ntee == "UNDEFINED", ntee := NA]
org[, org_type := org_type_from_codes(ntee, subsection, org.name)]

# exclusions: organizations that trained or labeled the current rules
ex <- list(
  calibration = readRDS(file.path(PV, "sample", "panel-sample-2019-2023.rds"))$EIN2,
  switch      = readRDS(file.path(PV, "sample", "switch-labels.rds"))$EIN2,
  ceo_sample  = fread(file.path(HERE, "ceo-sample", "row-key.csv"))$EIN2,
  ceo_holdout = fread(file.path(HERE, "ceo-holdout", "row-key.csv"))$EIN2,
  gold_v2     = fy[OBJECTID %chin% fread(file.path(HERE, "gold-check", "gold-v2.csv"))$OBJECTID, ein])
for (k in names(ex)) set(org, j = paste0("ex_", k), value = org$ein %chin% unique(ex[[k]]))
org[, excluded := Reduce(`|`, .SD), .SDcols = patterns("^ex_")]
message(sprintf("excluded (trained or labeled the rules): %s organizations", format(sum(org$excluded), big.mark = ",")))
fr <- org[excluded == FALSE]

# ---- 3. components ----------------------------------------------------------------
alloc <- function(pop, n, floor) pmin(pop, pmax(pmin(pop, floor), round(n * sqrt(pop) / sum(sqrt(pop)))))
draw <- function(d, total, seed, floor = 10, fixed = NULL) {  # d: ein, stratum
  set.seed(seed)
  cells <- d[, .(pop = .N), by = stratum]
  cells[, n := if (is.null(fixed)) alloc(pop, total, floor) else pmin(pop, fixed)]
  s <- d[cells, on = "stratum"][, .SD[sample(.N, n[1])], by = stratum]
  list(sample = s[, .(ein, stratum)], cells = cells[, p := n / pop])
}
comp <- list()
eligible <- list()
eligible$core <- fr[n_years >= 10 & !group_return, .(ein, stratum = paste(form_profile, size, paid_bin, sep = " | "))]
comp$core <- draw(eligible$core, 2000, SEED)
eligible$orgtype <- fr[n_years >= 5 & !is.na(org_type), .(ein, stratum = org_type)]
comp$orgtype <- draw(eligible$orgtype, NA, SEED + 1, fixed = 30)
if (dir.exists(file.path(LP, "blips")) && dir.exists(file.path(LP, "dissent"))) {
  bl <- as.data.table(dplyr::collect(dplyr::select(open_dataset(file.path(LP, "blips")), ein, role, role_around)))
  ds <- as.data.table(dplyr::collect(dplyr::select(open_dataset(file.path(LP, "dissent")), ein, role, consensus)))
  blip_orgs <- unique(bl[role == "CEO" | role_around == "CEO", ein])
  dis_orgs  <- setdiff(unique(ds[role == "CEO" | consensus == "CEO", ein]), blip_orgs)
  eligible$unstable <- fr[n_years >= 5 & (ein %chin% blip_orgs | ein %chin% dis_orgs),
                          .(ein, stratum = fifelse(ein %chin% blip_orgs, "ceo blip", "ceo dissent"))]
  comp$unstable <- draw(eligible$unstable, NA, SEED + 2, fixed = 150)
} else message("no 31-longpanel-crosstime.R case files in ", LP, ": the unstable component is skipped")
# archetype: organization types where the CEO is often not the top earner, or
# where other "directors" run collections or programs (F-038)
archetype <- function(ntee) {
  n3 <- substr(fcoalesce(ntee, ""), 1, 3); n2 <- substr(n3, 1, 2)
  fcase(n3 %in% c("E20", "E21", "E22", "E24"), "hospital",
        n2 %in% c("E3", "E4"), "clinic / health service",
        n3 %in% c("B40", "B41", "B42", "B43", "B50"), "college / university",
        n3 %in% c("A60", "A62", "A63", "A65", "A68", "A69", "A6A"), "performing arts",
        n2 == "A5", "museum", default = NA_character_)
}
org[, arch := archetype(ntee)]; fr[org, on = "ein", arch := i.arch]
eligible$archetype <- fr[n_years >= 5 & form_profile != "990-EZ only" & !is.na(arch), .(ein, stratum = arch)]
comp$archetype <- draw(eligible$archetype, NA, SEED + 4, fixed = 40)
# ceoregime: CEO-count timelines from step 09 (counts per filing, no person
# links, so a transition year counts as 2): persistent multiple CEOs,
# recurring multiple CEOs, and sustained one -> zero / zero -> one moves
fold_runs <- function(e) {
  r <- rle(e); v <- r$values; l <- r$lengths
  if (length(v) >= 3) for (k in 2:(length(v) - 1)) if (l[k] == 1 && v[k - 1] == v[k + 1]) v[k] <- v[k - 1]
  rle(v)$values
}
setorder(fy, ein, taxyr)
reg <- fy[, .(runs = paste(fold_runs(pmin(ceos, 2L)), collapse = ">")), by = ein]
fr[reg, on = "ein", runs := i.runs]
fr[, ceo_regime := fcase(multi_ceo_years / n_years >= 0.5, "multiple modal",
                         multi_ceo_years >= 3, "multiple recurring",
                         runs == "1>0", "one -> zero", runs == "0>1", "zero -> one", default = NA_character_)]
eligible$ceoregime <- fr[n_years >= 5 & !is.na(ceo_regime), .(ein, stratum = ceo_regime)]
comp$ceoregime <- draw(eligible$ceoregime, NA, SEED + 5, fixed = 50)
eligible$random <- fr[, .(ein, stratum = "all")]
comp$random <- draw(eligible$random, NA, SEED + 3, fixed = 400)
# legacy: the already-labeled organizations (F-031 sample and holdout, gold v2),
# taken whole as a purposive stratum (labels option c). They are outside the
# frame above, so they never mix into the probability components; their
# pi and weight are NA and population estimates leave them out.
leg <- org[ex_ceo_sample | ex_ceo_holdout | ex_gold_v2,
           .(ein, stratum = fcase(ex_ceo_holdout, "ceo-holdout", ex_ceo_sample, "ceo-sample", default = "gold-v2"))]

# inclusion probability of every sampled org in every component it was eligible for
smp <- unique(rbindlist(lapply(comp, `[[`, "sample"))[, .(ein)])
for (k in names(comp)) {
  e <- eligible[[k]][comp[[k]]$cells, on = "stratum", .(ein, stratum, p)]
  smp[e, on = "ein", (paste0("p_", k)) := i.p]
  smp[e, on = "ein", (paste0("stratum_", k)) := i.stratum]
  smp[, (paste0("in_", k)) := ein %chin% comp[[k]]$sample$ein]
  set(smp, which(is.na(smp[[paste0("p_", k)]])), paste0("p_", k), 0)
}
pk <- grep("^p_", names(smp), value = TRUE)
smp[, pi := 1 - Reduce(`*`, lapply(.SD, function(p) 1 - p)), .SDcols = pk][, weight := 1 / pi]
ink <- grep("^in_", names(smp), value = TRUE)
smp[, components := apply(.SD, 1, function(r) paste(sub("^in_", "", ink)[r], collapse = ";")), .SDcols = ink]
smp[, first_component := sub(";.*", "", components)]
smp <- rbind(smp, leg[!ein %chin% smp$ein, .(ein, stratum_legacy = stratum, in_legacy = TRUE, pi = NA_real_,
                                             weight = NA_real_, components = "legacy", first_component = "legacy")], fill = TRUE)
smp[is.na(in_legacy), in_legacy := FALSE]
smp <- merge(smp, org, by = "ein")

# ---- 4. locked holdout and folds, by organization -----------------------------------
set.seed(SEED)
smp[, u := runif(.N)]
smp[, r := frank(u, ties.method = "first") / .N, by = .(first_component, form_profile)]
smp[, holdout := r <= 0.20]
smp[holdout == FALSE, fold := as.integer(1L + (frank(u, ties.method = "first") - 1L) %% 5L), by = .(first_component, form_profile)]
smp[, c("u", "r") := NULL]
# legacy: the F-031 held-out organizations stay held out; the rest join the folds
smp[stratum_legacy %in% "ceo-holdout", `:=`(holdout = TRUE, fold = NA_integer_)]
fwrite(smp[order(ein)], file.path(OUT, "orgs.csv"))

# round-0 labeling draw (framework section 6): 200 filings, one per organization,
# from the random component only, 160 outside and 40 inside the holdout. A
# filing's labeling probability = P(org in random stream) x P(org picked here)
# x 1 / filings of the org.
set.seed(SEED + 10)
rnd <- smp[in_random == TRUE]
pick <- rbind(rnd[holdout == FALSE][sample(.N, min(.N, 160))], rnd[holdout == TRUE][sample(.N, min(.N, 40))])
pick[, p_pick := fifelse(holdout, min(40, sum(rnd$holdout)) / sum(rnd$holdout),
                                  min(160, sum(!rnd$holdout)) / sum(!rnd$holdout))]
r0 <- fy[pick[, .(ein, p_random, p_pick, holdout, fold)], on = "ein"][, .SD[sample(.N, 1)], by = ein]
r0[, p_label := p_random * p_pick / fy[, .N, by = ein][r0, on = "ein", N]]
fwrite(r0[, .(ein, taxyr, OBJECTID, formtype, org.name, size, holdout, fold, p_label)][order(holdout, ein)],
       file.path(OUT, "label-round0.csv"))
cells <- rbindlist(lapply(names(comp), function(k) comp[[k]]$cells[, component := k]))
fwrite(cells[, .(component, stratum, population = pop, sampled = n, p = signif(p, 4))][order(component, stratum)],
       file.path(HERE, "lab-panel-cells.csv"))

# ---- 5. extract the panel's data ----------------------------------------------------
ids <- smp$ein
fyl <- fy[ein %chin% ids]
fwrite_pq <- function(d, f) arrow::write_parquet(d, file.path(OUT, f))
plan(multisession, workers = NW)
ppl <- rbindlist(future_map(sort(unique(smp$bucket)), function(b) {
  s3 <- arrow::s3_bucket("nccs-efile", anonymous = TRUE, region = "us-east-1")
  p <- data.table::as.data.table(arrow::read_parquet(s3$path(sprintf("%s/people-by-ein/bucket=%s/part-0.parquet", S3, b))))
  p <- p[ein %chin% ids]
  e <- data.table::as.data.table(arrow::read_parquet(s3$path(sprintf("%s/emp-map/bucket=%s/part-0.parquet", S3, b)),
                                                     col_select = c("PERSON_YEAR_ID", "EMP_ID", "EMP_N_YEARS")))
  merge(p, e, by = "PERSON_YEAR_ID", all.x = TRUE)
}, .options = furrr_options(seed = NULL, packages = c("data.table", "arrow"), globals = c("S3", "ids"))))
cls <- rbindlist(future_map(YEARS, function(y) {
  # an explicit S3FileSystem, not s3_bucket()$path(): open_dataset() on a
  # single-file path from a SubTreeFileSystem treats it as a directory
  fs <- arrow::S3FileSystem$create(anonymous = TRUE, region = "us-east-1")
  ds <- arrow::open_dataset(sprintf("nccs-efile/%s/classified/classified-%d.parquet", S3, y), filesystem = fs, format = "parquet")
  data.table::as.data.table(dplyr::collect(dplyr::filter(ds, ein %in% ids)))
}, .options = furrr_options(seed = NULL, packages = c("data.table", "arrow", "dplyr"), globals = c("S3", "ids"))), fill = TRUE)
plan(sequential)
cls[ppl, on = c("OBJECTID", "TABLE_ID"), `:=`(PERSON_YEAR_ID = i.PERSON_YEAR_ID, EMP_ID = i.EMP_ID)]
setorder(ppl, ein, taxyr, OBJECTID, TABLE_ID); setorder(cls, ein, taxyr, OBJECTID, TABLE_ID)
fwrite_pq(ppl, "people.parquet"); fwrite_pq(cls, "classified.parquet")
fil <- merge(fyl, smp[, .(ein, holdout, fold, first_component, weight)], by = "ein")
fil[cls[, .(org.leadership = org.leadership[1], org.type = org.type[1]), by = OBJECTID], on = "OBJECTID",
    `:=`(org.leadership = i.org.leadership, org.type = i.org.type)]
fwrite_pq(fil[order(ein, taxyr)], "filings.parquet")

# ---- report ----------------------------------------------------------------------
cat(sprintf("\nframe: %s orgs in 98 buckets; %s after exclusions\n", format(nrow(org), big.mark = ","), format(nrow(fr), big.mark = ",")))
print(org[, lapply(.SD, sum), .SDcols = patterns("^ex_")])
cat(sprintf("\nsample: %d organizations, %d filings, %d person-years, %d person-title rows; %d linked persons\n",
            nrow(smp), nrow(fil), nrow(ppl), nrow(cls), uniqueN(ppl[, .(ein, EMP_ID)])))
cat(sprintf("classified rows without EMP_ID: %d; people rows without EMP_ID: %d\n", sum(is.na(cls$EMP_ID)), sum(is.na(ppl$EMP_ID))))
cat("\n== by component (an org can be in several) ==\n")
print(rbindlist(lapply(names(comp), function(k) data.table(component = k, sampled = nrow(comp[[k]]$sample),
      eligible = nrow(eligible[[k]]), strata = nrow(comp[[k]]$cells)))))
print(smp[, .N, by = components][order(-N)])
cat("\n== profile ==\n")
print(smp[, .N, by = .(form_profile)][order(-N)]); print(smp[, .N, by = .(size)][order(size)])
print(smp[, .N, by = .(horizon)][order(horizon)]); print(smp[, .N, by = .(org_type)][order(-N)])
print(smp[, .N, by = .(arch)][order(-N)])
cat("\n== CEO-count regimes in the frame (5+ years; step 09 counts) ==\n"); print(fr[n_years >= 5, .N, by = .(regime = runs)][order(-N)][1:12])
cat("\n== split ==\n"); print(smp[, .(orgs = .N, filings = sum(n_years)), by = .(holdout, fold)][order(holdout, fold)])
cat(sprintf("\nweighted population check: sum(weight) = %s (frame %s)\n",
            format(round(sum(smp$weight, na.rm = TRUE)), big.mark = ","), format(nrow(fr), big.mark = ",")))
cat(sprintf("legacy labeled organizations: %d (%d held out); round-0 labeling draw: %d filings (%d held out)\n",
            sum(smp$in_legacy), sum(smp$in_legacy & smp$holdout), nrow(r0), sum(r0$holdout)))
cat(sprintf("done in %.1f min\n", as.numeric(Sys.time() - t0, units = "mins")))
