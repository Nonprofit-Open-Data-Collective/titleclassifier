# 33-ceo-pay-rank.R
# Where is the chief executive not the best-paid person on the filing? Measured
# on the full synthid panel, TY2010-2024 (FINDINGS.md F-038), to see which
# organization types need their own CEO rules or model route.
#
# Unit: full-990 filings where step 09 names a CEO from the title
# (role.ceo designated or co-ceo) and that CEO is paid. Imputed CEOs are left
# out: they are the top-paid person by construction. For each filing:
# - is a designated CEO the top earner?
# - if not, the top earner's standard title and the pay ratio top / CEO.
# Grouped by an archetype from the NTEE code (below) and by NTEE major group.
#
# Writes panel-results/ceo-pay-rank-{archetype,ntee,outearners}.csv.
#
#   Rscript data-raw/partvii-validation/33-ceo-pay-rank.R [workers]

suppressMessages({ library(data.table); library(arrow); library(future); library(furrr) })
RES  <- "data-raw/partvii-validation/panel-results"
S3   <- "dev/synthid/partvii-v3_1"
args <- commandArgs(trailingOnly = TRUE)
NW   <- if (length(args)) as.integer(args[1]) else 8L
BK   <- setdiff(sprintf("%02d", 0:99), c("14", "97"))

# archetypes from the NTEE code (NCCS core codes; 3 characters)
archetype <- function(ntee) {
  n3 <- substr(fcoalesce(ntee, ""), 1, 3); n1 <- substr(n3, 1, 1); n2 <- substr(n3, 1, 2)
  fcase(n3 %in% c("E20", "E21", "E22", "E24"),            "hospital",
        n2 == "E3" | n2 == "E4",                          "clinic / health service",
        n1 == "E" | n1 == "F" | n1 == "G" | n1 == "H",    "other health",
        n3 %in% c("B40", "B41", "B42", "B43", "B50"),     "college / university",
        n2 == "B2",                                       "school",
        n1 == "B",                                        "other education",
        n2 == "A5",                                       "museum",
        n3 %in% c("A69", "A6A", "A60", "A62", "A63", "A65", "A68"), "performing arts",
        n1 == "A",                                        "other arts",
        n2 == "T2" | n2 == "T3",                          "foundation",
        n1 == "X",                                        "religious",
        n1 == "J",                                        "union / employment",
        n1 == "N",                                        "recreation / sports",
        n1 == "Y",                                        "mutual / membership benefit",
        n1 == "P",                                        "human services",
        nzchar(n1) & n1 != "U",                           "other",
        default = "unknown NTEE")
}

plan(multisession, workers = NW)
res <- future_map(BK, function(b) {
  s3 <- arrow::s3_bucket("nccs-efile", anonymous = TRUE, region = "us-east-1")
  x <- data.table::as.data.table(arrow::read_parquet(
    s3$path(sprintf("%s/people-by-ein/bucket=%s/part-0.parquet", S3, b)),
    col_select = c("ein", "taxyr", "OBJECTID", "formtype", "org.ntee", "title.standard", "tot.comp", "role.final", "role.ceo")))
  x <- x[formtype == "990"]
  x[, ceo_d := role.ceo %in% c("designated", "co-ceo") & tot.comp > 0]
  f <- x[, if (any(ceo_d)) {
    top <- which.max(tot.comp); cp <- max(tot.comp[ceo_d])
    .(ntee = org.ntee[1], ceo_top = cp >= max(tot.comp), ratio = max(tot.comp) / cp,
      top_title = data.table::fcoalesce(title.standard[top], "(unmapped)"), top_role = role.final[top],
      n_above = sum(tot.comp > cp), n_paid = sum(tot.comp > 0))
  }, by = OBJECTID]
  f
}, .options = furrr_options(seed = NULL, packages = c("data.table", "arrow"), globals = "S3"))
plan(sequential)
f <- rbindlist(res)
f[, `:=`(arch = archetype(ntee), major = fifelse(is.na(ntee) | ntee == "UNDEFINED", "?", substr(ntee, 1, 1)))]
sm <- function(d) d[, .(filings = .N, ceo_not_top = round(100 * mean(!ceo_top), 1),
                        median_ratio_if_not = round(median(ratio[!ceo_top]), 2),
                        median_n_above_if_not = as.numeric(median(n_above[!ceo_top])),
                        median_paid = as.numeric(median(n_paid)))]
by_arch <- f[, sm(.SD), by = arch][order(-ceo_not_top)]
by_ntee <- f[, sm(.SD), by = major][order(-ceo_not_top)]
oe <- f[ceo_top == FALSE, .N, by = .(arch, top_title)][order(arch, -N)]
oe[, share := round(100 * N / sum(N), 1), by = arch]
oe <- oe[, head(.SD, 10), by = arch]
fwrite(by_arch, file.path(RES, "ceo-pay-rank-archetype.csv"))
fwrite(by_ntee, file.path(RES, "ceo-pay-rank-ntee.csv"))
fwrite(oe, file.path(RES, "ceo-pay-rank-outearners.csv"))
cat(sprintf("%s full-990 filings with a paid designated CEO\n\n", format(nrow(f), big.mark = ",")))
cat("== CEO not the top earner, by archetype ==\n"); print(by_arch)
cat("\n== by NTEE major group ==\n"); print(by_ntee)
cat("\n== who out-earns the CEO (top titles per archetype) ==\n"); print(oe[arch %in% by_arch$arch[1:8]], nrows = 200)
