# 55-person-org-link.R: link each person to the organizations of their network (F-060)
#
#   Rscript data-raw/partvii-validation/55-person-org-link.R          # build link.rds
#   Rscript data-raw/partvii-validation/55-person-org-link.R test     # lab test
#
# synthid's person IDs (EMP_ID) are kept within one EIN, so a person who
# heads a parent and sits on a subsidiary's Part VII is two unrelated people.
# This script links them.
# - Related organizations: the filer's Schedule R Part II EINs, any year.
# - People there: the long panel of persons (longpanel/persons), one row per
#   person and EIN, with the years listed and the years step 09 named them
#   CEO. It covers 775,000 EINs.
# - Match: the same first and last name (normalized), at a related EIN, in
#   years that overlap the filing's year (one year of slack).
# Output, per candidate person (lab-lowband/link.rds):
#   x_n_rel      related organizations where the person is listed
#   x_ceo_rel    related organizations where step 09 named them CEO (any year)
#   x_ceo_rel_y  ... in a year range that covers this filing's year
#   x_ceo_big    named CEO at the related org with the most people
#                (a proxy for the parent: the system's largest roster)
#   x_rel_roles  the related org roles (mode_role), pasted
# and per filing:
#   f_n_xceo     people in the filing who are CEO of a related org
#   f_local_head a person with a head title who is not CEO elsewhere exists
# Every source is a data input; no label is read. ceo_years are step 09's
# picks at the related organization.

suppressMessages({ library(data.table); library(arrow); library(dplyr, warn.conflicts = FALSE) })
args <- commandArgs(trailingOnly = TRUE)
PV <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
LL <- file.path(PV, "lab-lowband")

nkey <- function(x) {
  x <- toupper(iconv(x, to = "ASCII//TRANSLIT")); x[is.na(x)] <- ""
  x <- gsub("\\b(DR|MR|MRS|MS|REV|HON|JR|SR|II|III|IV|MD|PHD|ESQ|CPA|RN|FACHE|MBA|DDS|DO)\\b\\.?", " ", x)
  x <- gsub("[^A-Z ]", " ", x); w <- strsplit(trimws(gsub(" +", " ", x)), " ")
  vapply(w, function(v) { v <- v[nchar(v) > 1]; if (length(v) < 2) "" else paste(v[1], v[length(v)]) }, "")
}
ein_fmt <- function(e) { d <- gsub("\\D", "", e); d <- formatC(as.numeric(d), width = 9, flag = "0", format = "d"); paste0("EIN-", substr(d, 1, 2), "-", substr(d, 3, 9)) }

if (!"test" %in% args) {
  cand <- readRDS(file.path(LL, "cand.rds"))[, .(OBJECTID, person.id, ein, yr, EMP_ID, t_head)]
  lp <- open_dataset(file.path(PV, "longpanel", "persons"))
  own <- unique(as.data.table(read_parquet(file.path(PV, "lab-panel", "people.parquet"), col_select = c("OBJECTID", "EMP_ID", "name"))), by = c("OBJECTID", "EMP_ID"))
  cand[own, on = c("OBJECTID", "EMP_ID"), pname := i.name]
  cat("candidate people with a name:", round(100 * mean(!is.na(cand$pname)), 1), "%\n")
  cand[, nk := nkey(pname)]
  sr <- rbindlist(lapply(list.files(file.path(PV, "schedr"), "^SR-P02.*parquet$", full.names = TRUE), function(f)
    as.data.table(read_parquet(f, col_select = c("EIN2", "ORG_NAME_L1", "SR_02_RLTD_ORG_EIN", "SR_02_RLTD_ORG_NAME_L1", "SR_02_RLTD_ORG_CTRL_NAME_L1")))))
  # direction: "down" when the filer is the related org's direct controlling entity;
  # "up" when the related org is named as the controller of another related org
  # and is not controlled by the filer (the parent or a system entity above)
  okey <- function(x) gsub("\\b(INC|CORP|CORPORATION|THE|OF|AND|CO|LLC|FOUNDATION)\\b|[^A-Z]", "", toupper(fcoalesce(x, "")))
  sr[, `:=`(fk = okey(ORG_NAME_L1), rk = okey(SR_02_RLTD_ORG_NAME_L1), ck = okey(SR_02_RLTD_ORG_CTRL_NAME_L1))]
  sr[, down := nchar(ck) > 3 & (ck == fk | startsWith(fk, ck) | startsWith(ck, fk))]
  sr[, ctrl_of_others := rk %in% ck, by = EIN2]
  sr[, up := !down & ctrl_of_others]
  sr <- unique(sr[EIN2 %in% unique(cand$ein) & nchar(gsub("\\D", "", SR_02_RLTD_ORG_EIN)) >= 8,
                  .(ein = EIN2, rel_ein = ein_fmt(SR_02_RLTD_ORG_EIN), down, up)])[ein != rel_ein]
  sr <- sr[, .(down = any(down), up = any(up) & !any(down)), by = .(ein, rel_ein)]
  cat("related links: down", sr[down == TRUE, .N], " up", sr[up == TRUE, .N], " other", sr[!down & !up, .N], "\n")
  cat("filers with Schedule R:", uniqueN(sr$ein), "; related EINs:", uniqueN(sr$rel_ein), "\n")
  rp <- as.data.table(lp %>% filter(ein %in% unique(sr$rel_ein)) %>% collect())
  rp[, nk := nkey(name)]
  rsize <- rp[, .(n_rel_people = .N), by = ein]
  rp <- rp[nchar(nk) > 0]
  # candidate x related person, same name at a related EIN
  m <- merge(cand[nchar(nk) > 0, .(OBJECTID, person.id, ein, yr, nk)], sr, by = "ein", allow.cartesian = TRUE)
  m <- merge(m, rp[, .(rel_ein = ein, nk, first, last, ceo_years, mode_role)], by = c("rel_ein", "nk"))
  m <- m[yr >= first - 1 & yr <= last + 1]
  m[rsize, on = c(rel_ein = "ein"), n_rel_people := i.n_rel_people]
  m[, big := n_rel_people == max(n_rel_people), by = .(OBJECTID, person.id)]
  L <- m[, .(x_n_rel = uniqueN(rel_ein), x_ceo_rel = uniqueN(rel_ein[ceo_years > 0]),
             x_ceo_rel_y = uniqueN(rel_ein[mode_role %in% "CEO"]),
             x_ceo_big = any(big & ceo_years > 0),
             x_ceo_down = any(down & ceo_years > 0), x_ceo_up = any(up & ceo_years > 0),
             x_ceo_side = any(!down & !up & ceo_years > 0),
             x_rel_roles = paste(sort(unique(mode_role)), collapse = "|")), by = .(OBJECTID, person.id)]
  out <- merge(cand[, .(OBJECTID, person.id, t_head, has_sr = ein %in% sr$ein)], L, by = c("OBJECTID", "person.id"), all.x = TRUE)
  for (v in c("x_n_rel", "x_ceo_rel", "x_ceo_rel_y")) set(out, which(is.na(out[[v]])), v, 0L)
  for (v in c("x_ceo_big", "x_ceo_down", "x_ceo_up", "x_ceo_side")) set(out, which(is.na(out[[v]])), v, FALSE)
  out[, f_n_xceo := sum(x_ceo_rel > 0), by = OBJECTID]
  out[, f_local_head := any(t_head > 0 & x_ceo_rel == 0), by = OBJECTID]
  out[, f_n_up := sum(x_ceo_up), by = OBJECTID]
  out[, t_head := NULL]
  saveRDS(out, file.path(LL, "link.rds"))
  cat("people linked to a related org:", out[x_n_rel > 0, .N], "; CEO of a related org:", out[x_ceo_rel > 0, .N],
      "; filings with such a person:", out[f_n_xceo > 0, uniqueN(OBJECTID)], "\n")
}

# ---- lab test: does the link fix the network swaps? -----------------------------
if ("test" %in% args) {
  suppressMessages(library(xgboost))
  source("data-raw/partvii-validation/53-lab-low-band.R")
  fl <- readRDS(file.path(LL, "filings.rds"))
  P  <- readRDS(file.path(LL, "cand.rds"))
  lk <- readRDS(file.path(LL, "link.rds"))
  P <- merge(P, lk, by = c("OBJECTID", "person.id"), all.x = TRUE)
  P[, x_ceo_any := as.numeric(x_ceo_rel > 0)]
  P[, x_other_local := as.numeric(f_local_head & x_ceo_rel > 0)]   # a CEO elsewhere, with a local head present
  link_cols <- c("x_n_rel", "x_ceo_rel", "x_ceo_rel_y", "x_ceo_big", "f_n_xceo", "f_local_head", "has_sr", "x_ceo_any", "x_other_local", "x_ceo_down", "x_ceo_up", "x_ceo_side", "f_n_up")
  drop <- c("OBJECTID", "person.id", "org_id", "ein", "name", "title", "EMP_ID", "l", "y", "res", "band", "why", "fold", "why2",
            "diag.th_out", "yr", "taxyr", "round", "key", "x_rel_roles")
  num_cols <- setdiff(names(P)[vapply(P, function(v) is.numeric(v) || is.logical(v), TRUE)], drop)
  base_cols <- setdiff(num_cols, link_cols)
  cats <- c("band2", "lead", "ceo_path", "role", "sr_position", "net_role", "formtype")
  C <- model.matrix(~ . - 1, data = P[, lapply(.SD, function(v) factor(fcoalesce(as.character(v), "NA"))), .SDcols = cats])
  grp <- P[, .N, by = OBJECTID]   # P is sorted by OBJECTID after the merge
  stopifnot(identical(P$OBJECTID, rep(grp$OBJECTID, grp$N)))
  # ranker (pairwise within filing) + has-CEO filing model, as the lab's best paradigm
  rank_fit <- function(cols, nm) {
    X <- cbind(as.matrix(P[, lapply(.SD, as.numeric), .SDcols = cols]), C); P[, (nm) := NA_real_]
    for (k in 1:5) {
      tr <- P$fold != k; g <- P[tr, .N, by = OBJECTID]$N
      dtr <- xgb.DMatrix(X[tr, ], label = P$y[tr]); setinfo(dtr, "group", g)
      fr <- xgb.train(list(objective = "rank:pairwise", max_depth = 3, eta = 0.05, subsample = 0.8, colsample_bytree = 0.8, nthread = 8), dtr, nrounds = 300, verbose = 0)
      fb <- xgb.train(list(objective = "binary:logistic", max_depth = 3, eta = 0.05, subsample = 0.8, colsample_bytree = 0.8, nthread = 8),
                      xgb.DMatrix(X[tr, ], label = P$y[tr]), nrounds = 300, verbose = 0)
      te <- !tr
      r <- predict(fr, xgb.DMatrix(X[te, ])); b <- predict(fb, xgb.DMatrix(X[te, ]))
      tmp <- data.table(OBJECTID = P$OBJECTID[te], r = r, b = b)
      # score = has-CEO probability (the filing's max binary score) x softmax share of the ranker
      tmp[, s := { e <- exp(r - max(r)); max(b) * e / sum(e) / max(e / sum(e)) }, by = OBJECTID]
      P[te, (nm) := tmp$s]
    }
  }
  rank_fit(base_cols, "s_base"); rank_fit(c(base_cols, link_cols), "s_link")
  cand <- P
  grid1 <- seq(0.05, 0.6, 0.05); grid2 <- c(0.7, 0.8, 0.9, 0.95, 1.01)
  nested <- function(sc) rbindlist(lapply(1:5, function(k) {
    tr <- cand[fold != k & band2 == "low"]; best <- NULL; bv <- -Inf
    for (a in grid1) for (b in grid2) { e <- lab_err(lab_decide(tr, sc, a, b)); v <- mean(e$err %in% c("right", "right_none")) - 1e-4 * mean(SEV[e$err]); if (v > bv) { bv <- v; best <- c(a, b) } }
    lab_decide(cand[fold == k], sc, best[1], best[2]) }))
  res <- rbindlist(lapply(c("s_base", "s_link"), function(m) { e <- lab_err(nested(m))[fl, on = "OBJECTID"]
    rbind(lab_score(e[band == "low"])[, set := "low band"], lab_score(e[band == "low" & grepl("network", why)])[, set := "low band, network reasons"],
          lab_score(e)[, set := "everywhere"])[, model := m] }))
  print(res); fwrite(res, file.path(LL, "LINK-TEST.csv"))
  # where does the link apply, and is the CEO-elsewhere person the label?
  cat("\nlabel CEO by link status (people with a head title, in filings with a related-org CEO):\n")
  print(P[t_head > 0 & f_n_xceo > 0, .(people = .N, label_ceo = round(100 * mean(y), 1)), by = .(ceo_down = x_ceo_down, ceo_up = x_ceo_up, ceo_side = x_ceo_side, local_head_present = f_local_head)][order(-people)])
  saveRDS(P[, .(OBJECTID, person.id, s_base, s_link)], file.path(LL, "link-oof.rds"))
}
