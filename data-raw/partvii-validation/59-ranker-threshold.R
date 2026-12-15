# 59-ranker-threshold.R
# Sweep the CEO ranker's thresholds (ceo_rerank(), inst/extdata/ceo-ranker/
# thresholds.csv) on the two hand-labeled CEO sets, from the output of
# 58-vintage-compare.R run (new.parquet keeps every low-band person's
# ceo.rank.score; new-no-ranker.parquet is the same run without the ranker).
#
#   Rscript data-raw/partvii-validation/59-ranker-threshold.R
#
# For a low-band filing the ranker names its top person when the score (the
# has-CEO probability) is at least t1, and the second when theirs is at least
# t2; any other filing keeps step 09's CEOs. Thresholds are chosen on
# ceo-sample (development) and reported on ceo-holdout and on the 1,000
# random organizations (share of low-band filings that name a CEO).

suppressMessages({ library(data.table); library(arrow) })
PV   <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
OUT  <- file.path(PV, "vintage"); REPO <- "data-raw/partvii-validation"; RES <- file.path(REPO, "panel-results")
cols <- c("object.id", "person.id", "dtk.name", "dtk.comp", "title.raw", "ein", "role.primary", "role.final", "org.ceo.confidence")
base <- as.data.table(read_parquet(file.path(OUT, "new-no-ranker.parquet"), col_select = all_of(cols)))
sc   <- as.data.table(read_parquet(file.path(OUT, "new.parquet"), col_select = c("object.id", "person.id", "role.primary", "ceo.rank.score")))
sc   <- unique(sc[role.primary == TRUE & !is.na(ceo.rank.score), .(object.id, person.id, s = ceo.rank.score)])
sc[, rk := frank(-s, ties.method = "first"), by = object.id]
low  <- unique(sc$object.id)
orgs <- fread(file.path(OUT, "orgs.csv"))

G <- rbindlist(lapply(c("ceo-sample", "ceo-holdout"), function(s)
  fread(file.path(REPO, s, "consensus-original.csv"), colClasses = "character")[, `:=`(set = s, ceo = toupper(ceo) %in% c("TRUE", "Y"))]))
G <- G[!role %in% c("UNSURE", "NONE")]
nk <- function(o, n, p, t = NULL) paste(sub("^OID-", "", o), toupper(gsub("\\s+", " ", trimws(n))), round(suppressWarnings(as.numeric(p))),
                                        if (is.null(t)) "" else toupper(gsub("\\s+", " ", trimws(t))))
# the person behind each labeled row (as 26-ceo-score.R)
P <- base[role.primary == TRUE]
P[, `:=`(k1 = nk(object.id, dtk.name, dtk.comp, title.raw), k2 = nk(object.id, dtk.name, dtk.comp))]
one <- function(k) { p <- P[, .(person.id = person.id[1], n = uniqueN(person.id)), by = c(k)]; setnames(p, k, "k"); p[n == 1] }
p1 <- one("k1"); p2 <- one("k2")
G[, `:=`(k1 = nk(OBJECTID, person, pay, title_raw), k2 = nk(OBJECTID, person, pay))]
G[p1, on = c(k1 = "k"), person.id := i.person.id]
G[is.na(person.id), person.id := p2$person.id[match(k2, p2$k)]]
G <- G[!is.na(person.id)]
G[, object.id := OBJECTID]
s9 <- unique(P[role.final %in% "CEO", .(object.id, person.id)])

decide <- function(t1, t2) {
  pk <- sc[(rk == 1 & s >= t1) | (rk == 2 & s >= t2), .(object.id, person.id)]
  rbind(s9[!object.id %in% low], pk)[, ceo_pred := TRUE]
}
score <- function(pred, set_) {
  y <- G[set == set_][pred, on = c("object.id", "person.id"), ceo_pred := i.ceo_pred][is.na(ceo_pred), ceo_pred := FALSE]
  f <- y[, .(right = paste(sort(row_id[ceo]), collapse = ";") == paste(sort(row_id[ceo_pred]), collapse = ";"),
             lab_n = sum(ceo), pred_n = sum(ceo_pred), low = object.id[1] %in% low), by = .(org_id, year)]
  data.table(filings = nrow(f), right = 100 * mean(f$right), low_filings = sum(f$low), low_right = 100 * mean(f$right[f$low]),
             false_ceo = sum(f$lab_n == 0 & f$pred_n > 0), missed = sum(f$lab_n > 0 & f$pred_n == 0),
             precision = 100 * y[, sum(ceo & ceo_pred) / sum(ceo_pred)], recall = 100 * y[, sum(ceo & ceo_pred) / sum(ceo)])
}
rid <- orgs[set == "random", EIN2]
rlow <- unique(base[ein %in% rid & object.id %in% low, object.id])
grid <- CJ(t1 = c(seq(0.2, 0.95, 0.05), 1.01), t2 = c(0.9, 1.01))
sw <- rbindlist(lapply(seq_len(nrow(grid)), function(i) {
  t1 <- grid$t1[i]; t2 <- grid$t2[i]; pr <- decide(t1, t2)
  cbind(grid[i], dev = score(pr, "ceo-sample"), hold = score(pr, "ceo-holdout"),
        random_low_named = 100 * mean(rlow %in% pr$object.id))
}))
nr <- cbind(t1 = NA_real_, t2 = NA_real_,
            dev = score(s9[, ceo_pred := TRUE], "ceo-sample"), hold = score(s9[, ceo_pred := TRUE], "ceo-holdout"),
            random_low_named = 100 * mean(rlow %in% s9$object.id))
sw <- rbind(nr, sw)
best <- sw[!is.na(t1)][order(-dev.right, t1)][1]
cat("== threshold sweep (dev = ceo-sample, hold = ceo-holdout; first row = no ranker) ==\n")
print(sw[, .(t1, t2, dev_right = round(dev.right, 1), dev_low_right = round(dev.low_right, 1), dev_false = dev.false_ceo, dev_missed = dev.missed,
             hold_right = round(hold.right, 1), hold_low_right = round(hold.low_right, 1), hold_false = hold.false_ceo, hold_missed = hold.missed,
             random_low_named = round(random_low_named, 1))], nrows = 100)
cat(sprintf("\nlow-band filings: ceo-sample %d, ceo-holdout %d, random %d\n", sw$dev.low_filings[1], sw$hold.low_filings[1], length(rlow)))
cat("best on ceo-sample: t1 =", best$t1, " t2 =", best$t2, "\n")
fwrite(sw, file.path(RES, "ranker-threshold-sweep.csv"))

# ---- swap mode: the ranker changes who the CEO is, not whether there is one ----
# where step 09 named k CEOs the ranker's top k replace them; where it named
# none, the top person is added only when the has-CEO score is at least t_add
s9p <- s9[, .(object.id, person.id)]
n9 <- s9p[object.id %in% low, .N, by = object.id]
swap <- function(t_add) {
  k <- merge(sc, n9, by = "object.id", all.x = TRUE)[is.na(N), N := 0L]
  rbind(s9p[!object.id %in% low], k[(N > 0 & rk <= N) | (N == 0 & rk == 1 & s >= t_add), .(object.id, person.id)])[, ceo_pred := TRUE]
}
sm <- rbindlist(lapply(c(0.6, 0.7, 0.8, 0.9, 1.01), function(t) { pr <- swap(t)
  cbind(t_add = t, dev = score(pr, "ceo-sample"), hold = score(pr, "ceo-holdout"), random_low_named = 100 * mean(rlow %in% pr$object.id)) }))
cat("\n== swap mode (t_add = has-CEO score needed to add a CEO where step 09 named none) ==\n")
print(sm[, .(t_add, dev_right = round(dev.right, 1), dev_low_right = round(dev.low_right, 1), dev_false = dev.false_ceo, dev_missed = dev.missed,
             hold_right = round(hold.right, 1), hold_low_right = round(hold.low_right, 1), hold_false = hold.false_ceo, hold_missed = hold.missed,
             random_low_named = round(random_low_named, 1))])
fwrite(sm, file.path(RES, "ranker-swap-mode.csv"))
