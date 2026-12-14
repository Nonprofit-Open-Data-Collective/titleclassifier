# Case-by-case rule mining on step 09's low-band filings (lab paradigm: rules).
# Archetypes -> short override rules (<=3 conditions), mined by rpart on 4 folds,
# counted on the 5th; kept if out-of-fold net loss change < 0; applied in order.
suppressMessages({library(data.table); library(rpart)}); options(width = 220)
LAB <- "~/Documents/PARTVII/lab-lowband"; OUT <- file.path(LAB, "rules")
source("data-raw/partvii-validation/53-lab-low-band.R")
p <- readRDS(file.path(LAB, "cand.rds")); base <- readRDS(file.path(LAB, "baseline-err.rds"))
wilson <- function(x, n, z = 1.96) { if (n == 0) return(c(NA, NA)); ph <- x / n
  c((ph + z^2/(2*n) - z*sqrt(ph*(1-ph)/n + z^2/(4*n^2))) / (1 + z^2/n),
    (ph + z^2/(2*n) + z*sqrt(ph*(1-ph)/n + z^2/(4*n^2))) / (1 + z^2/n)) }

# ---- features (numeric only, so rpart paths are valid R) ----------------------
D <- p[band2 == "low"]
setorder(D, OBJECTID)   # keep cand row order within filing (lab_decide ties = first)
D[, `:=`(why_trans = grepl("transition", why2), why_nbr = grepl("neighboring", why2), why_net = grepl("network", why2),
         why_nopaid = grepl("^no paid", why2), why_noceo = grepl("no CEO found", why2), why_several = grepl("several CEOs", why2),
         why_pay = grepl("inferred from pay", why2), why_title = grepl("CEO title, not", why2), why_model = grepl("model path", why2),
         why_sys = grepl("system and local", why2), why_parent = grepl("no local head", why2),
         ft = hrs >= 35, prev_ceo = ceo09_prev | ceo09_next, listed_nb = listed_prev | listed_next,
         role_ceo = role %in% "CEO", lead_nopaid = lead %in% "no_paid")]
D[, `:=`(n_ft_head = sum(ft & t_head), n_off_head = sum(off & t_head), n_prev_ceo = sum(prev_ceo),
         n_ft_off_head = sum(ft & off & t_head), n_paid_head = sum(own > 0 & t_head)), by = OBJECTID]
skip <- c("OBJECTID","person.id","org_id","ein","name","title","l","y","res","band","why","band2","why2","EMP_ID","fold","yr","taxyr","round",
          "role","ceo_path","lead","formtype","subsection","ntee","sr_position","net_role","diag.th_out","diag.rules_role","ceo","s9_pick")
FEAT <- setdiff(names(D), skip)
for (v in FEAT) { x <- as.numeric(D[[v]]); x[is.na(x)] <- -1; set(D, j = v, value = x) }
D[, `:=`(sr_none = as.numeric(sr_position %in% "no schedule R"), sr_parent = as.numeric(grepl("parent|controls", sr_position)),
         net_local = as.numeric(net_role %in% c("local","member","child")))]
FEAT <- c(FEAT, "sr_none", "sr_parent")
cat("features:", length(FEAT), "\n")

# ---- engine ------------------------------------------------------------------
st_feats <- function(D, pk__) {  # state-dependent features
  D[, cur_pk := pk__][, `:=`(n_pk = sum(cur_pk), pk_tot_rank = { v <- fifelse(cur_pk, tot, -Inf); frank(-v, ties.method = "min") },
                       n_pk_former = sum(cur_pk & (t_former | t_date)), n_pk_prev = sum(cur_pk & prev_ceo), n_pk_head = sum(cur_pk & t_head)), by = OBJECTID] }
ferr <- function(D, pk__) { d <- data.table(OBJECTID = D$OBJECTID, person.id = D$person.id, l = D$l == 1, s = as.numeric(pk__))
  e <- lab_err(lab_decide(d, "s", 0.5, 0.5)); setNames(e$err, e$OBJECTID) }
LOSS <- function(err) SEV[err]
# apply a rule; returns new pick vector
apply_rule <- function(D, pk, rule) {
  st_feats(D, pk); m <- D[, eval(parse(text = rule$cond))]; m[is.na(m)] <- FALSE
  new <- pk; act <- rule$action; D[, m_ := m]
  if (act %in% c("add_uniq", "add_top")) {            # filing names no one -> name a matching person
    g <- D[, .(n0 = n_pk[1] == 0, nm = sum(m_)), by = OBJECTID]
    ok <- g[n0 & (nm == 1 | (act == "add_top" & nm >= 1)), OBJECTID]
    D[, sel := m_ & OBJECTID %in% ok][sel == TRUE, r := frank(-tot, ties.method = "first"), by = OBJECTID]
    new[D$sel & D$r == 1] <- TRUE; D[, c("sel","r") := NULL]
  } else if (act %in% c("swap_uniq", "swap_top")) {   # one person named -> replace by a matching other
    g <- D[, .(n1 = n_pk[1] == 1, nm = sum(m_ & !cur_pk)), by = OBJECTID]
    ok <- g[n1 & (nm == 1 | (act == "swap_top" & nm >= 1)), OBJECTID]
    D[, sel := m_ & !cur_pk & OBJECTID %in% ok][sel == TRUE, r := frank(-tot, ties.method = "first"), by = OBJECTID]
    f <- D$OBJECTID %in% ok; new[f] <- FALSE; new[f & D$sel & D$r == 1] <- TRUE; D[, c("sel","r") := NULL]
  } else if (act == "drop") {                         # several named -> drop matching ones, keep >= 1
    g <- D[, .(keep = sum(pk & !m_)), by = OBJECTID]; ok <- g[keep >= 1, OBJECTID]
    new[pk & D$m_ & D$OBJECTID %in% ok & D$n_pk >= 2] <- FALSE
  } else if (act == "clear") {                        # named person matches -> name no one
    ok <- D[pk & m_, unique(OBJECTID)]; new[D$OBJECTID %in% ok] <- FALSE
  }
  D[, m_ := NULL]; new }
# training set + target for rpart, per action
mine_rows <- function(D, pk, act) { st_feats(D, pk)
  if (grepl("^add", act)) list(i = which(D$n_pk == 0), y = D$l == 1)
  else if (grepl("^swap", act)) list(i = which(D$n_pk == 1 & !pk), y = D$l == 1)
  else if (act == "drop") list(i = which(D$n_pk >= 2 & pk), y = D$l == 0)
  else list(i = which(pk), y = D$l == 0) }
# mine: rpart on the rows, every node's path is a candidate condition; choose the
# best training net gain (minimum 6 fired filings).
STF <- c("n_pk", "pk_tot_rank", "n_pk_former", "n_pk_prev", "n_pk_head")
mine <- function(Dtr, pktr, act) {
  mr <- mine_rows(Dtr, pktr, act); i <- mr$i; y <- mr$y[i]
  if (length(i) < 20 || sum(y) < 5) return(NULL)
  X <- Dtr[i, c(FEAT, STF), with = FALSE]; X[, yy := factor(y)]
  w <- ifelse(y, sum(!y) / sum(y), 1)
  fit <- rpart(yy ~ ., data = X, weights = w, method = "class",
               control = rpart.control(maxdepth = 3, minbucket = 5, cp = 0.003, xval = 0))
  nodes <- as.integer(rownames(fit$frame))[-1]; if (!length(nodes)) return(NULL)
  paths <- path.rpart(fit, nodes, print.it = FALSE)
  e0 <- ferr(Dtr, pktr); best <- NULL; bg <- 0
  for (pp in paths) { cond <- paste(sub("^(.*?)(<|>=)(.*)$", "\\1 \\2 \\3", pp[-1]), collapse = " & ")
    r <- list(cond = cond, action = act); nw <- apply_rule(Dtr, pktr, r)
    ch <- unique(Dtr$OBJECTID[nw != pktr]); if (length(ch) < 6) next
    e1 <- ferr(Dtr, nw); g <- sum(LOSS(e0[ch])) - sum(LOSS(e1[ch]))
    if (g > bg) { bg <- g; best <- r } }
  best }

# ---- archetypes (order of application) ----------------------------------------
ARCH <- list(
  list(id = "A1", name = "no one named, label has a CEO (miss)",         act = "add_uniq"),
  list(id = "A2", name = "no one named (miss), several matches -> top paid", act = "add_top"),
  list(id = "B1", name = "several named, extra/former in the set",        act = "drop"),
  list(id = "C1", name = "one named, wrong person (swap)",                act = "swap_uniq"),
  list(id = "C2", name = "one named, wrong person (swap), several matches -> top paid", act = "swap_top"),
  list(id = "D1", name = "named in a board-run filing / wrong pick -> no one", act = "clear"))
# hand rules from the brief (pre-specified, not fitted)
HAND <- list(
  H1 = list(cond = "ft == 1 & off == 1 & t_head == 1", action = "add_uniq",
            words = "Step 09 names no one: pick the full-time (35+ h) person with the officer box and a head title, if unique."),
  H2 = list(cond = "(t_former == 1 | t_date == 1 | former == 1)", action = "drop",
            words = "Several CEOs named: drop those tagged former / dated, if at least one other stays."),
  H3 = list(cond = "prev_ceo == 1 & n_prev_ceo == 1", action = "add_uniq",
            words = "Step 09 names no one: pick the person step 09 named CEO (high/medium) the year before or after, if unique."),
  H4 = list(cond = "prev_ceo == 0 & n_pk_prev >= 1", action = "drop",
            words = "Several CEOs named: keep those named CEO in a neighbouring year, drop the rest."),
  H5 = list(cond = "n_pk_head == 0 & t_head == 1 & off == 1", action = "swap_uniq",
            words = "One person named who has no head title: switch to the one other person with a head title and the officer box, if unique."),
  H6 = list(cond = "n_pk_prev == 0 & prev_ceo == 1", action = "swap_uniq",
            words = "One person named who was not CEO in a neighbouring year: switch to the one other person who was (step 09, high/medium), if unique."))

pk0 <- D$s9_pick == 1
folds <- 1:5
# sequential OOF: for each test fold, mine each archetype in order on the training
# folds' current state, apply to both. Hand rules are inserted at fixed positions.
SEQ <- c("H3", "H1", "A1", "A2", "H2", "H4", "B1", "H6", "H5", "C1", "C2", "D1")
run_seq <- function(seq, keep_only = NULL) {
  log <- list(); pkt <- pk0
  for (k in folds) {
    tr <- D$fold != k; te <- D$fold == k
    Dtr <- D[tr]; Dte <- D[te]; ptr <- pk0[tr]; pte <- pk0[te]
    for (s in seq) {
      r <- if (s %in% names(HAND)) HAND[[s]] else { a <- ARCH[[which(sapply(ARCH, `[[`, "id") == s)]]; mine(Dtr, ptr, a$act) }
      if (is.null(r)) { log[[length(log)+1]] <- data.table(rule = s, fold = k, cond = NA_character_, fired = 0L, fixes = 0L, breaks = 0L, right_after = 0L, dloss = 0); next }
      e0 <- ferr(Dte, pte); nw <- apply_rule(Dte, pte, r); ch <- unique(Dte$OBJECTID[nw != pte]); e1 <- ferr(Dte, nw)
      ok0 <- e0[ch] %in% c("right","right_none"); ok1 <- e1[ch] %in% c("right","right_none")
      log[[length(log)+1]] <- data.table(rule = s, fold = k, cond = r$cond, fired = length(ch), fixes = sum(!ok0 & ok1), breaks = sum(ok0 & !ok1),
                                         right_after = sum(ok1), dloss = sum(LOSS(e1[ch])) - sum(LOSS(e0[ch])))
      ptr <- apply_rule(Dtr, ptr, r); pte <- nw
    }
    pkt[te] <- pte
  }
  list(log = rbindlist(log), pk = pkt) }

cat("\n=== pass 1: all candidate rules, sequential, out of fold ===\n")
r1 <- run_seq(SEQ)
print(r1$log[, .(rule, fold, fired, fixes, breaks, dloss, cond = substr(cond, 1, 110))])
summ <- function(lg) lg[, .(fired = sum(fired), fixes = sum(fixes), breaks = sum(breaks), right_after = sum(right_after),
   dloss = sum(dloss), folds_neg = sum(dloss < 0), folds_pos = sum(dloss > 0)), by = rule][
   , c("prec", "prec_lo", "prec_hi") := { w <- t(mapply(wilson, right_after, fired)); list(right_after / fired, w[,1], w[,2]) }][]
s1 <- summ(r1$log); print(s1)
KEEP <- s1[dloss < 0 & folds_neg >= folds_pos, rule]
cat("kept:", KEEP, "\n"); if (!length(KEEP)) stop("no rule kept")

cat("\n=== pass 2: kept rules only, in order ===\n")
r2 <- run_seq(intersect(SEQ, KEEP)); s2 <- summ(r2$log); print(s2)
# drop any rule that turned non-negative in pass 2, rerun once
KEEP2 <- s2[dloss < 0, rule]
if (!setequal(KEEP2, KEEP)) { cat("re-pruned to:", KEEP2, "\n"); r2 <- run_seq(intersect(SEQ, KEEP2)); s2 <- summ(r2$log); print(s2); KEEP <- KEEP2 }
print(r2$log[, .(rule, fold, fired, fixes, breaks, dloss, cond)])

# ---- shipped rule text: mined on all development data, in order ----------------
cat("\n=== shipped rules (mined on all folds, in order) ===\n")
pa <- pk0; shipped <- list()
for (s in intersect(SEQ, KEEP)) {
  r <- if (s %in% names(HAND)) HAND[[s]] else { a <- ARCH[[which(sapply(ARCH, `[[`, "id") == s)]]; mine(D, pa, a$act) }
  shipped[[s]] <- r; cat(s, r$action, ":", r$cond, "\n"); pa <- apply_rule(D, pa, r) }
saveRDS(list(shipped = shipped, pass1 = s1, pass2 = s2, log1 = r1$log, log2 = r2$log), file.path(OUT, "rules-fit.rds"))

# ---- outputs -------------------------------------------------------------------
oof <- p[, .(OBJECTID, person.id, l, band2, p = as.numeric(s9_pick))]
key <- D[, .(OBJECTID, person.id, pnew = as.numeric(r2$pk))]
oof[key, on = c("OBJECTID", "person.id"), p := i.pnew]
saveRDS(oof[, .(OBJECTID, person.id, p)], file.path(OUT, "oof.rds"))
fl <- readRDS(file.path(LAB, "filings.rds"))
e <- lab_err(lab_decide(oof[, .(OBJECTID, person.id, l, score = p)], "score", 0.5, 0.5))[fl[, .(OBJECTID, band, why)], on = "OBJECTID"]
res <- rbind(lab_score(base)[, `:=`(model = "step 09 baseline", band = "all")],
             lab_score(base, "band")[, model := "step 09 baseline"],
             lab_score(e)[, `:=`(model = "step 09 + rules (router: low band only)", band = "all")],
             lab_score(e, "band")[, model := "step 09 + rules (router: low band only)"], fill = TRUE)
setcolorder(res, c("model", "band")); print(res)
fwrite(res, file.path(OUT, "results.csv"))
# fixes / breaks by why2 x error type
cmp <- merge(base[band == "low", .(OBJECTID, why, err0 = err)], e[, .(OBJECTID, err1 = err)], by = "OBJECTID")
cmp[, why_s := sub(";.*", "", why)]
ch <- cmp[err0 != err1]
cat("\nchanged low-band filings, by reason and error before -> after:\n")
print(ch[, .N, by = .(why_s, err0, err1)][order(-N)])
fwrite(ch[, .N, by = .(why_s, err0, err1)][order(-N)], file.path(OUT, "changes-by-why.csv"))
cat("\nremaining low-band errors by reason:\n")
print(cmp[!err1 %in% c("right","right_none"), .N, by = .(why_s, err1)][order(-N)])
fwrite(cmp[!err1 %in% c("right","right_none"), .N, by = .(why_s, err1)][order(-N)], file.path(OUT, "remaining-errors.csv"))
