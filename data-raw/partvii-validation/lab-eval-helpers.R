# lab-eval-helpers.R
# The refinement lab's evaluator (FEATURES-DESIGN.md sections 13-14). Every
# model, starting with today's step 09 ("model 0", 37-baseline-eval.R), is
# scored by the same code, on the same labels and splits.
#
# A model's predictions are one row per person per filing:
#   ein, taxyr, OBJECTID, name (as filed), title.raw,
#   role       BOARD / CEO / OFFICER / MANAGER / PROFESSIONAL / STAFF
#   ceo_path   how the CEO was named (step 09: designated, imputed, thesaurus,
#              model...); NA for non-CEOs. The confidence table is by path.
#   p_ceo      optional score, for precision-at-coverage curves
#
# Labels:
#   ceo-sample, ceo-holdout (F-031/F-033): whole filings, every row labeled
#     with a role and a CEO flag, matched to predictions by filing + name.
#   gold-v2 (F-022): a 312-row sample of 2010-12 rows with roles, matched by
#     filing + title (no names).
#   round-0 (36-label-round0.R), when labeled: whole organization timelines.
# The legacy labels are purposive, so they are reported unweighted and apart
# from round-0, whose labels carry design probabilities.

suppressMessages(library(data.table))
LAB_SEVERITY <- c(swap = 5, miss = 3, extra = 1, "CEO in board-run" = 0.1, "right" = 0, "right: none" = 0)
lab_norm <- function(s) gsub("[^A-Z]", "", toupper(fcoalesce(as.character(s), "")))

lab_labels <- function(here = "data-raw/partvii-validation") {
  ceo <- rbind(fread(file.path(here, "ceo-sample", "consensus.csv"))[, set := "ceo-sample"],
               fread(file.path(here, "ceo-holdout", "consensus.csv"))[, set := "ceo-holdout"], fill = TRUE)
  ceo[, `:=`(key = paste(OBJECTID, lab_norm(person)), lab_ceo = ceo %in% TRUE, lab_role = role)]
  gold <- fread(file.path(here, "gold-check", "gold-v2.csv"))
  gold[, `:=`(tkey = paste(OBJECTID, substr(lab_norm(title.raw), 1, 12)), lab_role = role)]
  list(ceo = ceo, gold = gold)
}

# Wilson lower bound of a proportion
lab_wilson_lo <- function(x, n, z = 1.96) ifelse(n == 0, NA_real_,
  (x / n + z^2 / (2 * n) - z * sqrt(x / n * (1 - x / n) / n + z^2 / (4 * n^2))) / (1 + z^2 / n))

# cluster bootstrap by organization: a 95% interval for a filing-level mean
lab_boot <- function(v, cluster, B = 1000, seed = 1) {
  set.seed(seed); u <- unique(cluster); s <- split(v, cluster)
  m <- vapply(seq_len(B), function(b) mean(unlist(s[sample(u, replace = TRUE)])), 0)
  unname(quantile(m, c(0.025, 0.975), na.rm = TRUE))
}

lab_eval <- function(pred, labels, model = "model", splits = NULL) {
  pred <- as.data.table(pred)
  pred[, `:=`(key = paste(OBJECTID, lab_norm(name)), tkey = paste(OBJECTID, substr(lab_norm(title.raw), 1, 12)))]
  lc <- copy(labels$ceo)
  lc[pred[!duplicated(key)], on = "key", `:=`(ein = i.ein, taxyr2 = i.taxyr, role_p = i.role, ceo_path = i.ceo_path, p_ceo = i.p_ceo)]
  match_rate <- lc[, mean(!is.na(role_p))]
  m <- lc[!is.na(role_p)]
  if (!is.null(splits)) m[splits, on = "ein", split := i.split]
  if (!"split" %in% names(m)) m[, split := "all"]
  m[, p_is_ceo := role_p == "CEO"]

  # 1. CEO task, per filing, by the severity of section 14
  fe <- m[, .(lab_has = any(lab_ceo), s_has = any(p_is_ceo), hit = any(lab_ceo & p_is_ceo),
              s_wrong = any(p_is_ceo & !lab_ceo)), by = .(OBJECTID, ein, set, split)]
  fe[, err := fcase(!lab_has & !s_has, "right: none", lab_has & hit & !s_wrong, "right",
                    lab_has & !hit & s_has, "swap", lab_has & !s_has, "miss",
                    lab_has & hit & s_wrong, "extra", !lab_has & s_has, "CEO in board-run")]
  fe[, loss := LAB_SEVERITY[err]]
  summ <- fe[, {
    ci <- lab_boot(as.numeric(err %in% c("right", "right: none")), ein)
    .(filings = .N, orgs = uniqueN(ein), ceo_right = round(100 * mean(err %in% c("right", "right: none")), 1),
      ci_lo = round(100 * ci[1], 1), ci_hi = round(100 * ci[2], 1),
      swap = sum(err == "swap"), miss = sum(err == "miss"), extra = sum(err == "extra"),
      board_run = sum(err == "CEO in board-run"), loss_per_100 = round(100 * mean(loss), 1)) }, by = .(split, set)]
  # 2. confidence by decision path: precision of each way of naming a CEO,
  #    against the 99% auto-accept target (Wilson lower bound)
  conf <- m[p_is_ceo == TRUE, .(named = .N, correct = sum(lab_ceo)), by = .(ceo_path = fcoalesce(ceo_path, "?"))]
  conf[, `:=`(precision = round(100 * correct / named, 1), lo95 = round(100 * lab_wilson_lo(correct, named), 1))]
  conf[, auto_accept_99 := fifelse(lo95 >= 99, "yes", fifelse(precision >= 99, "not yet proven", "no"))]
  setorder(conf, -named)
  # 3. board: recall and precision of BOARD (a DUAL label is a board seat)
  m[, `:=`(lab_board = lab_role %in% c("BOARD", "DUAL"), p_board = role_p == "BOARD")]
  board <- m[, .(rows = .N, recall = round(100 * sum(lab_board & p_board) / sum(lab_board), 1),
                 precision = round(100 * sum(lab_board & p_board) / sum(p_board), 1)), by = .(split, set)]
  # 4. role, row level (labels with a single role), ceo-sets and gold-v2
  rr <- m[lab_role %in% c("BOARD", "CEO", "OFFICER", "MANAGER", "STAFF", "PROFESSIONAL"),
          .(rows = .N, agree = round(100 * mean(lab_role == role_p), 1)), by = .(split, set)]
  g <- copy(labels$gold)
  g[pred[!duplicated(tkey)], on = "tkey", `:=`(role_p = i.role, ein = i.ein)]
  gm <- g[!is.na(role_p) & lab_role %in% c("BOARD", "CEO", "OFFICER", "MANAGER", "STAFF", "PROFESSIONAL")]
  if (!is.null(splits)) gm[splits, on = "ein", split := i.split] else gm[, split := "all"]
  rr <- rbind(rr, gm[, .(set = "gold-v2", rows = .N, agree = round(100 * mean(lab_role == role_p), 1)), by = split], use.names = TRUE)
  confusion <- dcast(m[lab_role %in% c("BOARD", "CEO", "OFFICER", "MANAGER", "STAFF", "PROFESSIONAL", "DUAL")],
                     lab_role ~ role_p, fun.aggregate = length)
  list(model = model, match_rate = match_rate, gold_matched = nrow(gm), ceo = summ, errors = fe,
       confidence = conf, board = board, role = rr, confusion = confusion)
}

lab_print <- function(e) {
  cat(sprintf("== %s: labeled rows matched %.1f%%; gold-v2 rows matched %d ==\n", e$model, 100 * e$match_rate, e$gold_matched))
  cat("\nCEO task per filing (ceo_right with an org-cluster bootstrap 95% CI; loss = severity per 100 filings):\n"); print(e$ceo)
  cat("\nconfidence by decision path (auto-accept needs the Wilson lower bound >= 99%):\n"); print(e$confidence)
  cat("\nboard:\n"); print(e$board)
  cat("\nrole agreement, row level:\n"); print(e$role)
  cat("\nconfusion (rows = label, cols = model):\n"); print(e$confusion)
}
