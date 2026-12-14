# 01-features.R: feature matrix for the boosting paradigm (lab-lowband/boost)
# Writes boost/X.rds: list(key = data.table of OBJECTID/person.id/l/fold/band2, X = numeric matrix,
#   F = filing-level matrix for the has-CEO model, fkey = filing key).
suppressMessages(library(data.table))
LAB <- "~/Documents/PARTVII/lab-lowband"
p <- readRDS(file.path(LAB, "cand.rds"))
setorder(p, OBJECTID, person.id)   # rows contiguous by filing (needed for ranking groups)

forbidden <- c("l", "y", "res", "band", "why", "OBJECTID", "person.id", "org_id", "ein", "name", "EMP_ID",
               "title", "fold", "round", "taxyr", "yr")
cats <- c("role", "ceo_path", "lead", "formtype", "subsection", "ntee", "band2", "diag.rules_role", "diag.th_out",
          "sr_position", "net_role")
num_cols <- setdiff(names(p), c(forbidden, cats, "why2"))

# extra within-filing features (no label information)
p[, `:=`(pceo_rank = frank(-diag.p_CEO, ties.method = "min"), pceo_gap = diag.p_CEO - max(diag.p_CEO),
         n_s9 = sum(s9_pick), tenure_rank = frank(-fifelse(is.na(tenure), -1, tenure), ties.method = "min"),
         n_ceo09_nb = sum(ceo09_prev | ceo09_next), nb_ceo = as.integer(ceo09_prev | ceo09_next),
         n_tru = sum(tru), n_off = sum(off), n_key = sum(key), hrel_rank = frank(-hrel, ties.method = "min"),
         tot_pct = if (max(tot) > 0) tot / max(tot) else 0 * tot), by = OBJECTID]
num_cols <- c(num_cols, "pceo_rank", "pceo_gap", "n_s9", "tenure_rank", "n_ceo09_nb", "nb_ceo", "n_tru", "n_off",
              "n_key", "hrel_rank", "tot_pct")
num_cols <- unique(num_cols)

X <- as.matrix(p[, lapply(.SD, as.numeric), .SDcols = num_cols])
# one-hot categoricals (levels with >= 30 rows; NA kept as its own level)
oh <- list()
for (v in cats) {
  x <- fifelse(is.na(p[[v]]), "NA", as.character(p[[v]]))
  tb <- table(x); lv <- names(tb)[tb >= 30]
  for (L in lv) oh[[paste0(v, "=", make.names(L))]] <- as.numeric(x == L)
}
# why2: split compound reasons into component flags
parts <- strsplit(fifelse(is.na(p$why2), "", p$why2), "; ", fixed = TRUE)
comp <- table(unlist(lapply(parts, unique)))
comp <- names(comp)[comp >= 30 & names(comp) != ""]
for (cpt in comp) oh[[paste0("why2:", make.names(substr(cpt, 1, 40)))]] <- vapply(parts, function(z) cpt %in% z, logical(1)) * 1
X <- cbind(X, do.call(cbind, oh))
colnames(X) <- make.unique(colnames(X))

# filing-level matrix for the has-CEO model: filing columns + max/sum of person columns
pdt <- as.data.table(X); pdt[, OBJECTID := p$OBJECTID]
pers_cols <- c("own", "rel", "hrs", "off", "key", "former", "t_ceo", "t_pres", "t_ed", "t_admin", "t_gm", "t_head",
               "t_chair", "t_interim", "diag.p_CEO", "diag.p_OFFICER", "diag.p_MANAGER", "diag.p_STAFF", "s9_pick",
               "ceo09_prev", "ceo09_next", "n_ceo09_hm", "tenure", "rel_share", "shared", "sys_exec", "sys_top", "apex_top")
pers_cols <- intersect(pers_cols, colnames(X))
fil_cols <- setdiff(colnames(X), pers_cols)
fil_cols <- fil_cols[!grepl("^(role|ceo_path|diag\\.rules_role|diag\\.th_out)=|_rank$|_pct$|own_gap|rel_share|diag\\.", fil_cols)]
Fmax <- pdt[, lapply(.SD, function(v) suppressWarnings(max(v, na.rm = TRUE))), by = OBJECTID, .SDcols = pers_cols]
setnames(Fmax, pers_cols, paste0("max_", pers_cols))
Fsum <- pdt[, lapply(.SD, function(v) sum(v, na.rm = TRUE)), by = OBJECTID,
            .SDcols = intersect(c("t_head", "t_ceo", "s9_pick", "ceo09_prev", "ceo09_next", "key", "off"), pers_cols)]
setnames(Fsum, names(Fsum)[-1], paste0("sum_", names(Fsum)[-1]))
Ffil <- pdt[, lapply(.SD, `[`, 1), by = OBJECTID, .SDcols = fil_cols]
Fd <- Reduce(function(a, b) merge(a, b, by = "OBJECTID"), list(Ffil, Fmax, Fsum))
for (j in names(Fd)[-1]) set(Fd, which(!is.finite(Fd[[j]])), j, NA_real_)
fkey <- p[, .(fold = fold[1], band2 = band2[1], has = as.integer(any(l))), by = OBJECTID]
Fd <- Fd[fkey[, .(OBJECTID)], on = "OBJECTID"]
F <- as.matrix(Fd[, -1])

key <- p[, .(OBJECTID, person.id, l, fold, band2)]
saveRDS(list(key = key, X = X, F = F, fkey = fkey), file.path(LAB, "boost", "X.rds"))
cat("person features", ncol(X), "filing features", ncol(F), "rows", nrow(X), "filings", nrow(F), "\n")
