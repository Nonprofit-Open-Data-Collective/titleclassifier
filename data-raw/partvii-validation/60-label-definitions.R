# 60-label-definitions.R
# Do the older CEO label sets (ceo-sample, ceo-holdout; LABELING-GUIDE-ceo.md)
# and the lab labels (round 0/1; LABELING-GUIDE-round1.md, decisions A and
# 1-4) define the CEO differently? Round 0 and 1 never relabeled the older
# organizations, so no filing carries both labels. Instead this applies the
# lab guide's title rules to the older labels, and to the people the shipped
# ranker (replace mode) named wrongly in 58-vintage-compare.R (F-062).
# Needs 58-vintage-compare.R score to have run.
# Writes panel-results/ranker-breaks-lab-rules.csv.
suppressMessages(library(data.table))
REPO <- "data-raw/partvii-validation"
G <- rbindlist(lapply(c("ceo-sample","ceo-holdout"), function(s) fread(file.path(REPO, s, "consensus-original.csv"), colClasses = "character")[, set := s]), fill = TRUE)
G[, `:=`(ceo = toupper(ceo) %in% c("TRUE","Y"), pay = as.numeric(pay), hrs = as.numeric(hrs), t = toupper(title_raw))]
t0 <- function(t) gsub("VICE[- ]?PRES[A-Z]*|\\bVP\\b|\\bSVP\\b|\\bEVP\\b|PRESIDENT[- ]ELECT|PAST PRES[A-Z]*|FORMER[^,;/]*", " ", t)
G[, `:=`(
  exec = grepl("\\bCEO\\b|CHIEF EXEC|EXECUTIVE DIRECTOR|EXEC\\.? DIR|\\bED\\b", t0(t)) & !grepl("FORMER|PAST|OF FINANCE|ASSOCIATE|ASST|ASSISTANT|DEPUTY", t),
  pres = grepl("\\bPRES(IDENT)?\\b", t0(t)),
  fin  = grepl("TREAS|SECRETARY|\\bSEC\\b|RECORDER|BUSINESS (AGENT|MANAGER)|FIN(ANCIAL)? SEC|ADJUTANT", t) & !grepl("\\bPRES|\\bCEO\\b|EXECUTIVE DIRECTOR", t0(t)))]
memb <- c("union","lodge","labor","fraternal","veterans","membership","fair")
G[, member_org := grepl(paste(memb, collapse="|"), tolower(stratum))]
cat("strata:\n"); print(G[, .(filings = uniqueN(paste(org_id, year))), by = stratum][order(-filings)])
F <- G[!role %in% c("UNSURE","NONE"), .(n_ceo = sum(ceo), member = member_org[1], stratum = stratum[1],
  exec_unlab = any(exec & !ceo), paid_pres = any(pres & !ceo & pay > 0), pres_any = any(pres),
  ceo_is_fin = any(ceo & fin), set = set[1]), by = .(org_id, year)]
cat("\n== labeled filings by rule the lab guide would read differently ==\n")
print(F[, .(filings = .N,
  no_ceo = sum(n_ceo == 0),
  no_ceo_but_exec_title = sum(n_ceo == 0 & exec_unlab),        # lab: title names the CEO whatever pay/hours
  no_ceo_but_paid_president = sum(n_ceo == 0 & paid_pres),     # lab: paid president is CEO
  ceo_is_treas_sec_nonmember = sum(ceo_is_fin & !member & pres_any),  # lab: president instead
  ceo_is_treas_sec_member = sum(ceo_is_fin & member)), by = set])
# the replace-mode breaks: right under October, wrong under the shipped ranker
S <- fread(file.path(Sys.getenv("USERPROFILE"), "Documents/PARTVII/vintage/filings-scored.csv"), colClasses = list(character = "year"))
w <- dcast(S[run %in% c("old","new")], set + org_id + year + lab ~ run, value.var = c("right","pred","outcome"))
br <- w[right_old == TRUE & right_new == FALSE]
cat("\nreplace-mode breaks:", nrow(br), "\n"); print(br[, .N, by = outcome_new])
ex <- br[, .(row_id = unlist(strsplit(pred_new, ";"))), by = .(set, org_id, year, lab, outcome_new)][!row_id %in% unlist(strsplit(lab, ";"))]
ex <- G[ex, on = "row_id"]
ex[, lab_rule := fcase(exec, "exec title: lab names CEO",
                       pres & pay > 0, "paid president: lab names CEO",
                       fin & member_org, "membership org officer: lab names CEO (decision 2)",
                       grepl("PARENT|SYSTEM", t) , "system exec",
                       pres, "unpaid president: lab CEO only if leads (rule 7)",
                       fin, "treasurer/secretary: lab says never CEO",
                       default = "other")]
cat("\nwrongly named people in the breaks, by how the lab guide reads them:\n")
print(ex[, .N, by = lab_rule][order(-N)])
print(ex[lab_rule %in% c("other", "unpaid president: lab CEO only if leads (rule 7)")][, .(stratum, title_raw, pay, hrs)][order(stratum)], nrows = 80)
fwrite(ex[, .(set, org_id, year, outcome_new, row_id, person, title_raw, pay, hrs, stratum, lab_rule)],
       file.path(REPO, "panel-results", "ranker-breaks-lab-rules.csv"))
