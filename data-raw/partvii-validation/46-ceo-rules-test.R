# 46-ceo-rules-test.R
# Tests candidate CEO rules (F-046) as a layer over model 0's CEO picks, on the
# round-1 labels, scored like 40-round0-score.R (CEO per filing, as persons).
#
#   R1  A paid (pay > 0, 35+ h/wk) president is the CEO, in filings with no
#       Schedule R ties (the filer neither lists related exempt organizations
#       nor is listed by one). Replaces a non-designated model pick.
#   R1n The same inside networks, but only for an unqualified president title
#       (no unit, market, region, hospital or SVP qualifier).
#   R2  Never pick a clinical title by pay: an imputed clinical pick is
#       replaced by the best-paid non-clinical, non-former person with the
#       officer box (or none).
#   R3  The same for a former officer picked by pay.
#   X   Never-CEO families (47, F-048): an imputed pick with a clinical, legal,
#       academic, IT, HR/marketing or development title is re-imputed; finance
#       and operations titles only when another candidate exists.
#   R4  Networks: best-paid full-time executive title, else the unpaid system CEO.
#   N   Networks: a title whose unit qualifier matches the filer name (words or
#       acronym), not a related organization, is the CEO. (Tested; rejected.)
#
#   LAB_ROUND=1 Rscript data-raw/partvii-validation/46-ceo-rules-test.R

suppressMessages({ library(data.table); library(arrow) })
source("data-raw/partvii-validation/lab-eval-helpers.R")
PV    <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
ROUND <- as.integer(Sys.getenv("LAB_ROUND", "1"))
LAB <- file.path(PV, "lab-panel"); KEYD <- file.path(PV, sprintf("round%d", ROUND))

lab <- fread(file.path(KEYD, "consensus.csv"), colClasses = list(character = c("board_role", "ceo_note")))
lab[, ceo := ceo %in% c(TRUE, "TRUE", "Y")]
orgs <- fread(file.path(LAB, sprintf("label-round%d-orgs.csv", ROUND)))
lab[orgs, on = "ein", `:=`(holdout = i.holdout, w = 1 / i.p_label)]
lab <- lab[holdout == FALSE]
rk <- fread(file.path(KEYD, "row-key.csv"))
lab[rk, on = "row_id", `:=`(pay = i.pay, hrs = i.hrs, formtype = i.formtype)]
pp <- as.data.table(read_parquet(file.path(LAB, "people.parquet"),
        col_select = c("OBJECTID", "TABLE_ID", "role.final", "role.ceo", "officer.x")))
lab[pp, on = c("OBJECTID", "TABLE_ID"), `:=`(p_ceo0 = i.role.final %in% "CEO", path0 = i.role.ceo, officer = i.officer.x %in% 1)]
lab[is.na(p_ceo0), `:=`(p_ceo0 = FALSE, officer = FALSE)]
lab[, `:=`(pkey = lab_norm(person), T = toupper(fcoalesce(title_raw, "")))]

# filing context: staffed (F-044) and Schedule R ties
p1 <- fread(file.path(KEYD, "filing-part1.csv"))
st <- lab[, .(pay = max(pay), hrs = max(hrs), ez = toupper(formtype[1]) %in% c("990EZ", "990-EZ")), by = .(OBJECTID, pkey)][
  , .(paid_p7 = sum(pay > 0), fulltime = any(pay > 0 & hrs >= 35), ez = ez[1]), by = OBJECTID]
st[p1, on = "OBJECTID", employees := i.employees]
st[, staffed := fifelse(ez | is.na(employees), as.numeric(paid_p7), employees) >= 3 & fulltime]
sr <- rbindlist(lapply(list.files(file.path(PV, "schedr"), "^SR-P02.*parquet$", full.names = TRUE), function(f)
  as.data.table(read_parquet(f, col_select = c("ORG_EIN", "ORG_NAME_L1", "TAX_YEAR", "SR_02_RLTD_ORG_EIN", "SR_02_RLTD_ORG_NAME_L1")))))
sr[, `:=`(taxyr = as.integer(TAX_YEAR), rel = gsub("\\D", "", SR_02_RLTD_ORG_EIN))]
lab[, e9 := gsub("\\D", "", ein)]
ties <- unique(rbind(sr[ORG_EIN %in% lab$e9, .(e9 = ORG_EIN, taxyr)], sr[rel %in% lab$e9, .(e9 = rel, taxyr)]))
ties[, sr_tie := TRUE]
lab[st, on = "OBJECTID", staffed := i.staffed][ties, on = c("e9", "taxyr"), sr_tie := i.sr_tie]
lab[is.na(sr_tie), sr_tie := FALSE]
# the package-side network gate: step 09 sees Part VII column D (pay from
# related organizations) and related hours, not Schedule R
rl <- fread(file.path(KEYD, "p7-related.csv"), colClasses = list(character = c("OBJECTID", "TABLE_ID")))
rl[, rel_any := suppressWarnings(as.numeric(comp_rltd)) %in% NA == FALSE & as.numeric(comp_rltd) > 0 |
                suppressWarnings(as.numeric(hrs_rltd)) %in% NA == FALSE & as.numeric(hrs_rltd) > 0]
lab[rl[, .(rel_any = any(rel_any)), by = OBJECTID], on = "OBJECTID", rel_pay := i.rel_any]
lab[is.na(rel_pay), rel_pay := FALSE]
cat("network gate agreement (filings): Schedule R tie x related pay in Part VII\n")
print(unique(lab[, .(OBJECTID, sr_tie, rel_pay, staffed)])[staffed == TRUE, .N, by = .(sr_tie, rel_pay)])

# title patterns
lab[, `:=`(
  pres     = grepl("\\bPRES(IDENT)?\\b", T) & !grepl("VICE|\\bVP\\b|PAST|FORMER|\\bEX\\b|ELECT|ASST|ASSISTANT|MEDICAL STAFF|AUXILIARY|GUILD", T),
  unit     = grepl("MARKET|REGION|DIVISION|HOSPITAL|CAMPUS|\\bSVP\\b|SENIOR VICE|\\bEVP\\b| OF [A-Z]|[-,/] *[A-Z]{2,}", T) &
             !grepl("^PRES(IDENT)?\\s*[-/,&]\\s*(AND\\s+)?(CEO|CHIEF EXECUTIVE|DIRECTOR|TRUSTEE|BOARD|SECRETARY|TREASURER)\\b", T),
  clinical = grepl("PHYSICIAN|MEDICAL|NURS|CLINICAL|\\bMD\\b|SURG|PHARM|ONCOLOG|RADIOLOG|CARDIO|ANESTH|PSYCHIAT", T) &
             !grepl("CHIEF EXECUTIVE|\\bCEO\\b|PRESIDENT|ADMINISTRATOR", T),
  former   = grepl("FORMER|\\bPAST\\b|\\bEX[- ]|RETIRED|TERMED", T))]
# never-CEO families (47-never-ceo-families.R, F-048): never imputed by pay.
# Finance and operations only fall back when no other candidate exists.
exec_re <- "\\b(CEO|CHIEF EXECUTIVE|PRESIDENT|EXECUTIVE DIRECTOR|ADMINISTRATOR|HEAD OF SCHOOL|SUPERINTENDENT|GENERAL MANAGER|MANAGING DIRECTOR)\\b"
never_re <- paste("PHYSICIAN|\\bMD\\b|DOCTOR|SURGEON|HOSPITALIST|RADIOLOG|ANESTHESI|PATHOLOG|ONCOLOG|CARDIOLOG|PSYCHIATR|PEDIATRIC|NEUROLOG",
                  "MEDICAL DIRECTOR|CHIEF MEDICAL|\\bCMO\\b|MEDICAL AFFAIRS|CHIEF OF (STAFF|MEDICINE|SURGERY)|DIVISION CHIEF",
                  "NURS|\\bRN\\b|\\bCNO\\b|\\bCRNA\\b|PHARMAC|DENTIST|DENTAL|THERAPIST|PSYCHOLOGIST|OPTOMETR|VETERINAR|PODIATR",
                  "COUNSEL|ATTORNEY|LAWYER|LEGAL|PROFESSOR|FACULTY|\\bDEAN\\b|PROVOST|LECTURER|RESEARCH|SCIENTIST",
                  "INFORMATION OFFICER|TECHNOLOGY|\\bCTO\\b|SOFTWARE|ENGINEER|INFORMATICS|HUMAN RESOURCES|\\bHR\\b|MARKETING|COMMUNICATIONS|SALES",
                  "DEVELOPMENT|ADVANCEMENT|FUNDRAIS|PHILANTHROP", sep = "|")
fin_re <- "\\bCFO\\b|CHIEF FINANCIAL|FINANCE|FINANCIAL OFFICER|CONTROLLER|COMPTROLLER|\\bCOO\\b|CHIEF OPERATING|OPERATIONS"
lab[, `:=`(never = grepl(never_re, T) & !grepl(exec_re, T), finops = grepl(fin_re, T) & !grepl(exec_re, T) & !grepl("TREASURER|SECRETARY", T))]

# ---- unit-name matching (network filings) ------------------------------------
# A title's qualifier ("PRESIDENT, EASTERN REGION", "SFMC-PRESIDENT CEO",
# "PRES & CEO SJHS") names the unit the person heads. It is matched against the
# filer's own name (words or acronym) and the names of its Schedule R related
# organizations: a match to the filer marks the filer's own head; a match only
# to a related organization marks the head of another organization (rule 8).
stop_w <- c("THE", "OF", "AND", "INC", "INCORPORATED", "CORP", "CORPORATION", "LLC", "CO", "FOR", "AT", "A", "AN", "IN")
gen_w  <- c("HEALTH", "HOSPITAL", "HOSPITALS", "MEDICAL", "CENTER", "CENTRE", "SYSTEM", "SYSTEMS", "CARE", "HEALTHCARE",
            "SERVICES", "SERVICE", "FOUNDATION", "COMMUNITY", "REGIONAL", "SAINT", "ST", "NETWORK", "GROUP", "ASSOCIATION",
            "PARTNERS", "HOLDINGS", "CORPORATE", "NATIONAL", "AMERICA", "AMERICAN", "UNITED", "COUNTY", "MEMORIAL", "GENERAL",
            "UNIVERSITY", "COLLEGE", "SCHOOL", "CHURCH", "HOME", "HOMES", "LIVING", "SENIOR", "PHYSICIANS", "CLINIC", "TRUST", "FUND")
role_w <- c("PRESIDENT", "PRES", "CEO", "CHIEF", "EXECUTIVE", "OFFICER", "ADMINISTRATOR", "ADMIN", "DIRECTOR", "SR", "SENIOR",
            "SVP", "EVP", "VP", "VICE", "AND", "THE", "OF", "TRUSTEE", "BOARD", "MEMBER", "CHAIR", "CHAIRMAN", "SECRETARY", "TREASURER",
            "INTERIM", "ACTING", "EX", "OFFICIO", "THRU", "THROUGH", "UNTIL", "BEGINNING", "BEG", "EFFECTIVE", "AS", "FROM", "TO", "END",
            "ENDED", "START", "STARTED", "COO", "CFO", "OPERATIONS", "OPERATING", "FORMER", "PAST", "DIR", "MANAGING", "GENERAL", "MANAGER")
unit_w <- c("MARKET", "REGION", "REGIONAL", "DIVISION", "SYSTEM", "CORPORATE", "NETWORK", "GROUP", "MINISTRY", "PARENT")
toks <- function(x) { w <- strsplit(gsub("[^A-Z]+", " ", toupper(x)), " +"); lapply(w, function(v) v[nzchar(v)]) }
acro <- function(x) vapply(toks(x), function(v) { v <- v[!v %in% stop_w]; if (length(v) < 2) "" else paste(substr(v, 1, 1), collapse = "") }, "")
sig  <- function(x) lapply(toks(x), function(v) v[!v %in% c(stop_w, gen_w) & nchar(v) >= 3])
onames <- unique(as.data.table(read_parquet(file.path(LAB, "people.parquet"), col_select = c("OBJECTID", "org.name"))), by = "OBJECTID")
lab[onames, on = "OBJECTID", org_name := i.org.name]
rel_names <- unique(rbind(sr[ORG_EIN %in% lab$e9, .(e9 = ORG_EIN, taxyr, rname = SR_02_RLTD_ORG_NAME_L1, rein = rel)],
                          sr[rel %in% lab$e9, .(e9 = rel, taxyr, rname = ORG_NAME_L1, rein = ORG_EIN)]))[rein != e9]
lab[, `:=`(exec = grepl("\\b(PRES(IDENT)?|CEO|CHIEF EXECUTIVE|ADMINISTRATOR|EXECUTIVE DIRECTOR)\\b", T) &
                  !grepl("VICE|\\bVP\\b|ASST|ASSISTANT|ELECT|MEDICAL STAFF|AUXILIARY", T),
           m_filer = FALSE, m_rel = FALSE, unit_generic = FALSE)]
qtok <- lapply(toks(lab$T), function(v) v[!v %in% role_w & nchar(v) >= 2])
lab[, unit_generic := vapply(qtok, function(v) any(v %in% unit_w), TRUE)]
for (ob in lab[sr_tie == TRUE & exec == TRUE, unique(OBJECTID)]) {
  r  <- which(lab$OBJECTID == ob & lab$exec)
  fn <- lab$org_name[r[1]]; fs <- sig(fn)[[1]]; fa <- acro(fn)
  rn <- rel_names[e9 == lab$e9[r[1]] & taxyr == lab$taxyr[r[1]], rname]
  rs <- setdiff(unique(unlist(sig(rn))), fs); ra <- setdiff(acro(rn), c("", fa))
  for (k in r) {
    q <- qtok[[k]]; if (!length(q)) next
    hitf <- any(q %in% fs) || (nchar(fa) >= 2 && any(q == fa))
    hitr <- any(q %in% rs) || any(q %in% ra) || (!hitf && any(q %in% unit_w))
    lab[k, `:=`(m_filer = hitf, m_rel = hitr & !hitf)]
  }
}
cat("network exec rows:", lab[sr_tie == TRUE & exec == TRUE, .N], "; qualifier matches filer:", lab[m_filer == TRUE, .N],
    "; matches a related org only:", lab[m_rel == TRUE, .N], "\n")
cat("label CEO rate: filer-matched", lab[m_filer == TRUE, round(100 * mean(ceo), 1)], "%; related-only",
    lab[m_rel == TRUE, round(100 * mean(ceo), 1)], "%\n")

apply_rules <- function(d, rules) {
  d <- copy(d); d[, `:=`(p_ceo = p_ceo0, path = fcoalesce(path0, "?"))]
  pick_one <- function(ob, cand_rows, new_path) {
    d[OBJECTID == ob, p_ceo := FALSE]
    if (length(cand_rows)) d[cand_rows, `:=`(p_ceo = TRUE, path = new_path)]
  }
  for (ob in unique(d$OBJECTID)) {
    f <- which(d$OBJECTID == ob); P <- d[f]
    nondes <- !any(P$p_ceo & P$path == "designated")
    if ("X" %in% rules && any(P$p_ceo & P$path == "imputed" & (P$never | P$finops))) {
      ok  <- which(!P$never & !P$finops & !P$former & P$officer & P$pay > 0 & (P$hrs >= 15 | P$pay >= 25000))
      ok2 <- which(!P$never & P$finops & P$officer & P$pay > 0)
      bad <- P$p_ceo & P$path == "imputed" & (P$never | (P$finops & length(ok) > 0))
      if (any(bad)) {
        pick_one(ob, if (length(ok)) f[ok[which.max(P$pay[ok])]] else if (length(ok2)) f[ok2[which.max(P$pay[ok2])]] else integer(), "X re-imputed")
        P <- d[f]
      }
    }
    if (any(c("R2", "R3") %in% rules) && any(P$p_ceo & P$path == "imputed")) {
      bad <- P$p_ceo & P$path == "imputed" & (("R2" %in% rules & P$clinical) | ("R3" %in% rules & P$former))
      if (any(bad)) {
        ok <- which(!P$clinical & !P$former & P$officer & P$pay > 0)
        pick_one(ob, if (length(ok)) f[ok[which.max(P$pay[ok])]] else integer(), "re-imputed")
        P <- d[f]
      }
    }
    if ("N" %in% rules && P$sr_tie[1] && !any(P$p_ceo & P$path == "designated" & !P$m_rel)) {
      loc <- which(P$exec & P$m_filer & !P$m_rel & !P$former)
      if (length(loc)) { pick_one(ob, f[loc[which.max(P$pay[loc])]], "N unit = filer"); next }
    }
    if ("N" %in% rules && P$sr_tie[1] && any(P$p_ceo & P$exec & P$m_rel)) {
      loc <- which(P$exec & P$m_filer & !P$m_rel & !P$former)
      if (length(loc)) { pick_one(ob, f[loc[which.max(P$pay[loc])]], "N unit = filer"); next }
    }
    if (nondes && "R4" %in% rules && P$sr_tie[1]) {
      ex <- grepl("\\b(PRES(IDENT)?|CEO|CHIEF EXECUTIVE|ADMINISTRATOR|EXECUTIVE DIRECTOR)\\b", P$T) &
            !grepl("VICE|\\bVP\\b|ASST|ASSISTANT|FORMER|PAST|INTERIM|ELECT|MEDICAL STAFF|AUXILIARY", P$T)
      loc <- which(ex & P$pay > 0 & P$hrs >= 35)
      if (length(loc)) { pick_one(ob, f[loc[which.max(P$pay[loc])]], "R4 network: local head"); next }
      sys <- which(ex & P$pay == 0 & grepl("\\b(CEO|CHIEF EXECUTIVE)\\b", P$T))
      if (length(sys)) { pick_one(ob, f[sys[1]], "R4 network: system CEO"); next }
    }
    if (nondes && "R1p" %in% rules && !P$rel_pay[1]) {
      c1 <- which(P$pres & P$pay > 0 & P$hrs >= 35)
      if (length(c1)) { pick_one(ob, f[c1[which.max(P$pay[c1])]], "R1p paid president"); next }
    }
    if (nondes && "R1" %in% rules && !P$sr_tie[1]) {
      c1 <- which(P$pres & P$pay > 0 & P$hrs >= 35)
      if (length(c1)) pick_one(ob, f[c1[which.max(P$pay[c1])]], "R1 paid president")
    } else if (nondes && "R1n" %in% rules && P$sr_tie[1]) {
      c1 <- which(P$pres & !P$unit & P$pay > 0 & P$hrs >= 35)
      if (length(c1)) pick_one(ob, f[c1[which.max(P$pay[c1])]], "R1n paid president, network")
    }
  }
  d
}

score <- function(d, label) {
  fe <- d[, { L <- unique(pkey[ceo]); S <- unique(pkey[p_ceo])
    .(lab_has = length(L) > 0, s_has = length(S) > 0, hit = length(intersect(L, S)) > 0,
      s_wrong = length(setdiff(S, L)) > 0, staffed = staffed[1], w = w[1]) }, by = .(ein, OBJECTID)]
  fe[, err := fcase(!lab_has & !s_has, "right: none", lab_has & hit & !s_wrong, "right", lab_has & !hit & s_has, "swap",
                    lab_has & !s_has, "miss", lab_has & hit & s_wrong, "extra", !lab_has & s_has, "board-run")]
  fe[, ok := err %in% c("right", "right: none")]
  tab <- function(z, sub) z[, .(model = label, subset = sub, filings = .N, ceo_right = round(100 * mean(ok), 1),
                                ceo_right_w = round(100 * sum(ok * w) / sum(w), 1), swap = sum(err == "swap"),
                                miss = sum(err == "miss"), extra = sum(err == "extra"), board_run = sum(err == "board-run"),
                                loss_per_100 = round(100 * mean(LAB_SEVERITY[sub("board-run", "CEO in board-run", err)]), 1))]
  cp <- d[p_ceo == TRUE, .(correct = any(ceo)), by = .(OBJECTID, pkey, path, staffed)]
  conf <- cp[, .(named = .N, precision = round(100 * mean(correct), 1),
                 lo95 = round(100 * lab_wilson_lo(sum(correct), .N), 1)), by = path][order(-named)]
  conf[, `:=`(model = label, auto_96 = lo95 >= 96)]
  list(ceo = rbind(tab(fe, "all"), tab(fe[staffed == TRUE], "staffed")), conf = conf)
}

variants <- list("model 0" = character(), "R1" = "R1", "R1+R1n" = c("R1", "R1n"), "R2" = "R2", "R3" = "R3",
                 "R2+R3" = c("R2", "R3"), "R1+R2" = c("R1", "R2"), "X" = "X", "R1+X" = c("R1", "X"), "R1p+X" = c("R1p", "X"), "N" = "N", "R1+X+N" = c("R1", "X", "N"), "R4" = "R4", "R1+R2+R4" = c("R1", "R2", "R4"))
res <- lapply(names(variants), function(v) score(apply_rules(lab, variants[[v]]), v))
cat("CEO task per filing:\n"); print(rbindlist(lapply(res, `[[`, "ceo")), nrows = 50)
cat("\nprecision by path (all filings), the full rule set:\n"); print(res[[length(res)]]$conf)
cat("\nprecision by path, model 0:\n"); print(res[[1]]$conf)

# what the full set changed, filing by filing
d0 <- apply_rules(lab, character()); d1 <- apply_rules(lab, variants[["N"]])
chg <- d1[p_ceo != d0$p_ceo & p_ceo == TRUE, .(OBJECTID, org_id, taxyr, new = substr(person, 1, 22), new_title = substr(T, 1, 40),
                                               path, right = ceo, sr_tie)]
cat("\nnew CEO picks:", nrow(chg), " right:", sum(chg$right), "\n")
print(chg[right == FALSE][order(path, org_id)], nrows = 60)
fwrite(rbindlist(lapply(res, `[[`, "ceo")), "data-raw/partvii-validation/panel-results/eval-ceo-rules-round1.csv")
