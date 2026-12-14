# 47-never-ceo-families.R
# Which title families are paid at or near the top of a filing but are almost
# never the CEO? Uses the round-0 and round-1 labels (development folds) and
# model 0's picks. A family that is (a) often the best-paid person in its filing,
# (b) almost never labeled CEO, and (c) sometimes imputed CEO by model 0 is a
# candidate for a "never impute" list in step 09.
#
#   Rscript data-raw/partvii-validation/47-never-ceo-families.R

suppressMessages({ library(data.table); library(arrow) })
source("data-raw/partvii-validation/lab-eval-helpers.R")
PV <- Sys.getenv("PARTVII_DIR", file.path(Sys.getenv("USERPROFILE", "~"), "Documents", "PARTVII"))
LAB <- file.path(PV, "lab-panel")

rd <- function(r) {
  k <- file.path(PV, sprintf("round%d", r))
  x <- fread(file.path(k, "consensus.csv"), colClasses = list(character = c("board_role", "ceo_note")))
  x[fread(file.path(k, "row-key.csv")), on = "row_id", `:=`(pay = i.pay, hrs = i.hrs)]
  o <- fread(file.path(LAB, sprintf("label-round%d-orgs.csv", r)))
  x[o, on = "ein", holdout := i.holdout][holdout == FALSE][, round := r]
}
lab <- rbind(rd(0), rd(1), fill = TRUE)
lab[, `:=`(ceo = ceo %in% c(TRUE, "TRUE", "Y"), T = toupper(fcoalesce(title_raw, "")), pkey = lab_norm(person))]
pp <- as.data.table(read_parquet(file.path(LAB, "people.parquet"), col_select = c("OBJECTID", "TABLE_ID", "role.final", "role.ceo")))
lab[pp, on = c("OBJECTID", "TABLE_ID"), `:=`(p_ceo = i.role.final %in% "CEO", path = i.role.ceo)]
lab[is.na(p_ceo), p_ceo := FALSE]

# one row per person per filing
p <- lab[, .(T = paste(unique(T), collapse = " | "), pay = max(pay), hrs = max(hrs), ceo = any(ceo), p_ceo = any(p_ceo),
             path = path[p_ceo][1]), by = .(round, org_id, taxyr, OBJECTID, pkey)]
p[, `:=`(top = pay > 0 & pay == max(pay), rank = frank(-pay, ties.method = "min")), by = OBJECTID]

# a title is in a family when it matches the family and has no chief-executive
# word (a "President & CEO, MD" is still a CEO candidate)
exec_re <- "\\b(CEO|C\\.E\\.O|CHIEF EXECUTIVE|PRESIDENT|EXECUTIVE DIRECTOR|ADMINISTRATOR|HEAD OF SCHOOL|SUPERINTENDENT|DIRECTOR GENERAL|GENERAL MANAGER|MANAGING DIRECTOR)\\b"
fam <- c(
  physician     = "PHYSICIAN|\\bMD\\b|\\bM\\.D\\b|\\bDO\\b|DOCTOR|SURGEON|HOSPITALIST|RADIOLOGIST|ANESTHESIOLOGIST|PATHOLOGIST|ONCOLOGIST|CARDIOLOGIST|PSYCHIATRIST|PEDIATRICIAN|NEUROLOGIST|INTENSIVIST|OBSTETRIC|ORTHOPED|UROLOGIST",
  med_director  = "MEDICAL DIRECTOR|CHIEF MEDICAL|\\bCMO\\b|VP.{0,15}MEDICAL|MEDICAL AFFAIRS|CHIEF OF (STAFF|MEDICINE|SURGERY)|DEPARTMENT CHAIR|CHAIR.{0,6}DEPARTMENT|DIVISION CHIEF",
  nursing       = "NURS|\\bRN\\b|\\bCNO\\b|\\bCRNA\\b|NURSE PRACTITIONER|\\bNP\\b",
  other_clinical= "PHARMAC|DENTIST|DENTAL|THERAPIST|PSYCHOLOGIST|PHYSICIAN ASSISTANT|\\bPA-C\\b|OPTOMETR|VETERINAR|AUDIOLOG|CHIROPRACT|PODIATR",
  finance       = "\\bCFO\\b|CHIEF FINANCIAL|FINANCE|FINANCIAL OFFICER|CONTROLLER|COMPTROLLER|TREASURER|ACCOUNTING",
  operations    = "\\bCOO\\b|CHIEF OPERATING|OPERATIONS",
  investment    = "INVESTMENT|\\bCIO\\b|PORTFOLIO|CHIEF INVESTMENT|ASSET MANAGEMENT|TRADER",
  it            = "INFORMATION OFFICER|TECHNOLOGY|\\bCTO\\b|\\bIT\\b|SOFTWARE|ENGINEER|INFORMATICS|DATA ",
  counsel       = "COUNSEL|ATTORNEY|LAWYER|LEGAL|\\bCLO\\b",
  coach         = "COACH|ATHLETIC DIRECTOR|\\bAD\\b",
  academic      = "PROFESSOR|FACULTY|\\bDEAN\\b|PROVOST|LECTURER|RESEARCHER|SCIENTIST|RESEARCH",
  artistic      = "ARTISTIC DIRECTOR|MUSIC DIRECTOR|CONDUCTOR|CHOREOGRAPHER|CURATOR|EDITOR|PRODUCER|ARTIST|MUSICIAN",
  development   = "DEVELOPMENT|ADVANCEMENT|FUNDRAIS|PHILANTHROP|MAJOR GIFTS",
  hr_marketing  = "HUMAN RESOURCES|\\bHR\\b|PEOPLE|MARKETING|COMMUNICATIONS|SALES|CHIEF STRATEGY|STRATEGY",
  clergy        = "PASTOR|REVEREND|\\bREV\\b|CHAPLAIN|RABBI|PRIEST|MINISTER|CANTOR")
p[, family := "none"]
for (f in names(fam)) p[family == "none" & grepl(fam[[f]], T) & !grepl(exec_re, T), family := f]
p[, former := grepl("FORMER|\\bPAST\\b|\\bEX[- ]|RETIRED|TERMED", T)]

tab <- p[pay > 0, .(people = .N, filings = uniqueN(OBJECTID), labeled_ceo = sum(ceo),
                    ceo_rate = round(100 * mean(ceo), 2),
                    top_paid = sum(top), top_paid_not_ceo = sum(top & !ceo),
                    m0_picked = sum(p_ceo), m0_picked_wrong = sum(p_ceo & !ceo),
                    m0_imputed_wrong = sum(p_ceo & !ceo & path %in% "imputed")), by = family][order(-top_paid)]
tab[, lo95_not_ceo := round(100 * lab_wilson_lo(people - labeled_ceo, people), 2)]
cat("title families of paid people (rounds 0+1, development folds):\n"); print(tab)

cat("\nlabeled CEOs inside families (the exceptions to check):\n")
print(p[ceo & family != "none", .(round, org_id, taxyr, T = substr(T, 1, 60), pay, family)][order(family)], nrows = 80)
fwrite(tab, "data-raw/partvii-validation/panel-results/never-ceo-families.csv")
fwrite(p[family != "none" & (ceo | p_ceo)], file.path(PV, "round1", "never-ceo-family-hits.csv"))
