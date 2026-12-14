# 04-failures.R: what the best variant still gets wrong in the low band
suppressMessages(library(data.table))
LAB <- "~/Documents/PARTVII/lab-lowband"; OUT <- file.path(LAB, "choice")
source("data-raw/partvii-validation/53-lab-low-band.R")
S <- readRDS(file.path(OUT, "scored.rds")); b <- S$best; ee <- S$E[[b$v]]
p <- readRDS(file.path(LAB, "cand.rds")); p[, score := ee$sc[match(paste(OBJECTID, person.id), paste(readRDS(file.path(OUT, "design.rds"))$key$OBJECTID, readRDS(file.path(OUT, "design.rds"))$key$person.id))]]
d <- rbindlist(lapply(1:5, function(k) { th <- ee$thr[fold == k]; lab_decide(p[fold == k], "score", th$low_right.t1, th$low_right.t2) }))
p[d, on = c("OBJECTID", "person.id"), `:=`(r = i.r, pick = i.pick)]
e <- ee$right[band2 == "low"]; p[e, on = "OBJECTID", err := i.err]
lo <- p[band2 == "low"]
desc <- function(x) x[, .(pay = fcase(own + rel == 0, "unpaid", rel > own, "rel-paid", default = "own-paid"), head = t_head, chair = t_chair, ft = hrs >= 35, panel = ceo09_prev | ceo09_next)]
cat("\n== swaps: picked vs labelled ==\n")
sw <- lo[err == "swap"]
a <- cbind(desc(sw[pick == TRUE])[, lapply(.SD, function(v) if (is.logical(v)) mean(v) else v)], who = "picked")
lb <- cbind(desc(sw[l == TRUE]), who = "label")
print(rbind(a, lb)[, .(n = .N, head = mean(head), chair = mean(chair), ft = mean(ft), panel = mean(panel)), by = .(who, pay)][order(who, -n)])
print(sw[pick | l, .(OBJECTID, why = substr(why2, 1, 45), l, pick, score = round(score, 2), title = substr(title, 1, 40), own, rel, hrs)][1:40])
cat("\n== misses: the labelled CEO ==\n")
ms <- lo[err == "miss" & l == TRUE]
print(cbind(desc(ms))[, .N, by = .(pay, head, chair, ft, panel)][order(-N)])
print(ms[, .(why = substr(why2, 1, 45), score = round(score, 2), title = substr(title, 1, 40), own, rel, hrs, r)][1:25])
cat("\n== board_run: no-CEO filings where the model names someone ==\n")
br <- lo[err == "board_run" & pick == TRUE]
print(br[, .N, by = .(why = substr(why2, 1, 45), pay = fcase(own + rel == 0, "unpaid", rel > own, "rel-paid", default = "own-paid"), t_head)][order(-N)][1:15])
print(br[, .(score = round(score, 2), title = substr(title, 1, 40), own, rel, hrs, form_ez)][1:20])
cat("\n== score of top person by outcome ==\n"); print(lo[r == 1, .(n = .N, med = median(score), q25 = quantile(score, .25), q75 = quantile(score, .75)), by = err])
