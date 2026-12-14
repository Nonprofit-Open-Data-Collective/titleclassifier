suppressMessages(library(data.table)); options(width=200)
p <- readRDS("~/Documents/PARTVII/lab-lowband/cand.rds")[band2=="low"]
p[, npk := sum(s9_pick), by=OBJECTID]
s1 <- p[npk==1, .(wrong = !any(s9_pick & l), has = any(l), nl_other = sum(l & !s9_pick), n=.N), by=OBJECTID]
cat("1-pick low filings:", nrow(s1), " swap:", s1[wrong & has, .N], " right:", s1[wrong == FALSE, .N], "\n")
# for the swaps, what does the true CEO look like vs the pick
sw <- p[OBJECTID %in% s1[wrong & has, OBJECTID] & (l | s9_pick)]
print(sw[, .(n=.N, head=mean(t_head), ft=mean(hrs>=35), off=mean(off), own_rank1=mean(own_rank==1), prev=mean(ceo09_prev|ceo09_next), rel_rank1=mean(rel_rank==1), tru=mean(tru)), by=.(pick=s9_pick, l)])
print(sw[, .N, by=.(why=substr(why2,1,60), pick=s9_pick, l)][order(why)])
cat("diag.p_CEO NA share:", mean(is.na(p$diag.p_CEO)), " by form_ez:\n"); print(p[, .(na=mean(is.na(diag.p_CEO))), by=form_ez])
