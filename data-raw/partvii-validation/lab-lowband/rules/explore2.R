suppressMessages(library(data.table)); options(width=220)
LAB <- "~/Documents/PARTVII/lab-lowband"
p <- readRDS(file.path(LAB,"cand.rds"))
print(sapply(p, function(v) class(v)[1]))
print(table(p$band2, useNA="a"))
lo <- p[band2=="low"]; lo[, npk := sum(s9_pick), by=OBJECTID]
print(lo[, .(npk=npk[1], lab=sum(l)), by=OBJECTID][, .N, by=.(npk=pmin(npk,3), lab=pmin(lab,2))][order(npk,lab)])
