suppressMessages(library(data.table)); options(width=220)
LAB <- "~/Documents/PARTVII/lab-lowband"
source("data-raw/partvii-validation/53-lab-low-band.R")
p <- readRDS(file.path(LAB,"cand.rds")); e <- readRDS(file.path(LAB,"baseline-err.rds"))
str(e); print(lab_score(e,"band"))
print(e[band=="low", .N, by=.(why=substr(why,1,80), err)][order(-N)][1:50])
print(e[band=="low", .N, by=err])
# how many s9 picks per filing
print(p[, .(np=sum(s9_pick)), by=OBJECTID][, .N, by=np])
print(table(p$ceo_path[p$s9_pick])); print(names(p))
