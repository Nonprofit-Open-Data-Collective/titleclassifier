suppressMessages(library(data.table))
p <- readRDS("../cand.rds")
print(p[, .N, by=.(OBJECTID, EMP_ID)][, table(N)])
print(sapply(p, class)[sapply(p, function(v) is.character(v))])
print(p[, .(uniqueN(why2), uniqueN(formtype), uniqueN(sr_position), uniqueN(net_role), uniqueN(role), uniqueN(ceo_path), uniqueN(lead), uniqueN(diag.desig))])
# year gaps within org
y <- unique(p[, .(org_id, yr)])[order(org_id, yr)][, d := yr - shift(yr), by=org_id]; print(table(y$d))
