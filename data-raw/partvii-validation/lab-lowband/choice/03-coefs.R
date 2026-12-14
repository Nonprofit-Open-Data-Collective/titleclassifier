# 03-coefs.R: full-data fits (all folds) for standardized coefficients of both paradigms
suppressMessages({ library(data.table); library(glmnet); library(survival) })
OUT <- "~/Documents/PARTVII/lab-lowband/choice"; source(file.path(OUT, "01-models.R"))
all <- seq_len(nrow(key)); sdx <- apply(X, 2, sd)
m1 <- fit_logit(all, 1:2, allc); b1 <- coef(m1$cv, s = "lambda.min")[-1, 1]
c1 <- data.table(model = "logit", feature = names(b1), beta = b1, std = b1 * sdx[names(b1)])
A <- build_choice(all, allc); y <- stratifySurv(Surv(rep(1, length(A$status)), A$status), A$oid)
cv <- cv.glmnet(A$X, y, family = "cox", foldid = as.integer(factor(A$fold)), penalty.factor = ifelse(colnames(A$X) == "none", 0, 1), nlambda = 40, cox.ties = "breslow")
b2 <- coef(cv, s = "lambda.min")[, 1]; sd2 <- apply(A$X, 2, sd)
c2 <- data.table(model = "clogit", feature = names(b2), beta = b2, std = b2 * sd2[names(b2)])
co <- rbind(c1, c2)[beta != 0][order(model, -abs(std))]; fwrite(co, file.path(OUT, "coefficients.csv"))
print(co[, head(.SD, 30), by = model], nrows = 100)
