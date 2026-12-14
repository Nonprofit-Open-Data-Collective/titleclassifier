# 04-has-shap.R: drivers of the has-CEO filing model (low-band filings), and step-09 baseline overall
suppressMessages({ library(data.table); library(xgboost) })
LAB <- "~/Documents/PARTVII/lab-lowband"; B <- file.path(LAB, "boost")
D <- readRDS(file.path(B, "X.rds")); F <- D$F; fk <- D$fkey
set.seed(1)
m <- xgb.train(list(objective = "binary:logistic", eta = 0.06, max_depth = 3, subsample = 0.8, colsample_bytree = 0.7,
  min_child_weight = 2, nthread = 4), xgb.DMatrix(F, label = fk$has), nrounds = 200, verbose = 0)
lo <- which(fk$band2 == "low"); cb <- predict(m, F[lo, ], predcontrib = TRUE); cb <- cb[, colnames(cb) != "BIAS"]
sh <- data.table(feature = colnames(cb), mean_abs = colMeans(abs(cb)), when_has = colMeans(cb[fk$has[lo] == 1, ]),
                 when_none = colMeans(cb[fk$has[lo] == 0, ]))[order(-mean_abs)][, share := round(mean_abs / sum(mean_abs), 3)]
print(sh[1:15]); fwrite(sh, file.path(B, "shap-has-ceo.csv"))
r <- fread(file.path(B, "results.csv")); print(r[model == "step 09 baseline"])
b <- readRDS(file.path(LAB, "baseline-err.rds")); cat("step 09 overall right:", round(100 * mean(b$err %in% c("right", "right_none")), 1), "\n")
