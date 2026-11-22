# ============================================================================
# models.R — the five forecasting models tested
#
#   OLS, Ridge, Lasso, Elastic Net, Boosted Trees
#   on the thresholded / vol-normalised pressure features.
#
# ============================================================================

FORECAST_FEATURES <- c("P_z", "P_thresh", "vol", "r_lag1", "r_lag5", "vix_chg")

FORECAST_MODELS <- c("OLS", "Ridge", "Lasso", "Elastic Net", "Boosted Trees")

# fit a model on (Xtr, ytr), predict on Xte
fit_predict <- function(kind, Xtr, ytr, Xte) {
  if (kind == "OLS") {
    m <- lm.fit(cbind(1, Xtr), ytr)
    return(drop(cbind(1, Xte) %*% m$coefficients))
  }
  if (kind == "Ridge") {
    m <- glmnet(Xtr, ytr, alpha = 0, lambda = 1.0)
    return(drop(predict(m, Xte, s = 1.0)))
  }
  if (kind == "Lasso") {
    m <- glmnet(Xtr, ytr, alpha = 1, lambda = 1e-6)
    return(drop(predict(m, Xte, s = 1e-6)))
  }
  if (kind == "Elastic Net") {
    m <- glmnet(Xtr, ytr, alpha = 0.5, lambda = 1e-6)
    return(drop(predict(m, Xte, s = 1e-6)))
  }
  if (kind == "Boosted Trees") {
    dtrain <- xgb.DMatrix(Xtr, label = ytr)
    m <- xgb.train(params = list(objective = "reg:squarederror", eta = 0.03,
                                 max_depth = 2, nthread = 1),
                   data = dtrain, nrounds = 200, verbose = 0)
    return(predict(m, xgb.DMatrix(Xte)))
  }
  stop("unknown model ", kind)
}
