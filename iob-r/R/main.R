# ============================================================================
# Run: source("R/main.R")
# ============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(quantmod)
  library(glmnet)
  library(xgboost)
  library(PerformanceAnalytics)
  library(zoo)
})

source("R/signals.R")
source("R/strategy.R")
source("R/models.R")

START_DATE <- "2002-08-01"
END_DATE   <- "2026-09-30"

# ---- 1. data ---------------------------------------------------------------
getSymbols(c("SPY", "IEF", "^VIX"), from = START_DATE, to = END_DATE, auto.assign = TRUE)
spy_close <- Cl(SPY); spy_open <- Op(SPY)
ief_close <- Cl(IEF); ief_open  <- Op(IEF)
vix_close <- Cl(`^VIX`)
idx <- Reduce(intersect, list(index(spy_close), index(ief_close), index(spy_open), index(ief_open)))
spy_close <- spy_close[idx]; spy_open <- spy_open[idx]
ief_close <- ief_close[idx]; ief_open  <- ief_open[idx]
vix_close <- na.locf(vix_close[idx])

rccE <- as.numeric(spy_close / c(NA, spy_close[-length(spy_close)]) - 1)
rccB <- as.numeric(ief_close / c(NA, ief_close[-length(ief_close)]) - 1)
ridE <- as.numeric(spy_close / spy_open - 1)
ridB <- as.numeric(ief_close / ief_open - 1)
rccE[1] <- 0; rccB[1] <- 0
rid_spread <- ridE - ridB
rel <- rccE - rccB

df <- data.frame(date = idx, rccE = rccE, rccB = rccB, rid = rid_spread,
                 vix_close = as.numeric(vix_close))

# ---- 2. paper strategy (Section 4) -----------------------------------------
sw <- strategy_weight(rccE, rccB, idx)
w <- sw$w_strategy

cat("=== Paper strategy (Section 4), correct flat-overnight cost ===\n")
for (c in COST_LEVELS_CA) {
  m <- metrics(rid_spread, w, c)
  cat(sprintf("  %4.1f bps/leg: gross Sharpe %.3f  net Sharpe %.3f  turnover/leg %.0fx\n",
              c, m$sharpe_gross, m$sharpe_net, m$annual_turnover_1sided_per_leg))
}

# variants A–E at 0.5 bps (futures) and 5 bps (ETF)
cat("\n=== Variants (A–E) ===\n")
for (c in c(0.5, 5.0)) {
  vw <- variant_weights(sw)
  for (nm in names(vw)) {
    m <- metrics(rid_spread, vw[[nm]], c)
    cat(sprintf("  %-22s @%4.1f bps: net %.3f  (%.0f%% invested)\n",
                nm, c, m$sharpe_net, 100 * m$invested_frac))
  }
  ve <- variant_e(sw, df, c)
  m <- metrics(rid_spread, ve, c)
  cat(sprintf("  %-22s @%4.1f bps: net %.3f  (%.0f%% invested)\n",
              "E_cost_aware", c, m$sharpe_net, 100 * m$invested_frac))
}

# quarter-end concentration (3rd month + last 5 sessions) at 0.5 bps
q3 <- as.integer(format(idx, "%m")) %in% c(3, 6, 9, 12)
last5 <- week4_mask(idx) > 0
qe_w <- ifelse(q3 | last5, w, 0)
m_qe <- metrics(rid_spread, qe_w, 0.5)
cat(sprintf("\nQuarter-end concentration @0.5bps: gross %.3f  net %.3f  (%.0f%% invested)\n",
            m_qe$sharpe_gross, m_qe$sharpe_net, 100 * m_qe$invested_frac))

# block bootstrap on the quarter-end net
nb <- run_intraday(rid_spread, qe_w, 0.5)$net
ci <- block_bootstrap_sharpe(nb)
cat(sprintf("  block-bootstrap 90%% CI: [%.2f, %.2f]\n", ci$lo, ci$hi))

# ---- 3. five forecasting models (thresholded features), walk-forward --------
cat("\n=== Five forecasting models (walk-forward, OOS R^2) ===\n")
# pressure = monthly 60/40 drift (0.60 - wE); thresholded + vol-normalised
P        <- -calendar_signal(rccE, rccB, idx)
P_sd     <- zoo::rollapply(P, 252, sd, fill = NA, align = "right")
P_z      <- P / P_sd
P_thresh <- ifelse(abs(P) > P_sd, P, 0)
vol      <- zoo::rollapply(rel, 21, sd, fill = NA, align = "right")
r_lag1   <- c(NA, rel[-length(rel)])
r_lag5   <- c(NA, zoo::rollapply(rel, 5, mean, fill = NA, align = "right")[-length(rel)])
vix_chg  <- c(NA, diff(as.numeric(vix_close)) / as.numeric(vix_close)[-length(vix_close)])

X <- cbind(P_z = P_z, P_thresh = P_thresh, vol = vol,
           r_lag1 = r_lag1, r_lag5 = r_lag5, vix_chg = vix_chg)
y <- c(rel[-1], NA)                    # next-day close-to-close spread
keep <- complete.cases(X, y)
years <- as.integer(format(idx, "%Y"))

oos_r2 <- sapply(FORECAST_MODELS, function(kind) {
  pred <- rep(NA_real_, length(y))
  for (yr in 2015:2026) {
    tr <- which(years < yr & keep); te <- which(years == yr & keep)
    if (length(tr) < 1000 || length(te) < 10) next
    pred[te] <- fit_predict(kind, X[tr, , drop = FALSE], y[tr], X[te, , drop = FALSE])
  }
  u <- keep & !is.na(pred)
  100 * (1 - mean((y[u] - pred[u])^2) / var(y[u]))
})
for (nm in names(oos_r2)) cat(sprintf("  %-14s %+.2f%%\n", nm, oos_r2[nm]))

# PerformanceAnalytics cross-check on the quarter-end gross
gross_qe <- c(NA, qe_w[-length(qe_w)]) * rid_spread
cat(sprintf("\nSharpeRatio.annualized check (quarter-end gross): %.3f\n",
            as.numeric(SharpeRatio.annualized(xts(gross_qe, order.by = idx)))))
