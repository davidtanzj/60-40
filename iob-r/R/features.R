# ============================================================================
# features.R — feature matrix + forecast-target construction

# ============================================================================

source("R/signals.R")

build_features <- function(df, target_equity_weight = 0.60, calendar_window = 5,
                           vol_window = 20, corr_window = 60, annualization = 252,
                           realize_offset = 1) {
  rE <- df$rccE; rB <- df$rccB; idx <- df$date
  rel_return <- rE - rB

  cal  <- calendar_book(idx, rE, rB, target_equity_weight, calendar_window)
  cal70 <- calendar_book(idx, rE, rB, 0.70, calendar_window)
  thr01 <- threshold_book(idx, rE, rB, target_equity_weight, 0.01)
  thr02 <- threshold_book(idx, rE, rB, target_equity_weight, 0.02)

  eq_vol <- zoo::rollapply(rE, vol_window, sd, fill = NA, align = "right") * sqrt(annualization)
  bd_vol <- zoo::rollapply(rB, vol_window, sd, fill = NA, align = "right") * sqrt(annualization)
  corr   <- zoo::rollapplyr(seq_along(rE), corr_window, function(i) {
    if (anyNA(rE[i]) || anyNA(rB[i])) NA_real_ else cor(rE[i], rB[i])
  }, fill = NA)

  mth <- as.integer(format(idx, "%m"))
  out <- data.frame(
    drift              = cal$drift,
    pressure           = cal$pressure,
    calendar_pressure  = cal$calendar_pressure,
    days_to_month_end  = cal$days_to_month_end,
    month_end_flag     = cal$month_end,
    quarter_end_flag   = as.integer(cal$month_end * (mth %in% c(3, 6, 9, 12))),
    threshold_trigger  = thr01$threshold_trigger,
    threshold_signal   = threshold_signal(rE, rB, target_equity_weight),
    rel_return_1d      = rel_return,
    rel_return_5d      = zoo::rollapply(rel_return, 5, sum, fill = NA, align = "right"),
    equity_vol_20d     = eq_vol,
    bond_vol_20d       = bd_vol,
    corr_60d           = corr,
    vix_level          = df$vix_close,
    drift_70           = cal70$drift,
    threshold_trigger_02 = thr02$threshold_trigger
  )
  out$pressure_x_vol    <- out$pressure * eq_vol
  out$pressure_x_rel_1d <- out$pressure * rel_return
  out$target            <- c(rel_return[-seq_len(realize_offset)], rep(NA_real_, realize_offset))
  out$rel_return        <- rel_return
  out$equity_return     <- rE
  out$bond_return       <- rB
  out
}
