# ============================================================================
# strategy.R — Section-4 strategy weight, costed ledgers, variants A–E, bootstrap

# ============================================================================

source("R/signals.R")

THRESHOLD_SCALE <- 0.015
CALENDAR_LAG    <- 4       # first-business-day reversal uses signal 4 sessions ago
COST_LEVELS     <- c(0.0, 2.0, 5.0, 10.0)
COST_LEVELS_CA  <- c(0.0, 1.0, 2.0, 5.0, 10.0)
MIN_LOOKBACK    <- 252
E_MARGIN        <- 0.25
B_PCTS          <- c(0.75, 0.90)
D_BANDS         <- c(0.10, 0.25)

# ---- modified signals ------------------------------------------------------
threshold_modified <- function(r_e, r_b) {
  -threshold_signal_aggregate(r_e, r_b, TARGET) / THRESHOLD_SCALE
}

calendar_modified <- function(r_e, r_b, index) {
  cal <- calendar_signal(r_e, r_b, index, TARGET)
  wk4 <- week4_mask(index)
  first <- first_session_mask(index)
  out <- numeric(length(cal))
  out <- out + wk4 * sign(-cal)                       # week4: front-run month-end sell-off
  fi <- which(first)
  for (t in fi) if (t >= CALENDAR_LAG) out[t] <- sign(cal[t - CALENDAR_LAG])
  out
}

strategy_weight <- function(r_e, r_b, index) {
  thr <- threshold_signal_aggregate(r_e, r_b, TARGET)
  cal <- calendar_signal(r_e, r_b, index, TARGET)
  data.frame(
    threshold_signal   = thr,
    calendar_signal    = cal,
    modified_threshold = -thr / THRESHOLD_SCALE,
    modified_calendar  = calendar_modified(r_e, r_b, index),
    week4              = week4_mask(index),
    first_business_day = as.numeric(first_session_mask(index)),
    w_strategy         = 0.5 * (-thr / THRESHOLD_SCALE + calendar_modified(r_e, r_b, index))
  )
}

# ---- ledgers ---------------------------------------------------------------
# close-to-close ledger (k = decision->realise lag, 2 legs on |dw|)
run_ledger <- function(rel, w, realize_offset, cost_bps) {
  n <- length(rel)
  w_lag <- c(rep(NA_real_, realize_offset), w[seq_len(n - realize_offset)])
  gross <- w_lag * rel
  dw <- c(NA_real_, diff(w))
  dw_lag <- c(rep(NA_real_, realize_offset + 1), dw[seq_len(n - realize_offset - 1)])
  cost <- cost_bps * 2.0 * abs(dw_lag) / 1e4
  net <- gross - ifelse(is.na(cost), 0, cost)
  data.frame(gross = gross, cost = cost, net = net, w = w, turnover = abs(dw))
}

# intraday ledger with the CORRECT flat-overnight cost (4 legs/day: entry+exit, both legs)
run_intraday <- function(rel_spread, w, cost_bps) {
  w_lag <- c(NA_real_, w[-length(w)])
  gross <- w_lag * rel_spread
  cost <- 4.0 * cost_bps * abs(w_lag) / 1e4
  net <- gross - ifelse(is.na(cost), 0, cost)
  data.frame(gross = gross, cost = cost, net = net, w = w_lag,
             turnover_1sided_per_leg = 2.0 * abs(w_lag))
}

# ---- annualised metrics ----------------------------------------------------
.ann_ret <- function(r) {
  r <- ifelse(is.na(r), 0, r)
  wealth <- prod(1 + r)
  if (wealth > 0) wealth^(252 / length(r)) - 1 else -1
}
.sharpe <- function(r) {
  s <- sd(r, na.rm = TRUE)
  if (is.finite(s) && s > 0) mean(r, na.rm = TRUE) / s * sqrt(252) else 0
}

metrics <- function(rel_spread, w, cost_bps) {
  daily <- run_intraday(rel_spread, w, cost_bps)
  net <- daily$net; gross <- daily$gross
  w_lag <- daily$w; turn <- daily$turnover_1sided_per_leg
  keep <- !is.na(net)
  net <- net[keep]; gross <- gross[keep]; w_lag <- w_lag[keep]; turn <- turn[keep]
  n <- length(net)
  wealth <- cumprod(1 + ifelse(is.na(net), 0, net))
  dd <- wealth / cummax(wealth) - 1
  invested <- abs(w_lag) > 0
  n_inv <- sum(invested)
  list(
    cost_bps = cost_bps, n_days = n, n_trades = n_inv,
    invested_days = n_inv, invested_frac = n_inv / n,
    avg_abs_weight = mean(abs(w_lag)),
    avg_abs_weight_invested = if (n_inv) mean(abs(w_lag[invested])) else 0,
    ann_return_gross = .ann_ret(gross), ann_vol_gross = sd(gross) * sqrt(252),
    sharpe_gross = .sharpe(gross),
    ann_return_net = .ann_ret(net), ann_vol_net = sd(net) * sqrt(252),
    sharpe_net = .sharpe(net),
    max_drawdown_net = min(dd),
    annual_turnover_1sided_per_leg = sum(turn) / (n / 252),
    turnover_per_unit_exposure = if (sum(abs(w_lag)) > 0) sum(turn) / sum(abs(w_lag)) else 0,
    mean_per_trade = if (n_inv) mean(net[invested]) else 0
  )
}

# ---- variant weight builders (A–E) -----------------------------------------
.expanding <- function(x, fn, min_periods = MIN_LOOKBACK, ...) {
  # expanding fn over x, shifted 1 (past-only)
  out <- rep(NA_real_, length(x))
  for (t in seq_len(length(x))) {
    if (t <= min_periods) next
    out[t] <- fn(x[seq_len(t - 1)], ...)
  }
  out
}

variant_weights <- function(sw, dev_mask = NULL) {
  w_comb <- sw$w_strategy
  m_thr <- sw$modified_threshold
  m_cal <- sw$modified_calendar
  mu <- .expanding(m_thr, mean)
  sd_ <- .expanding(m_thr, sd)
  z <- ifelse(sd_ > 0, (m_thr - ifelse(is.na(mu), mean(m_thr), mu)) / ifelse(sd_ > 0, sd_, NA), NA)
  abs_z <- abs(z)
  out <- list(A_original = w_comb, C_calendar_window = m_cal)
  for (p in B_PCTS) {
    cutoff <- .expanding(abs_z, quantile, probs = p)
    gate <- ifelse(is.finite(cutoff), abs_z > cutoff, FALSE)
    out[[paste0("B_strength_", p * 100)]] <- ifelse(gate, w_comb, 0)
  }
  w_max <- if (is.null(dev_mask)) max(abs(w_comb), na.rm = TRUE) else max(abs(w_comb[dev_mask]), na.rm = TRUE)
  for (b in D_BANDS) {
    out[[paste0("D_no_trade_band_", b * 100)]] <- ifelse(abs(w_comb) >= b * w_max, w_comb, 0)
  }
  out
}

variant_e <- function(sw, df, cost_bps, margin = E_MARGIN) {
  w_comb <- sw$w_strategy
  rel <- df$rid
  mu <- .expanding(rel, mean)
  cost <- 4.0 * cost_bps * abs(w_comb) / 1e4
  edge <- w_comb * ifelse(is.na(mu), 0, mu)
  gate <- edge > (1 + margin) * cost
  ifelse(gate, w_comb, 0)
}

# ---- block bootstrap (dependence-aware Sharpe CI) --------------------------
block_bootstrap_sharpe <- function(net, n_boot = 1000, block = 21, seed = 0) {
  r <- net[!is.na(net)]
  n <- length(r)
  if (n < block) return(list(lo = NA, med = NA, hi = NA))
  n_blocks <- ceiling(n / block)
  set.seed(seed)
  sharpes <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    starts <- sample.int(n - block + 1, n_blocks, replace = TRUE)
    sample_ <- unlist(lapply(starts, function(s) r[s:(s + block - 1)]))[seq_len(n)]
    sd_ <- sd(sample_)
    sharpes[b] <- if (sd_ > 0) mean(sample_) / sd_ * sqrt(252) else 0
  }
  list(lo = quantile(sharpes, 0.05), med = quantile(sharpes, 0.50), hi = quantile(sharpes, 0.95))
}

# ---- period slicing --------------------------------------------------------
slice_index <- function(index, start = NULL, end = NULL) {
  m <- rep(TRUE, length(index))
  if (!is.null(end)) m <- m & (index <= as.Date(end))
  if (!is.null(start)) m <- m & (index > as.Date(start))
  m
}
