# ============================================================================
# signals.R — the rebalancing-pressure signal construction
#
# Sign convention: "deviation" D = wE - target  (overweight equity = +).
#                  "pressure"   F = -D          (overweight equity = selling).
# ============================================================================

TARGET <- 0.60

drift_weight <- function(w, r_e, r_b) {
  w * (1 + r_e) / (w * (1 + r_e) + (1 - w) * (1 + r_b))
}

# ---- paper Appendix B signals ---------------------------------------------
# threshold_signal: continuous deviation under threshold-delta rebalancing (B.1)
threshold_signal <- function(r_e, r_b, delta, target = TARGET) {
  n <- length(r_e)
  sig <- numeric(n)
  w <- target
  for (t in seq_len(n)) {
    drifted <- if (t == 1) target else drift_weight(w, r_e[t], r_b[t])
    sig[t] <- drifted - target
    w <- if (abs(w - target) >= delta) target else drifted
  }
  sig
}

# calendar_signal: continuous deviation under monthly reset (B.2)
calendar_signal <- function(r_e, r_b, index, target = TARGET) {
  n <- length(r_e)
  sig <- numeric(n)
  last <- last_session_mask(index)
  w <- target
  for (t in seq_len(n)) {
    drifted <- if (t == 1) target else drift_weight(w, r_e[t], r_b[t])
    sig[t] <- drifted - target
    w <- if (last[t]) target else drifted
  }
  sig
}

# aggregate: mean of threshold_signal over delta = 0.0% .. 2.5% in 0.1% (eq. 2)
threshold_signal_aggregate <- function(r_e, r_b, target = TARGET) {
  deltas <- seq(0.000, 0.025, by = 0.001)
  acc <- numeric(length(r_e))
  for (d in deltas) acc <- acc + threshold_signal(r_e, r_b, d, target)
  acc / length(deltas)
}

# momentum benchmark (footnote 14 / Table 1 note)
momentum_signal <- function(rel_return) {
  n <- length(rel_return)
  out <- rep(NA_real_, n)
  med_lags <- 11:20
  slow_lags <- c(21, 42, 63, 126, 252)
  for (t in seq_len(n)) {
    if (t < 252) next
    med  <- mean(sign(rel_return[t - med_lags]))
    slow <- mean(sign(rel_return[t - slow_lags]))
    out[t] <- 0.5 * (med + slow)
  }
  out
}

# ---- calendar masks --------------------------------------------------------
last_session_mask <- function(index) {
  ym <- format(index, "%Y-%m")
  !duplicated(ym, fromLast = TRUE)
}

first_session_mask <- function(index) {
  ym <- format(index, "%Y-%m")
  !duplicated(ym)
}

# week4: dummy = 1 during the last 5 trading sessions of the month
week4_mask <- function(index) {
  ym <- format(index, "%Y-%m")
  dte <- ave(seq_along(ym), ym, FUN = function(x) rev(seq_along(x)) - 1)
  as.numeric(dte < 5)
}

days_to_month_end <- function(index) {
  ym <- format(index, "%Y-%m")
  ave(seq_along(ym), ym, FUN = function(x) rev(seq_along(x)) - 1)
}

# ---- virtual books (state machines) ---------------------------------------
# calendar_book: monthly-reset 60/40 book, F = -(wE - w) = pressure
calendar_book <- function(index, equity_return, bond_return, target_weight, window = 5) {
  n <- length(index)
  w <- target_weight
  eq <- w; bd <- 1 - w
  first <- first_session_mask(index)
  dte <- days_to_month_end(index)

  wE <- numeric(n); D <- numeric(n); F <- numeric(n)
  for (t in seq_len(n)) {
    if (t > 1) {
      eq <- eq * (1 + equity_return[t])
      bd <- bd * (1 + bond_return[t])
    }
    total <- eq + bd
    wE[t] <- eq / total
    D[t] <- wE[t] - w
    F[t] <- -D[t]
    if (first[t]) { eq <- w * total; bd <- (1 - w) * total }
  }
  data.frame(wE = wE, drift = D, pressure = F,
             calendar_pressure = F * as.numeric(dte < window),
             days_to_month_end = dte,
             month_end = as.integer(last_session_mask(index)),
             month_start = as.integer(first),
             row.names = NULL)
}

# threshold_book: one signed trigger per |drift| >= theta crossing
threshold_book <- function(index, equity_return, bond_return, target_weight, theta) {
  n <- length(index)
  w <- target_weight
  eq <- w; bd <- 1 - w
  wE <- numeric(n); D <- numeric(n)
  trigger <- numeric(n); reset_exec <- logical(n)
  pending <- FALSE
  for (t in seq_len(n)) {
    if (t > 1) {
      eq <- eq * (1 + equity_return[t])
      bd <- bd * (1 + bond_return[t])
    }
    total <- eq + bd
    wE[t] <- eq / total
    D[t] <- wE[t] - w
    if (pending) {
      eq <- w * total; bd <- (1 - w) * total
      reset_exec[t] <- TRUE
      pending <- FALSE
    } else if (abs(D[t]) >= theta) {
      trigger[t] <- sign(D[t])
      pending <- TRUE
    }
  }
  data.frame(wE = wE, drift = D, threshold_trigger = trigger, reset_exec = reset_exec,
             row.names = NULL)
}
