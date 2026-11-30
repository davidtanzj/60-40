# Forecasting 60/40 Rebalancing Flows

This project tests whether the rebalancing of balanced 60/40 equity–bond portfolios leaves a predictable footprint in next-day US equity versus Treasury returns, and whether that footprint can be traded after costs.

When equities outperform bonds, a 60/40 portfolio drifts above its 60% equity target, so its manager has to sell equities and buy bonds to reset it. J.P. Morgan put the potential equity selling at June 2026 quarter-end at up to $165 billion. Because the rebalancing rules are mechanical, the size and direction of that demand can be estimated from prices alone. The project builds that estimate, uses it to forecast returns, and backtests a trading strategy on it.

## Hypotheses

| | Hypothesis |
| --- | --- |
| **H1, mechanism** | Relative SPY–IEF returns make simulated 60/40 portfolios drift, which creates potential rebalancing pressure. |
| **H2, prediction** | Inferred pressure helps forecast next-session SPY minus IEF returns beyond lagged market information. |
| **H3, economic value** | Trading rules based on pressure beat a simple reversal benchmark on a risk-adjusted basis. |

## Key results

| Result | Value |
| --- | --- |
| Next-day SPY–IEF return spread between the extreme pressure quintiles | ≈18 bp |
| Models that beat the historical-mean forecast out of sample | 1 of 5 (boosted trees, +2.3% OOS R-squared) |
| Gross Sharpe ratio, rebalancing strategy (reversal benchmark: 0.40) | 0.86 |
| Net Sharpe ratio at 5 bp per leg, original strategy → no-trade band | −0.88 → +0.61 |
| Annualised turnover, original strategy → no-trade band | 141.0× → 17.3× (−88%) |

## Data

Daily data from 2002 to 2026, downloaded with `quantmod`:

- **SPY**: US equities
- **IEF**: 7–10-year US Treasuries
- **VIX**: equity implied volatility, used as a market-condition control

Engineered features include lagged relative returns, rolling volatility and SPY–IEF correlation, calendar variables, and the inferred-pressure signal.

## Method

### 1. Inferred rebalancing pressure

Simulated 60/40 portfolios turn daily SPY and IEF returns into a signed pressure signal:

1. Update each portfolio's holdings with the day's SPY and IEF returns.
2. Apply its rebalancing rule (calendar, threshold, or both).
3. Measure the pre-trade equity weight `w(E,t)`.
4. Take the gap to target: `P(t) = 0.60 − w(E,t)`.
5. Aggregate across the simulated portfolios.

A positive `P(t)` means potential equity buying and a negative one means potential selling. For example, a $60m/$40m portfolio whose equities rise 5% while bonds stay flat has an equity weight of 63 / 103 = 61.17%, which gives a pressure reading of −1.17 percentage points (equity selling).

Pressure is inferred from simulated portfolio rules, not observed orders.

### 2. Forecasting

The target is the next-session relative return:

```
r(E,t+1) − r(B,t+1) = α + β·P(t) + γᵀ·X(t) + ε(t+1)
```

where `X(t)` holds lagged returns, volatility, and calendar controls. Five models are compared with a historical-mean benchmark:

| Model | MSE (×10⁻⁴) | OOS R-squared vs benchmark |
| --- | --- | --- |
| M0 Historical mean | 1.0208 | — |
| M1 OLS | 1.0285 | −0.83% |
| M2 Ridge | 1.0232 | −0.31% |
| M3 Lasso | 1.0267 | −0.66% |
| M4 Elastic Net | 1.0273 | −0.72% |
| M5 Boosted trees | 0.9965 | +2.30% |

All models are evaluated with expanding-window walk-forward validation: each fold trains on earlier data, forecasts the next block, then adds that block to the training history and refits, so no forecast uses future information.

Boosted trees win because rebalancing is a tail effect. A fund only rebalances once drift is large, so pressure predicts returns at the extremes and very little in the middle. The linear models fit one straight line through that shape and end up close to zero.

### 3. Trading strategy

The strategy combines the model forecasts with mechanical calendar and threshold signals and trades only when both agree on direction. Pressure is computed at the day T close, an equity–Treasury relative-value position is opened at the T+1 open, and it is closed at the T+1 close.

The strategy earns a 0.86 gross Sharpe ratio against 0.40 for a simple reversal rule, but trading every day makes it lose money after costs. It turns over 141 times a year, costs 14.1% a year at 5 bp per leg, and breaks even only at 2.8 bp per leg.

No-trade bands fix most of this. The signal `w = 0.5 × (modified threshold + modified calendar)` is traded with hysteresis:

- **Enter** when flat and |w| ≥ 0.6 at the close, at the next open.
- **Hold** while w stays at or above 0.3 in the position's direction.
- **Exit** at the next open once w falls below 0.3.

| Metric | Original | No-trade band |
| --- | --- | --- |
| Gross Sharpe | 0.86 | 0.75 |
| Net Sharpe at 5 bp | −0.88 | +0.61 |
| Annualised turnover | 141.0× | 17.3× |
| Annual transaction costs | 14.10% | 1.73% |

The banded strategy makes 299 entries and holds each for 3.7 sessions on average.

## Limitations

- **Association, not causation.** The 18 bp spread comes from grouping past data after the fact.
- **Execution.** Fills at the next open and close are assumed, and market impact and capacity are not assessed.
- **Inferred signal.** Pressure comes from simulated portfolio rules, so it may differ from real institutional rebalancing.

## Repository structure

```
R/
├── main.R       Runs everything: data download, strategy and variants, bootstrap, forecasting models
├── signals.R    Drift, calendar and threshold signals, virtual books, calendar masks
├── strategy.R   Strategy weight, costed ledgers, metrics, variants A–E, block bootstrap
├── models.R     The 5 forecasting models (fit_predict)
└── features.R   Full feature matrix builder (build_features)
```

## Running the project

You need R and an internet connection (the data comes from Yahoo Finance). Install the packages once:

```r
install.packages(c("tidyverse", "quantmod", "glmnet", "xgboost",
                   "PerformanceAnalytics", "zoo"))
```

Then, from the repo root:

```r
source("R/main.R")
```

## Tech stack

R in RStudio, with:

- `tidyverse` / `dplyr` for data handling
- `quantmod` for market data
- `glmnet` for Ridge, Lasso, and Elastic Net
- `xgboost` for boosted trees
- `PerformanceAnalytics` for Sharpe ratios and backtest statistics
- `ggplot2` for charts

## Author

Built by [David Tan](https://github.com/davidtanzj).
