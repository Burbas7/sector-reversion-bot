# Backtest engine.
# Timing: the signal is computed with closing prices of day t and the orders
# are executed at the OPEN of day t+1. Portfolio values are measured at opens,
# so a position bought at the open earns open-to-open returns. No information
# from day t+1 is used to decide the trades of day t+1.

# Open-to-open simple returns, with 0 where a price is missing.
open_returns <- function(opens) {
  r <- opens / rbind(NA, opens[-nrow(opens), , drop = FALSE]) - 1
  r[is.na(r)] <- 0
  r
}

# Demeaned signal for every day (dates x tickers).
signal_matrix <- function(closes, clusters, lookback) {
  R <- lookback_returns(closes, lookback)
  S <- R
  for (t in seq_len(nrow(R))) S[t, ] <- demean_by_cluster(R[t, ], clusters)
  S
}

# Version 1: the paper's dollar-neutral portfolio, fully rebalanced every day.
# `cost` is paid on every dollar traded (spread + commissions), as a fraction.
run_dollar_neutral <- function(S, opens, cost, start) {
  n <- nrow(S); ro <- open_returns(opens)
  value <- rep(1, n); turnover <- rep(0, n)
  w <- setNames(rep(0, ncol(S)), colnames(S))
  for (t in start:(n - 1)) {
    # returns from open t to open t+1 on the weights held
    pr <- sum(w * ro[t + 1, ])
    value[t + 1] <- value[t] * (1 + pr)
    w <- w * (1 + ro[t + 1, ]) / (1 + pr)
    # new target from the close of day t, traded at the open of t+1
    s <- S[t, ]; s[is.na(opens[t + 1, ])] <- NA
    target <- dollar_neutral_weights(s)
    turnover[t + 1] <- sum(abs(target - w))
    value[t + 1] <- value[t + 1] * (1 - cost * turnover[t + 1])
    w <- target
  }
  list(value = value, turnover = turnover)
}

# Version 2: long-only, what the bot really does with a small account.
# Buys `n_hold` names with 1/n_hold of the account each, sells a name only when
# it leaves the top `exit_rank`. Held names are not rebalanced, so each trade is
# a real order (1 buy or 1 sell).
run_long_only <- function(S, opens, cost, start, capital = 200,
                          n_hold = 5, exit_rank = 15, min_order = 1, risk_on = NULL) {
  n <- nrow(S); ro <- open_returns(opens)
  value <- rep(capital, n); trades <- integer(n)
  h <- setNames(numeric(0), character(0)); cash <- capital
  log <- vector("list", n)
  for (t in start:(n - 1)) {
    if (length(h)) h <- h * (1 + ro[t + 1, names(h)])
    nav <- cash + sum(h)
    s <- S[t, ]; s[is.na(opens[t + 1, ])] <- NA
    # market filter (version 2): when it is off, hold nothing
    target <- if (!is.null(risk_on) && !risk_on[t]) character(0) else
      select_long(s, names(h), n_hold, exit_rank)
    sells <- setdiff(names(h), target)
    # a held stock with no open price today cannot be sold today
    sells <- sells[!is.na(opens[t + 1, sells])]
    for (x in sells) {
      cash <- cash + h[[x]] * (1 - cost); h <- h[names(h) != x]
    }
    buys <- setdiff(target, names(h))
    for (x in buys) {
      amount <- min(nav / n_hold, cash)
      if (amount < min_order) break
      h[x] <- amount * (1 - cost); cash <- cash - amount
    }
    trades[t + 1] <- length(sells) + length(intersect(buys, names(h)))
    value[t + 1] <- cash + sum(h)
  }
  list(value = value, trades = trades)
}

# Market filter: TRUE when the index closes above its moving average.
# Uses closes up to day t only. Days without enough history count as TRUE.
market_filter <- function(index_close, ma = 200) {
  m <- stats::filter(index_close, rep(1 / ma, ma), sides = 1)
  ok <- index_close > as.numeric(m)
  ok[is.na(ok)] <- TRUE
  ok
}

# Summary statistics on a value series (only rows from `from` on).
perf_stats <- function(value, dates, from) {
  v <- value[from:length(value)]; d <- dates[from:length(dates)]
  r <- diff(v) / head(v, -1)
  years <- as.numeric(diff(range(d))) / 365.25
  c(CAGR_pct    = 100 * ((tail(v, 1) / v[1])^(1 / years) - 1),
    Vol_pct     = 100 * sd(r) * sqrt(252),
    Sharpe      = if (sd(r) > 0) mean(r) / sd(r) * sqrt(252) else NA,
    MaxDD_pct   = 100 * min(v / cummax(v) - 1),
    Final_x     = tail(v, 1) / v[1])
}
