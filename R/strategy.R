# Strategy 3.9.1 "Mean-reversion - multiple clusters"
# Kakushadze & Serur (2018), 151 Trading Strategies, SSRN 3247865, pp. 46-48.
#
# Idea: stocks in the same sector move together. If one stock fell more than
# its sector over the last few days (negative demeaned return), it is "cheap"
# and tends to catch up; if it rose more, it is "rich".
#
#   R_i       = ln(P_i(t) / P_i(t - L))            (Eq. 292)
#   R~_i      = R_i - mean of R in i's cluster      (Eq. 309)
#   D_i       = -gamma * R~_i,  gamma = I / sum|R~| (Eqs. 297-298)
#
# The same functions are used by the backtest and by the live bot, so the bot
# trades exactly what was tested.

# Log return over the last `lookback` days for every stock.
# `closes` is a matrix (dates x tickers). Row t only uses rows <= t.
lookback_returns <- function(closes, lookback) {
  n <- nrow(closes)
  out <- matrix(NA_real_, n, ncol(closes), dimnames = dimnames(closes))
  if (n > lookback) {
    out[(lookback + 1):n, ] <- log(closes[(lookback + 1):n, , drop = FALSE] /
                                     closes[1:(n - lookback), , drop = FALSE])
  }
  out
}

# Demean a vector of returns inside each cluster (Eq. 309).
# Stocks with NA and clusters with fewer than `min_size` valid stocks get NA.
demean_by_cluster <- function(r, clusters, min_size = 3) {
  out <- rep(NA_real_, length(r)); names(out) <- names(r)
  ok <- !is.na(r)
  for (k in unique(clusters)) {
    idx <- which(clusters == k & ok)
    if (length(idx) >= min_size) out[idx] <- r[idx] - mean(r[idx])
  }
  out
}

# Dollar-neutral weights of the paper (Eq. 297-298): long cheap, short rich.
# Sum of weights = 0, sum of absolute weights = 1.
dollar_neutral_weights <- function(rt) {
  w <- rep(0, length(rt)); names(w) <- names(rt)
  ok <- !is.na(rt)
  s <- sum(abs(rt[ok]))
  if (s > 0) w[ok] <- -rt[ok] / s
  w
}

# Long-only version for a small account (no short selling, no margin):
# hold the `n_hold` cheapest stocks. A stock already held is kept while it is
# still among the `exit_rank` cheapest, so the bot does not trade every name
# every day. Returns the list of stocks to hold.
select_long <- function(rt, held = character(0), n_hold = 5, exit_rank = 15) {
  rt <- rt[!is.na(rt) & rt < 0]
  ranked <- names(sort(rt))                 # most negative first
  keep <- intersect(held, head(ranked, exit_rank))
  new <- setdiff(ranked, keep)
  c(keep, head(new, max(0, n_hold - length(keep))))
}
