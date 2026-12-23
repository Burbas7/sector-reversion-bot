# Decide today's orders. Pure function: no internet, so it can be tested.
#
# closes      matrix of daily closes (dates x tickers), last row = last completed day
# clusters    named vector ticker -> sector
# held        tickers currently held by the bot (Yahoo format)
# equity      total account value in USD
# cash        money available for buying, in USD
# risk_on     FALSE when the market filter says to stay out
plan_orders <- function(closes, clusters, held, equity, cash,
                        lookback = 5, n_hold = 5, exit_rank = 15, min_order = 1,
                        risk_on = TRUE) {
  r <- lookback_returns(closes, lookback)
  signal <- demean_by_cluster(r[nrow(r), ], clusters[colnames(closes)])
  # risk_on = FALSE (market filter of version 2): sell everything, buy nothing
  target <- if (risk_on) select_long(signal, held, n_hold, exit_rank) else character(0)
  sells <- setdiff(held, target)
  buys <- setdiff(target, held)

  # money for buys: current cash plus what the sells should bring in
  per_name <- equity / n_hold
  budget <- cash
  amounts <- numeric(0)
  for (x in buys) {
    a <- floor(min(per_name, budget) * 100) / 100
    if (a < min_order) break
    amounts[x] <- a; budget <- budget - a
  }
  list(signal = signal, target = target, sells = sells,
       buys = names(amounts), amounts = amounts)
}
