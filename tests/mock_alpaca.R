# Fake Alpaca account and fake prices, used by tests/test_bot_offline.R.
# Nothing here touches the internet.
.state_file <- file.path(tempdir(), "mock_state.rds")
`%||%` <- function(a, b) if (is.null(a)) b else a
.st <- if (file.exists(.state_file)) readRDS(.state_file) else
  list(cash = 120, positions = list(AAPL = 40, XOM = 40), orders = list())
.save <- function() saveRDS(.st, .state_file)

.prices <- readRDS(Sys.getenv("BOT_MOCK_PRICES", "data/prices.rds"))
.today <- max(index(.prices$close)) + 1 + nzchar(Sys.getenv("BOT_MOCK_STALE"))

alpaca_clock <- function() list(is_open = TRUE, timestamp = paste0(.today, "T10:00:00-05:00"))
alpaca_open_orders <- function() list()
alpaca_calendar <- function(start, end) {
  d <- index(.prices$close)
  # simulate a data provider that has not published yesterday's close yet
  if (nzchar(Sys.getenv("BOT_MOCK_STALE"))) d <- c(d, max(d) + 1)
  d <- d[d >= start & d <= end]
  lapply(format(d), function(x) list(date = x))
}
alpaca_orders_since <- function(day) .st$orders_today %||% list()
alpaca_account <- function() list(equity = .st$cash + sum(unlist(.st$positions)),
                                  cash = .st$cash, trading_blocked = FALSE)
alpaca_positions <- function() lapply(names(.st$positions), function(s)
  list(symbol = to_alpaca(s), market_value = .st$positions[[s]]))
alpaca_close_position <- function(symbol) {
  s <- from_alpaca(symbol)
  .st$cash <<- .st$cash + .st$positions[[s]]; .st$positions[[s]] <<- NULL
  .st$orders[[length(.st$orders) + 1]] <<- c("sell", s); .st$orders_today <<- .st$orders; .save(); list(status = "accepted")
}
alpaca_buy_notional <- function(symbol, notional) {
  s <- from_alpaca(symbol)
  if (notional > .st$cash + 1e-9) stop("insufficient buying power")
  .st$cash <<- .st$cash - notional; .st$positions[[s]] <<- notional
  .st$orders[[length(.st$orders) + 1]] <<- c("buy", s, notional); .st$orders_today <<- .st$orders; .save()
  list(status = "accepted")
}
alpaca_daily_bars <- function(symbols, start, end, ...) download_prices(symbols, start)
download_prices <- function(tickers, from, ...) {
  keep <- intersect(tickers, colnames(.prices$close))
  list(open = .prices$open[, keep], close = .prices$close[, keep])
}
