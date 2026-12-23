# Runs the whole bot against a fake Alpaca account with fake prices.
# No internet, no keys needed, nothing written to logs/.
# Run with: Rscript tests/test_bot_offline.R
suppressPackageStartupMessages(library(xts))

# save the real settings (API keys included) and put them back at the end
env_vars <- c("BOT_MOCK", "BOT_MOCK_PRICES", "BOT_MOCK_STALE", "BOT_DRY_RUN",
              "BOT_LOG_DIR", "ALPACA_KEY_ID", "ALPACA_SECRET_KEY")
env_saved <- Sys.getenv(env_vars, unset = NA)
restore_env <- function() {
  for (v in env_vars)
    if (is.na(env_saved[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, setNames(list(env_saved[[v]]), v))
}
source("R/universe.R")

make_prices <- function(drop = character(0)) {
  set.seed(42)
  tk <- c(BENCHMARK, names(cluster_map())); n <- 400
  d <- seq(as.Date("2025-01-01"), by = "day", length.out = 600)
  d <- d[!format(d, "%u") %in% c("6", "7")][1:n]
  C <- sapply(tk, function(s) 100 * exp(cumsum(rnorm(n, 3e-4, 0.015))))
  C[n, drop] <- NA                       # price missing on the last day
  f <- tempfile(fileext = ".rds")
  saveRDS(list(open = xts(C, d), close = xts(C, d)), f)
  f
}
state_file <- file.path(tempdir(), "mock_state.rds")
st <- function() if (file.exists(state_file)) readRDS(state_file) else NULL
fresh <- function(prices) {
  unlink(state_file)
  Sys.setenv(BOT_MOCK = "tests/mock_alpaca.R", BOT_MOCK_PRICES = prices,
             BOT_LOG_DIR = tempfile("logs"), ALPACA_KEY_ID = "test",
             ALPACA_SECRET_KEY = "test")
}
run <- function(dry) { Sys.setenv(BOT_DRY_RUN = if (dry) "true" else "false")
  invisible(suppressMessages(capture.output(source("bot.R")))) }

# 1. dry run sends nothing
fresh(make_prices()); run(TRUE)
stopifnot(is.null(st()))

# 2. real run: account value unchanged, cash never negative, orders sent
run(FALSE); s <- st()
stopifnot(!is.null(s), s$cash >= -1e-9, length(s$orders) > 0,
          abs(s$cash + sum(unlist(s$positions)) - 200) < 1e-6)

# 3. second run the same day: no new orders
n_orders <- length(s$orders); run(FALSE)
stopifnot(length(st()$orders) == n_orders)

# 4. a held stock with no price today is not sold
fresh(make_prices(drop = "XOM")); run(FALSE)
stopifnot("XOM" %in% names(st()$positions))

# 5. too many prices missing: the bot stops without trading
fresh(make_prices(drop = names(cluster_map())[1:20]))
err <- tryCatch({ run(FALSE); NULL }, error = function(e) conditionMessage(e))
stopifnot(!is.null(err), grepl("Prices missing", err), is.null(st()))

# 6. prices one day behind the trading calendar: the bot stops
fresh(make_prices()); Sys.setenv(BOT_MOCK_STALE = "1")
err <- tryCatch({ run(FALSE); NULL }, error = function(e) conditionMessage(e))
stopifnot(!is.null(err), grepl("data not updated", err), is.null(st()))
Sys.unsetenv("BOT_MOCK_STALE")

restore_env()
cat("All bot tests passed\n")
