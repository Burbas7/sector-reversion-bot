# Trading bot: sector mean-reversion, long-only, on Alpaca.
# Run it once per US trading day, after the US market opens
# (15:40 Italian time is fine all year).
#
# From RStudio (project open), in the Console:
#   source("bot.R")                                   -> dry run, sends nothing
#   Sys.setenv(BOT_DRY_RUN = "false"); source("bot.R") -> sends orders (paper account)
# From a terminal:
#   Rscript bot.R      or      BOT_DRY_RUN=false Rscript bot.R
#
# Settings come from params.csv (written by run_backtest_v2.R).

MAX_ORDERS_PER_RUN <- 20          # safety stop

source("R/universe.R"); source("R/data.R"); source("R/strategy.R")
source("R/backtest.R"); source("R/alpaca.R"); source("R/bot_logic.R")
# offline tests replace the API and the data download with fakes
if (nzchar(Sys.getenv("BOT_MOCK"))) source(Sys.getenv("BOT_MOCK"))
`%||%` <- function(a, b) if (is.null(a)) b else a

read_params <- function(file = "params.csv") {
  p <- list(lookback = 5, n_hold = 5, exit_rank = 15, market_filter = FALSE, filter_ma = 200)
  if (file.exists(file)) {
    f <- read.csv(file)
    for (k in intersect(names(p), names(f))) p[[k]] <- f[[k]][1]
  } else message("params.csv not found, using version 1 settings")
  p$market_filter <- as.logical(p$market_filter)
  p
}

run_bot <- function(dry_run = TRUE) {
  logs <- Sys.getenv("BOT_LOG_DIR", "logs")
  dir.create(logs, showWarnings = FALSE, recursive = TRUE)
  log_line <- function(...) {
    msg <- paste0(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " ", ...)
    cat(msg, "\n"); cat(msg, "\n", file = file.path(logs, "bot.log"), append = TRUE)
  }
  log_trade <- function(action, symbol, amount, signal, status) {
    f <- file.path(logs, "trades.csv")
    row <- data.frame(time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), action = action,
                      symbol = symbol, usd = round(amount, 2), signal = round(signal, 5),
                      status = status, dry_run = dry_run)
    write.table(row, f, sep = ",", row.names = FALSE, append = file.exists(f),
                col.names = !file.exists(f))
  }
  P <- read_params()
  log_line("Start. Endpoint: ", alpaca_base_url(), if (dry_run) " | DRY RUN" else "",
           " | lookback ", P$lookback, ", hold ", P$n_hold, ", exit rank ", P$exit_rank,
           ", market filter ", P$market_filter)

  # 1. Is the market open? Has the bot already traded today?
  clock <- alpaca_clock()
  if (!isTRUE(clock$is_open)) { log_line("Market closed, nothing to do."); return(invisible()) }
  today_ny <- as.Date(substr(clock$timestamp, 1, 10))
  stamp <- file.path(logs, "last_run.txt")
  if (!dry_run && file.exists(stamp) && readLines(stamp, 1) == format(today_ny)) {
    log_line("Already traded today (", format(today_ny), "), stopping."); return(invisible())
  }
  if (length(alpaca_open_orders()) > 0) {
    log_line("There are open orders from a previous run, stopping."); return(invisible())
  }
  # second guard, works even when last_run.txt is missing
  if (!dry_run && length(alpaca_orders_since(today_ny)) > 0) {
    log_line("Orders were already sent today, stopping."); return(invisible())
  }

  # 2. Prices up to yesterday's close (enough history for the 200-day filter)
  cl_map <- cluster_map()
  # prices from Alpaca (the broker's own data); BOT_DATA=yahoo switches to Yahoo
  p <- if (identical(Sys.getenv("BOT_DATA"), "yahoo"))
    download_prices(c(BENCHMARK, names(cl_map)), from = today_ny - 450,
                    to = today_ny + 1, verbose = FALSE) else
    alpaca_daily_bars(c(BENCHMARK, names(cl_map)), today_ny - 450, today_ny)
  C <- p$close[index(p$close) < today_ny]          # drop today's unfinished bar
  last_day <- max(index(C))
  # the last close must be the previous trading day, otherwise do not trade
  cal <- alpaca_calendar(today_ny - 10, today_ny - 1)
  prev_day <- max(as.Date(vapply(cal, `[[`, "", "date")))
  if (last_day != prev_day)
    stop("Last price is from ", last_day, " but the last trading day was ", prev_day,
         ": data not updated yet, not trading")
  closes <- coredata(C[, setdiff(colnames(C), BENCHMARK)])
  # do not trade on a partial universe: missing stocks change the sector means
  have <- colnames(closes)[!is.na(closes[nrow(closes), ])]
  missing <- setdiff(names(cl_map), have)
  if (length(missing) > 0.1 * length(cl_map))
    stop("Prices missing for ", length(missing), " stocks, not trading today")
  if (length(missing)) log_line("No price for: ", paste(missing, collapse = " "))
  risk_on <- TRUE
  if (P$market_filter) {
    spy <- as.numeric(na.omit(C[, BENCHMARK]))
    if (length(spy) < P$filter_ma) stop("Not enough S&P 500 history for the filter")
    risk_on <- tail(market_filter(spy, P$filter_ma), 1)
    log_line("Market filter: S&P 500 ", if (risk_on) "above" else "BELOW",
             " its ", P$filter_ma, "-day average")
  }

  # 3. Account and current positions (only stocks of our universe are managed)
  acct <- alpaca_account()
  if (isTRUE(acct$trading_blocked)) stop("Trading is blocked on this account")
  equity <- as.numeric(acct$equity); cash <- as.numeric(acct$cash)
  pos <- alpaca_positions()
  syms <- from_alpaca(vapply(pos, `[[`, "", "symbol"))
  mv <- setNames(vapply(pos, function(x) as.numeric(x$market_value), 0), syms)
  held <- intersect(syms, names(cl_map))

  plan <- plan_orders(closes, cl_map, held, equity, cash, P$lookback, P$n_hold,
                      P$exit_rank, risk_on = risk_on)
  # never sell a stock just because its price failed to download
  plan$sells <- setdiff(plan$sells, missing)
  # size the buys with the cash we expect after the sells
  keep_missing <- intersect(held, missing)
  plan <- plan_orders(closes, cl_map, held, equity, cash + sum(mv[plan$sells]),
                      P$lookback, P$n_hold, P$exit_rank, risk_on = risk_on)
  plan$sells <- setdiff(plan$sells, keep_missing)

  usd <- function(x) format(round(x, 2), big.mark = ",", nsmall = 2, scientific = FALSE)
  log_line("Signal date ", format(last_day), " | equity $", usd(equity),
           " | cash $", usd(cash), " | held: ",
           if (length(held)) paste(held, collapse = " ") else "(nothing)")
  log_line("Target: ", if (length(plan$target)) paste(plan$target, collapse = " ") else "(nothing)")
  if (length(plan$sells) + length(plan$buys) > MAX_ORDERS_PER_RUN)
    stop("Too many orders planned, stopping for safety")
  if (length(plan$sells) + length(plan$buys) == 0) log_line("No trades today.")

  # 4. Sells first, then buys
  for (x in plan$sells) {
    if (dry_run) { log_line("[dry] SELL all ", x); log_trade("sell", x, mv[[x]], plan$signal[[x]], "dry"); next }
    res <- tryCatch(alpaca_close_position(to_alpaca(x)), error = function(e) e)
    ok <- !inherits(res, "error")
    log_line(if (ok) "SELL all " else "SELL FAILED ", x, if (!ok) paste(":", conditionMessage(res)))
    log_trade("sell", x, mv[[x]], plan$signal[[x]], if (ok) res$status %||% "sent" else "error")
  }
  if (!dry_run && length(plan$sells) > 0 && length(plan$buys) > 0) {
    Sys.sleep(10)                                  # let the sells fill
    cash_now <- as.numeric(alpaca_account()$cash)
    plan <- plan_orders(closes, cl_map, setdiff(held, plan$sells), equity, cash_now,
                        P$lookback, P$n_hold, P$exit_rank, risk_on = risk_on)
    plan$sells <- character(0)
  }
  for (x in plan$buys) {
    a <- plan$amounts[[x]]
    if (dry_run) { log_line("[dry] BUY $", a, " ", x); log_trade("buy", x, a, plan$signal[[x]], "dry"); next }
    res <- tryCatch(alpaca_buy_notional(to_alpaca(x), a), error = function(e) e)
    ok <- !inherits(res, "error")
    log_line(if (ok) "BUY $" else "BUY FAILED $", a, " ", x, if (!ok) paste(":", conditionMessage(res)))
    log_trade("buy", x, a, plan$signal[[x]], if (ok) res$status %||% "sent" else "error")
  }

  if (!dry_run) writeLines(format(today_ny), stamp)
  log_line("Done.")
  invisible(plan)
}

run_bot(dry_run = !identical(tolower(Sys.getenv("BOT_DRY_RUN", "true")), "false"))
