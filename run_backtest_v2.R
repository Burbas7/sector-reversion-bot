# Version 2: fewer trades and a market filter, with an honest train/test split.
#
# 1. A small grid of settings is tested ONLY on the training years (2010-2018).
# 2. The best one (Sharpe after costs, at least 1 trade per day on average)
#    is chosen without looking at the test years.
# 3. That single choice is then run on the test years (2019 onwards).
# The test result is the one to believe. The chosen settings are saved in
# params.csv and the bot reads them from there.
#
# In RStudio: open the project, open this file, press Source.

TRAIN_END  <- "2018-12-31"
COST       <- 0.0005       # 0.05% per trade
CAPITAL    <- 200
MIN_TRADES <- 1            # you asked for 1-10 trades per day
GRID <- expand.grid(lookback = c(5, 10, 20), n_hold = c(5, 10),
                    exit_mult = c(3, 5), filter = c(FALSE, TRUE))
GRID$exit_rank <- GRID$n_hold * GRID$exit_mult
FILTER_MA  <- 200          # market filter: S&P 500 above its 200-day average
V1 <- list(lookback = 5, n_hold = 5, exit_rank = 15, filter = FALSE)

for (p in c("quantmod", "xts", "TTR"))
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
source("R/universe.R"); source("R/data.R"); source("R/strategy.R"); source("R/backtest.R")
dir.create("results", showWarnings = FALSE)

# ---- Data (same cache as version 1) ----------------------------------------
cl_map <- cluster_map()
prices <- load_prices(c(BENCHMARK, names(cl_map)), from = "2010-01-01")
ok    <- !is.na(as.numeric(prices$close[, BENCHMARK]))
dates <- index(prices$close)[ok]
tick  <- intersect(names(cl_map), colnames(prices$close))
C <- coredata(prices$close)[ok, tick, drop = FALSE]
O <- coredata(prices$open)[ok, tick, drop = FALSE]
spy_close <- as.numeric(prices$close[ok, BENCHMARK])
spy_open  <- as.numeric(prices$open[ok, BENCHMARK])
clusters  <- cl_map[tick]

start <- FILTER_MA + 1                         # same start for every version
split <- max(which(dates <= as.Date(TRAIN_END)))
risk_on <- market_filter(spy_close, FILTER_MA)
spy <- spy_open / spy_open[start]
spy_ret <- diff(spy) / head(spy, -1)

beta <- function(v, from, to) {
  r <- diff(v[from:to]) / head(v[from:to], -1)
  unname(coef(lm(r ~ spy_ret[from:(to - 1)]))[2])
}
stats <- function(v, trades, from, to) {
  s <- perf_stats(v[1:to], dates[1:to], from)
  c(s[c("CAGR_pct", "Vol_pct", "Sharpe", "MaxDD_pct")],
    Beta = beta(v, from, to),
    Trades_day = if (is.null(trades)) NA else mean(trades[(from + 1):to]))
}

signals <- list()
get_signal <- function(L) {
  k <- as.character(L)
  if (is.null(signals[[k]])) signals[[k]] <<- signal_matrix(C, clusters, L)
  signals[[k]]
}
run <- function(cfg) run_long_only(get_signal(cfg$lookback), O, COST, start, CAPITAL,
                                   cfg$n_hold, cfg$exit_rank,
                                   risk_on = if (cfg$filter) risk_on else NULL)

# ---- 1. Grid on the training years only -------------------------------------
cat("Testing", nrow(GRID), "settings on", format(dates[start]), "-", format(dates[split]), "\n")
res <- vector("list", nrow(GRID))
for (i in seq_len(nrow(GRID))) {
  r <- run(GRID[i, ])
  res[[i]] <- list(run = r,
                   train = stats(r$value, r$trades, start, split),
                   test  = stats(r$value, r$trades, split, length(dates)))
  cat(".")
}
cat("\n")
train_tab <- cbind(GRID[, c("lookback", "n_hold", "exit_rank", "filter")],
                   round(t(sapply(res, `[[`, "train")), 2))

# ---- 2. Choose using training results only -----------------------------------
eligible <- which(train_tab$Trades_day >= MIN_TRADES)
if (length(eligible) == 0) {
  message("No setting reaches ", MIN_TRADES, " trade/day: choosing among all")
  eligible <- seq_len(nrow(GRID))
}
best <- eligible[which.max(train_tab$Sharpe[eligible])]
chosen <- GRID[best, ]
cat("\nTraining results, sorted by Sharpe:\n")
print(train_tab[order(-train_tab$Sharpe), ], row.names = FALSE)
cat("\nChosen on training data: lookback", chosen$lookback, "| stocks held", chosen$n_hold,
    "| exit rank", chosen$exit_rank, "| market filter", chosen$filter, "\n")

write.csv(data.frame(lookback = chosen$lookback, n_hold = chosen$n_hold,
                     exit_rank = chosen$exit_rank, market_filter = chosen$filter,
                     filter_ma = FILTER_MA, chosen_on = paste("2010 -", TRAIN_END)),
          "params.csv", row.names = FALSE)

# ---- 3. The test that matters -----------------------------------------------
v1 <- run(V1); v2 <- res[[best]]$run
n <- length(dates)
final <- rbind(
  "V1, train"  = stats(v1$value, v1$trades, start, split),
  "V2, train"  = res[[best]]$train,
  "SPY, train" = stats(spy, NULL, start, split),
  "V1, test"   = stats(v1$value, v1$trades, split, n),
  "V2, test"   = res[[best]]$test,
  "SPY, test"  = stats(spy, NULL, split, n))
cat("\nCosts", 100 * COST, "% per trade. TEST = from", format(dates[split]), "to", format(dates[n]), "\n")
print(round(final, 2))
write.csv(round(final, 3), "results/v2_summary.csv")

# Did the training ranking hold in the test? (top 5 of training)
top <- head(order(-train_tab$Sharpe), 5)
check <- cbind(train_tab[top, 1:4], Train_Sharpe = train_tab$Sharpe[top],
               Test_Sharpe = round(sapply(res[top], function(x) x$test["Sharpe"]), 2))
cat("\nTop 5 settings of training, and how they did in the test:\n")
print(check, row.names = FALSE)

yr <- format(dates[start:n], "%Y")
yearly <- function(v) { v <- v[start:n]; e <- tapply(v, yr, tail, 1)
  round(100 * (e / c(v[1], head(e, -1)) - 1), 1) }
yearly_tab <- data.frame(V1 = yearly(v1$value), V2 = yearly(v2$value), SPY = yearly(spy))
cat("\nReturn % by year:\n"); print(yearly_tab)
write.csv(yearly_tab, "results/v2_yearly.csv")

plot_v2 <- function() {
  idx <- start:n
  m <- cbind(v1$value[idx] / CAPITAL, v2$value[idx] / CAPITAL, spy[idx])
  cols <- c("#9bbbe0", "#1f6fb2", "#777777")
  op <- par(mfrow = c(2, 1), mar = c(3, 4.5, 3, 1))
  matplot(dates[idx], m, type = "l", lty = 1, lwd = 2, log = "y", col = cols, xaxt = "n",
          xlab = "", ylab = "Growth of 1 (log)", main = "Version 2 vs version 1 vs S&P 500")
  axis.Date(1, dates[idx]); abline(v = dates[split], lty = 2)
  text(dates[split], max(m), " test period", adj = c(0, 1), cex = 0.8)
  legend("topleft", c("V1", "V2 (chosen on 2010-2018)", "SPY"), col = cols, lwd = 2, bty = "n")
  dd <- sapply(1:3, function(j) 100 * (m[, j] / cummax(m[, j]) - 1))
  matplot(dates[idx], dd, type = "l", lty = 1, lwd = 1.5, col = cols, xaxt = "n",
          xlab = "", ylab = "Drawdown %", main = "Drawdowns")
  axis.Date(1, dates[idx]); abline(v = dates[split], lty = 2)
  par(op)
}
png("results/v2_equity.png", 1400, 1000, res = 140); plot_v2(); invisible(dev.off())
if (interactive()) plot_v2()
cat("\nSaved: params.csv (read by the bot), results/v2_summary.csv, v2_yearly.csv, v2_equity.png\n")
