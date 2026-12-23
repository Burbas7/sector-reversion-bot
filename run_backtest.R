# Backtest of strategy 3.9.1 (sector mean-reversion) on large US stocks.
# Open this file in RStudio, set the working directory to the project folder
# (Session > Set Working Directory > To Source File Location) and press Source.
# The first run downloads prices from Yahoo and takes a few minutes.

# ---- Settings --------------------------------------------------------------
FROM         <- "2010-01-01"
LOOKBACK     <- 5          # days used to measure the recent move
CAPITAL      <- 200        # starting capital of the long-only version (USD)
N_HOLD       <- 5          # stocks held by the long-only version
EXIT_RANK    <- 15         # a held stock is sold when it leaves this top rank
COSTS        <- c("No costs" = 0, "Spread 0.05%" = 0.0005, "Spread 0.10%" = 0.0010)
MAIN_COST    <- 0.0005     # cost used for charts, trade log and sensitivity
SPLIT_DATE   <- "2019-01-01"   # results are also shown before/after this date

for (p in c("quantmod", "xts", "TTR"))
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
source("R/universe.R"); source("R/data.R"); source("R/strategy.R"); source("R/backtest.R")
dir.create("results", showWarnings = FALSE)

# ---- Data ------------------------------------------------------------------
cl_map <- cluster_map()
prices <- load_prices(c(BENCHMARK, names(cl_map)), from = FROM)
ok    <- !is.na(as.numeric(prices$close[, BENCHMARK]))   # SPY calendar
dates <- index(prices$close)[ok]
tick  <- intersect(names(cl_map), colnames(prices$close))
C <- coredata(prices$close)[ok, tick, drop = FALSE]
O <- coredata(prices$open)[ok, tick, drop = FALSE]
spy_open <- as.numeric(prices$open[ok, BENCHMARK])
clusters <- cl_map[tick]
start <- LOOKBACK + 1

# ---- Run -------------------------------------------------------------------
S <- signal_matrix(C, clusters, LOOKBACK)
spy <- spy_open / spy_open[start]

rows <- list(); curves <- list()
for (k in names(COSTS)) {
  dn <- run_dollar_neutral(S, O, COSTS[[k]], start)
  lo <- run_long_only(S, O, COSTS[[k]], start, CAPITAL, N_HOLD, EXIT_RANK)
  rows[[paste("Dollar-neutral,", k)]] <- c(perf_stats(dn$value, dates, start),
    Turnover_day = mean(dn$turnover[(start + 1):length(dates)]), Trades_day = NA)
  rows[[paste("Long-only,", k)]] <- c(perf_stats(lo$value, dates, start),
    Turnover_day = NA, Trades_day = mean(lo$trades[(start + 1):length(dates)]))
  if (COSTS[[k]] == MAIN_COST) { main_dn <- dn; main_lo <- lo }
}
rows[["S&P 500 (SPY) buy and hold"]] <- c(perf_stats(spy, dates, start),
                                          Turnover_day = NA, Trades_day = NA)
summary_tab <- round(do.call(rbind, rows), 3)

cat("\nPeriod:", format(dates[start]), "to", format(tail(dates, 1)),
    "| stocks:", length(tick), "| lookback:", LOOKBACK, "days\n\n")
print(summary_tab)
write.csv(summary_tab, "results/summary.csv")

tr <- main_lo$trades[(start + 1):length(dates)]
cat(sprintf("\nLong-only trades per day: mean %.1f, max %d, days with no trade %.0f%%\n",
            mean(tr), max(tr), 100 * mean(tr == 0)))

# ---- Before / after split (a strategy that only worked in one half is suspect)
split <- which(dates >= as.Date(SPLIT_DATE))[1]
halves <- rbind(
  "Long-only, first half"      = perf_stats(main_lo$value[1:split], dates[1:split], start),
  "Long-only, second half"     = perf_stats(main_lo$value, dates, split),
  "Dollar-neutral, first half" = perf_stats(main_dn$value[1:split], dates[1:split], start),
  "Dollar-neutral, second half"= perf_stats(main_dn$value, dates, split),
  "SPY, first half"            = perf_stats(spy[1:split], dates[1:split], start),
  "SPY, second half"           = perf_stats(spy, dates, split))
cat("\nBefore and after", SPLIT_DATE, "(costs", 100 * MAIN_COST, "%):\n")
print(round(halves, 2))

# ---- Sensitivity to the lookback (robust strategies do not depend on one value)
sens <- t(sapply(c(1, 3, 5, 10, 20), function(L) {
  lo <- run_long_only(signal_matrix(C, clusters, L), O, MAIN_COST, L + 1,
                      CAPITAL, N_HOLD, EXIT_RANK)
  c(Lookback = L, perf_stats(lo$value, dates, max(start, L + 1))[c("CAGR_pct", "Sharpe", "MaxDD_pct")])
}))
cat("\nLong-only with different lookbacks:\n"); print(round(sens, 2))
write.csv(round(sens, 3), "results/sensitivity.csv", row.names = FALSE)

# ---- Yearly returns
yr <- format(dates[start:length(dates)], "%Y")
yearly <- function(v) {
  v <- v[start:length(v)]; e <- tapply(v, yr, tail, 1)
  round(100 * (e / c(v[1], head(e, -1)) - 1), 1)
}
yearly_tab <- data.frame(LongOnly = yearly(main_lo$value),
                         DollarNeutral = yearly(main_dn$value), SPY = yearly(spy))
cat("\nReturn % by year (costs", 100 * MAIN_COST, "%):\n"); print(yearly_tab)
write.csv(yearly_tab, "results/yearly.csv")

# ---- Charts
plot_equity <- function() {
  idx <- start:length(dates)
  m <- cbind(main_lo$value[idx] / CAPITAL, main_dn$value[idx], spy[idx])
  cols <- c("#1f6fb2", "#e07b00", "#777777")
  op <- par(mfrow = c(2, 1), mar = c(3, 4.5, 3, 1))
  matplot(dates[idx], m, type = "l", lty = 1, lwd = 2, log = "y", col = cols,
          xaxt = "n", xlab = "", ylab = "Growth of 1 (log)",
          main = "Sector mean-reversion (Kakushadze & Serur 3.9.1) vs S&P 500")
  axis.Date(1, dates[idx])
  legend("topleft", c("Long-only (bot)", "Dollar-neutral (paper)", "SPY buy and hold"),
         col = cols, lwd = 2, bty = "n")
  dd <- sapply(1:3, function(j) 100 * (m[, j] / cummax(m[, j]) - 1))
  matplot(dates[idx], dd, type = "l", lty = 1, lwd = 1.5, col = cols, xaxt = "n",
          xlab = "", ylab = "Drawdown %", main = "Drawdowns")
  axis.Date(1, dates[idx])
  par(op)
}
png("results/equity.png", 1400, 1000, res = 140); plot_equity(); invisible(dev.off())
if (interactive()) plot_equity()

cat("\nSaved in", file.path(getwd(), "results"),
    ": summary.csv, yearly.csv, sensitivity.csv, equity.png\n",
    "Not included: taxes, currency conversion, short borrow fees.\n")
