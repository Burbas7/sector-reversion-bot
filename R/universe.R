# Stock universe: large US stocks grouped into sector clusters.
# The clusters are the "K clusters" of strategy 3.9.1 in Kakushadze & Serur (2018).
# Small sectors are merged so that every cluster has at least 5 stocks.
# Note: this is TODAY's list of large companies, so a backtest on it has
# survivorship bias (firms that failed or shrank since 2010 are missing).
# BNY was BK until 21 May 2026. The backtest in the README ran with BK, which
# Yahoo no longer returns, so it used 105 stocks; the bot trades BNY.

UNIVERSE <- list(
  "Technology" = c("AAPL", "MSFT", "NVDA", "AVGO", "ORCL", "CRM", "ADBE", "AMD",
                   "INTC", "CSCO", "QCOM", "TXN", "IBM", "INTU", "ACN", "AMAT", "MU"),
  "Communication" = c("GOOGL", "META", "NFLX", "DIS", "CMCSA", "T", "VZ", "TMUS"),
  "Consumer discretionary" = c("AMZN", "TSLA", "HD", "LOW", "MCD", "SBUX", "NKE",
                               "BKNG", "TJX", "GM", "F"),
  "Consumer staples" = c("WMT", "COST", "PG", "KO", "PEP", "PM", "MO", "MDLZ",
                         "CL", "TGT"),
  "Financials" = c("JPM", "BAC", "WFC", "C", "GS", "MS", "BLK", "SCHW", "AXP", "V",
                   "MA", "PYPL", "SPGI", "CB", "USB", "PNC", "BNY", "MET", "AIG",
                   "COF", "BRK-B"),
  "Health care" = c("UNH", "JNJ", "LLY", "PFE", "MRK", "ABBV", "ABT", "TMO", "DHR",
                    "BMY", "AMGN", "GILD", "MDT", "ISRG", "CVS"),
  "Industrials & materials" = c("CAT", "DE", "BA", "HON", "GE", "LMT", "RTX", "UPS",
                                "UNP", "MMM", "FDX", "EMR", "GD", "LIN"),
  "Energy" = c("XOM", "CVX", "COP", "SLB", "EOG"),
  "Utilities & real estate" = c("NEE", "DUK", "SO", "AMT", "SPG")
)

BENCHMARK <- "SPY"

# Named vector: ticker -> cluster
cluster_map <- function(universe = UNIVERSE) {
  setNames(rep(names(universe), lengths(universe)), unlist(universe, use.names = FALSE))
}

# Yahoo writes BRK-B, Alpaca writes BRK.B
to_alpaca <- function(x) gsub("-", ".", x, fixed = TRUE)
from_alpaca <- function(x) gsub(".", "-", x, fixed = TRUE)
