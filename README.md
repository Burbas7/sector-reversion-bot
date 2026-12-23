# Sector mean-reversion: backtest and paper-trading bot in R

I implemented strategy 3.9.1, "Mean-reversion – multiple clusters", from
Kakushadze, Z. and Serur, J. A. (2018), *151 Trading Strategies*, SSRN 3247865 (pp. 46-48),
tested it on US large caps from 2010 to 2026, and run it every day on an Alpaca paper account.

**Main result.** Before costs the signal works (Sharpe 0.50 for the paper's dollar-neutral
version, with no market exposure). After a realistic cost of 0.05% per trade, no version
beats buying and holding the S&P 500, and the setting chosen on 2010-2018 loses about half
of its Sharpe ratio on 2019-2026.

## The strategy

Stocks in the same sector tend to move together. When a stock falls more than its sector
over a few days, the gap tends to close.

For each stock *i* in sector cluster *A*, with closing prices:

- return over the last *L* days: `R_i = ln(P_i(t) / P_i(t-L))` (Eq. 292)
- return relative to the sector: `R~_i = R_i - mean(R_j, j in A)` (Eq. 309)
- paper version, dollar-neutral: position `D_i = -γ R~_i`, with `γ = I / Σ|R~_i|` (Eqs. 297-298)

Two implementations:

- **Dollar-neutral** (as in the paper): long the stocks below their sector, short the ones
  above, fully rebalanced every day.
- **Long-only** (what the bot trades): holds the *N* stocks with the most negative `R~_i`
  and sells one when it leaves the *K* cheapest. It needs no short selling or margin, so it
  works with a small account and fractional shares.

Universe: 106 large US stocks in 9 sector clusters (`R/universe.R`). The backtests below
used 105, because BNY Mellon changed its ticker from BK to BNY in May 2026 and the old
ticker no longer returns data.

## Method

- Signal at the close of day *t*, trades at the **open of day t+1**: no look-ahead.
- Daily prices adjusted for splits and dividends (Yahoo Finance via `quantmod`).
- Costs of 0%, 0.05% and 0.10% of the traded amount, applied to every trade.
- Version 2 settings chosen **only on 2010-2018**, then run unchanged on 2019-2026.
- Tests check the maths of the signal, the absence of look-ahead and the bot's order logic
  against a fake broker (`tests/`, run automatically on GitHub at every push).

## Results

### Version 1 (lookback 5 days, 5 stocks), 2010-2026

| | CAGR % | Volatility % | Sharpe | Max drawdown % |
|---|---|---|---|---|
| Dollar-neutral, no costs | 3.5 | 7.4 | 0.50 | -16.2 |
| Dollar-neutral, 0.05% costs | -4.4 | 7.4 | -0.58 | -59.4 |
| Long-only, no costs | 22.8 | 26.6 | 0.91 | -51.1 |
| Long-only, 0.05% costs | 14.8 | 26.6 | 0.65 | -51.7 |
| Long-only, 0.10% costs | 7.4 | 26.6 | 0.40 | -57.7 |
| S&P 500 (SPY) buy and hold | 13.5 | 16.5 | 0.85 | -32.0 |

The dollar-neutral version turns over 63% of the portfolio per day, so 0.05% of cost per
trade is enough to remove the whole edge. The long-only version trades 2.7 times a day and
costs take about 8 points of return per year. Its higher return comes with much higher
risk: lower Sharpe and deeper drawdowns than the index. Version 1 is also drawn in the
chart of version 2 below.

### Version 2: fewer trades and a market filter, train/test split

Grid of 24 settings on 2010-2018: lookback 5/10/20 days, 5 or 10 stocks, exit rank 3x or
5x the number of stocks, with or without a filter that moves to cash when the S&P 500 is
below its 200-day average. Rule: highest Sharpe with at least 1 trade per day on average.

Chosen: lookback 10 days, 10 stocks, exit rank 50, market filter on (`params.csv`).

| 0.05% costs | Period | CAGR % | Vol % | Sharpe | Max DD % | Beta | Trades/day |
|---|---|---|---|---|---|---|---|
| Version 1 | 2010-2018 | 17.1 | 23.3 | 0.80 | -28.5 | 1.27 | 2.6 |
| Version 2 | 2010-2018 | 15.9 | 15.6 | 1.03 | -25.7 | 0.70 | 1.7 |
| SPY | 2010-2018 | 11.9 | 14.2 | 0.86 | -20.2 | 1.00 | |
| Version 1 | 2019-2026 | 13.2 | 29.6 | 0.57 | -51.7 | 1.26 | 2.7 |
| Version 2 | 2019-2026 | 7.2 | 17.3 | 0.49 | -28.2 | 0.51 | 1.6 |
| SPY | 2019-2026 | 16.1 | 18.4 | 0.91 | -32.0 | 1.00 | |

The five best settings on 2010-2018 had Sharpe ratios from 0.87 to 1.03. On 2019-2026
they scored between 0.49 and 0.83. The chosen setting fell from 1.03 to 0.49, and with a
beta of 0.51 its test return is close to what a mix of half S&P 500 and half cash would
have earned. The market filter hurt in the test: it sold after the 2020 crash and bought
back late, and did the same in 2023.

![Version 2](results/v2_equity.png)

### What I take from it

1. The effect in the paper exists in this data, but it is small compared with the cost of
   trading it every day.
2. Picking the best of 24 settings made the in-sample result look better than the
   strategy really is. The out-of-sample period gave the honest number.
3. Survivorship bias: the universe is today's large caps, so all results above are
   somewhat optimistic.

## Live paper trading

`bot.R` runs every US trading day through GitHub Actions on an Alpaca **paper** account
with the version 2 settings. Every order goes to `logs/trades.csv` and every run to
`logs/bot.log`, so backtest and live behaviour can be compared.

Safety checks: it stops if the market is closed, if orders were already sent that day, if
orders are still open, or if prices are missing for more than 10% of the stocks. It never
sells a stock only because its price failed to download. It uses the live endpoint only if
`ALPACA_LIVE=yes-i-understand` is set, and the workflow never sets it.

## Project structure

```
R/universe.R          stocks and sector clusters
R/data.R              price download and cache
R/strategy.R          the strategy, shared by backtest and bot
R/backtest.R          backtest engine, market filter, statistics
R/alpaca.R            Alpaca Trading API client (httr2)
R/bot_logic.R         turns the signal into orders
run_backtest.R        version 1 backtest
run_backtest_v2.R     version 2: grid on 2010-2018, test on 2019-2026
params.csv            settings chosen by version 2, read by the bot
bot.R                 the daily bot
tests/                strategy tests and bot tests with a fake broker
.github/workflows/    daily bot run and tests
```

## Run it yourself

R 4.1 or later:

```r
install.packages(c("quantmod", "xts", "TTR", "httr2", "jsonlite"))
source("run_backtest.R")       # version 1
source("run_backtest_v2.R")    # version 2
source("tests/test_strategy.R")
source("tests/test_bot_offline.R")
```

For the bot, create a free paper account on Alpaca, copy `.Renviron.example` to
`.Renviron`, add your API keys and restart R. `source("bot.R")` is a dry run that prints
the orders without sending them.

## Disclaimer

Educational project. Not investment advice.
