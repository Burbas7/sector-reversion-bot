# Checks on the strategy functions. Run with: Rscript tests/test_strategy.R
source("R/strategy.R")

set.seed(1)
cl <- c(a = "X", b = "X", c = "X", d = "Y", e = "Y", f = "Y", g = "Z")
r <- setNames(rnorm(7), names(cl))

# 1. Demeaned returns sum to zero inside each cluster (Eq. 310)
rt <- demean_by_cluster(r, cl)
stopifnot(abs(sum(rt[cl == "X"])) < 1e-12, abs(sum(rt[cl == "Y"])) < 1e-12)
# a cluster with fewer than 3 stocks is left out
stopifnot(is.na(rt[["g"]]))

# 2. Dollar-neutral weights: sum 0, gross 1, cheap stocks are bought
w <- dollar_neutral_weights(rt)
stopifnot(abs(sum(w)) < 1e-12, abs(sum(abs(w)) - 1) < 1e-12,
          all(sign(w[!is.na(rt)]) == -sign(rt[!is.na(rt)])))

# 3. Long-only picks the most negative names and keeps held names in the exit rank
x <- c(A = -0.05, B = -0.04, C = -0.03, D = -0.02, E = 0.01)
stopifnot(identical(select_long(x, character(0), n_hold = 2, exit_rank = 3), c("A", "B")))
stopifnot(identical(select_long(x, "C", n_hold = 2, exit_rank = 3), c("C", "A")))
stopifnot(identical(select_long(x, "D", n_hold = 2, exit_rank = 3), c("A", "B")))
stopifnot(length(select_long(c(A = 0.01, B = 0.02))) == 0)   # never buys positive

# 4. No look-ahead: changing future prices does not change today's signal
P <- matrix(exp(cumsum(rnorm(60 * 6, 0, 0.01))), 60, 6,
            dimnames = list(NULL, c("a", "b", "c", "d", "e", "f")))
cl6 <- cl[1:6]
s1 <- demean_by_cluster(lookback_returns(P, 5)[40, ], cl6)
P2 <- P; P2[41:60, ] <- P2[41:60, ] * 3
s2 <- demean_by_cluster(lookback_returns(P2, 5)[40, ], cl6)
stopifnot(identical(s1, s2))

# 5. Market filter: on above the moving average, off below, no look-ahead
source("R/backtest.R")
idx <- c(rep(100, 10), 90, 110)
f <- market_filter(idx, 5)
stopifnot(all(f[1:4]), !f[11], f[12])
stopifnot(identical(market_filter(idx[1:11], 5), f[1:11]))

cat("All strategy tests passed\n")
