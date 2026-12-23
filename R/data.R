# Download daily prices from Yahoo Finance (free) and keep them in a local cache.
# `to` is exclusive for Yahoo, so the default asks for one day more than today.
# Opens are adjusted with the same factor as closes, so splits and dividends
# do not create fake returns.

suppressPackageStartupMessages({
  library(quantmod)
  library(xts)
})

download_prices <- function(tickers, from = "2010-01-01", to = Sys.Date() + 1,
                            min_rows = 60, verbose = TRUE) {
  opens <- list(); closes <- list()
  for (s in tickers) {
    x <- tryCatch(
      suppressWarnings(getSymbols(s, src = "yahoo", from = from, to = to,
                                  auto.assign = FALSE)),
      error = function(e) NULL)
    if (is.null(x) || nrow(x) < min_rows) {
      if (verbose) message("Skipping ", s, ": no data or too few rows")
      next
    }
    x <- x[complete.cases(coredata(x))]
    x <- x[!duplicated(index(x))]
    adj <- as.numeric(Ad(x)) / as.numeric(Cl(x))
    opens[[s]]  <- xts(as.numeric(Op(x)) * adj, index(x))
    closes[[s]] <- xts(as.numeric(Ad(x)), index(x))
    if (verbose) message("Downloaded ", s)
    Sys.sleep(0.2)
  }
  if (length(closes) == 0) stop("No prices downloaded. Check the internet connection.")
  join <- function(l) { m <- do.call(merge, unname(l)); colnames(m) <- names(l); m }
  list(open = join(opens), close = join(closes))
}

# Read the cache if it exists, otherwise download and save it.
load_prices <- function(tickers, from = "2010-01-01", cache = "data/prices.rds") {
  if (file.exists(cache)) {
    p <- readRDS(cache)
    missing <- setdiff(tickers, colnames(p$close))
    if (length(missing) == 0) {
      message("Using cached prices in ", cache, " (delete it to refresh)")
      return(p)
    }
    message("Cache is missing ", length(missing), " tickers, downloading again")
  }
  p <- download_prices(tickers, from = from)
  dir.create(dirname(cache), showWarnings = FALSE, recursive = TRUE)
  saveRDS(p, cache)
  p
}
