# Minimal client for the Alpaca Trading API v2, written with httr2.
# Keys are read from environment variables, never from the code:
#   ALPACA_KEY_ID, ALPACA_SECRET_KEY
# The PAPER (simulated) endpoint is the default. The live endpoint is used only
# if ALPACA_LIVE is set to "yes-i-understand".

suppressPackageStartupMessages({ library(httr2); library(jsonlite) })

alpaca_base_url <- function() {
  if (identical(Sys.getenv("ALPACA_LIVE"), "yes-i-understand"))
    "https://api.alpaca.markets" else "https://paper-api.alpaca.markets"
}

alpaca_request <- function(method, path, body = NULL, query = NULL,
                           base = alpaca_base_url()) {
  key <- Sys.getenv("ALPACA_KEY_ID"); secret <- Sys.getenv("ALPACA_SECRET_KEY")
  if (key == "" || secret == "")
    stop("Set ALPACA_KEY_ID and ALPACA_SECRET_KEY (see README, file .Renviron)")
  req <- request(base) |>
    req_url_path_append(path) |>
    req_method(method) |>
    req_headers("APCA-API-KEY-ID" = key, "APCA-API-SECRET-KEY" = secret) |>
    req_retry(max_tries = 3) |>
    req_error(body = function(resp) resp_body_string(resp))
  if (!is.null(query)) req <- req_url_query(req, !!!query)
  if (!is.null(body)) req <- req_body_json(req, body, auto_unbox = TRUE)
  resp <- req_perform(req)
  txt <- resp_body_string(resp)
  if (nchar(txt) == 0) return(NULL)
  fromJSON(txt, simplifyVector = FALSE)
}

alpaca_clock     <- function() alpaca_request("GET", "v2/clock")
alpaca_account   <- function() alpaca_request("GET", "v2/account")
alpaca_positions <- function() alpaca_request("GET", "v2/positions")
alpaca_open_orders <- function() alpaca_request("GET", "v2/orders", query = list(status = "open"))
# Trading days between two dates (list of {date, open, close}).
alpaca_calendar <- function(start, end) alpaca_request("GET", "v2/calendar",
  query = list(start = format(start), end = format(end)))

# Orders of any status submitted since midnight UTC of `day`.
alpaca_orders_since <- function(day) alpaca_request("GET", "v2/orders",
  query = list(status = "all", after = paste0(format(day), "T00:00:00Z"), limit = 100))

# Sell the whole position in one stock.
alpaca_close_position <- function(symbol) {
  alpaca_request("DELETE", paste0("v2/positions/", symbol))
}

# Market buy for a dollar amount (fractional shares).
alpaca_buy_notional <- function(symbol, notional) {
  alpaca_request("POST", "v2/orders", body = list(
    symbol = symbol, notional = sprintf("%.2f", floor(notional * 100) / 100),
    side = "buy", type = "market", time_in_force = "day"))
}

# Daily bars from Alpaca Market Data, adjusted for splits and dividends.
# Same output as download_prices(): list(open = xts, close = xts), Yahoo tickers.
# Tries the full market feed (sip) first; the free plan allows it for past days.
# If that is refused, uses the free IEX feed.
alpaca_daily_bars <- function(symbols, start, end, feed = "sip") {
  rows <- list(); token <- NULL
  repeat {
    q <- list(symbols = paste(to_alpaca(symbols), collapse = ","), timeframe = "1Day",
              start = format(start), end = format(end), adjustment = "all",
              feed = feed, limit = 10000)
    if (!is.null(token)) q$page_token <- token
    res <- tryCatch(
      alpaca_request("GET", "v2/stocks/bars", query = q, base = "https://data.alpaca.markets"),
      error = function(e) e)
    if (inherits(res, "error")) {
      if (feed == "sip") {
        message("SIP data refused, using the IEX feed")
        return(alpaca_daily_bars(symbols, start, end, feed = "iex"))
      }
      stop(res)
    }
    for (s in names(res$bars)) {
      b <- res$bars[[s]]
      rows[[length(rows) + 1]] <- data.frame(
        symbol = from_alpaca(s),
        date   = as.Date(substr(vapply(b, `[[`, "", "t"), 1, 10)),
        open   = vapply(b, function(x) as.numeric(x$o), 0),
        close  = vapply(b, function(x) as.numeric(x$c), 0))
    }
    token <- res$next_page_token
    if (is.null(token) || identical(token, "")) break
  }
  if (length(rows) == 0) stop("Alpaca returned no prices")
  d <- do.call(rbind, rows)
  d <- d[!duplicated(d[, c("symbol", "date")]), ]
  wide <- function(col) {
    l <- lapply(split(d, d$symbol), function(x) xts(x[[col]], x$date))
    m <- do.call(merge, unname(l)); colnames(m) <- names(l); m
  }
  list(open = wide("open"), close = wide("close"))
}
