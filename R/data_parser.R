# One row per SPY date. GARCH uses close-to-close log returns, while HAR
# uses daily open-to-close realized volatility. Both are expressed as decimals.
read_spy_daily <- function(data_dir = "clean_data", raw_dir = "raw_data") {
  daily <- read.csv(file.path(data_dir, "SPY_daily.csv"))[
    c("date", "close", "realized_volatility")]
  closes <- read.csv(file.path(raw_dir, "SPY_supplemental_closes.csv"))[
    c("date", "close")]
  extra_vol <- read.csv(file.path(raw_dir, "SPY_supplemental_realized_volatility.csv"))

  # The full join brings in 2022-02-28, the prior close for the first return.
  # Use the supplements only where an original observation is missing.
  daily <- merge(daily, closes, by = "date", all = TRUE, suffixes = c("", "_supplement"))
  missing_close <- is.na(daily$close)
  daily$close[missing_close] <- daily$close_supplement[missing_close]
  missing_vol <- is.na(daily$realized_volatility)
  daily$realized_volatility[missing_vol] <-
    extra_vol$realized_volatility[match(daily$date[missing_vol], extra_vol$date)]

  daily$date <- as.Date(daily$date)
  daily$log_return <- c(NA_real_, diff(log(daily$close)))
  daily[c("date", "close", "log_return", "realized_volatility")]
}

# Each row is one SPX quote with its forward price and discount factor.
# Quotes on the same date share the SPY volatility used in the calibration penalty.
read_rh_panel <- function(start_date, end_date, data_dir = "clean_data") {
  fields <- c("date", "ttm", "K", "cp_flag", "price", "vega", "forward_price")
  quotes <- data.table::fread(file.path(data_dir, "options.csv"), select = fields)
  quotes <- quotes[date >= start_date & date <= end_date]
  data.table::setnames(quotes, c("K", "cp_flag", "price", "forward_price"),
                       c("strike", "option_type", "market_price", "forward"))
  quotes[, date := as.Date(date)]
  data.table::setorder(quotes, date)

  daily <- data.table::fread(file.path(data_dir, "SPY_daily.csv"),
                             select = c("date", "complete_session", "realized_volatility"))
  complete <- daily[complete_session == TRUE]
  # Scale daily volatility to annual units to match the fitted spot volatility.
  # A date without complete original bars gets NA and contributes only option prices.
  quotes[, realized_volatility := sqrt(252) *
           complete$realized_volatility[match(date, complete$date)]]

  rates <- data.table::fread(file.path(data_dir, "risk_free.csv"))
  curves <- split(rates[date >= start_date & date <= end_date], by = "date")
  quotes[, maturity_years := ttm / 365]
  quotes[, discount_factor := {
    curve <- curves[[as.character(.BY$date)]]
    # Interpolate along today's curve. Outside its maturity range, use the
    # nearest endpoint. Rates are annual percentages, with maturity in calendar years.
    rate <- stats::approx(curve$days, curve$rate, xout = ttm, rule = 2)$y
    exp(-rate / 100 * maturity_years)
  }, by = date]
  quotes
}
