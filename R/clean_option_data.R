library(tidyverse)

options_path <- "raw_data/options_data.csv"
index_path <- "raw_data/SPX.csv"
forward_path <- "raw_data/SPX_forward_price.csv"

options.data <- read_csv(options_path)
index.price <- read_csv(index_path)
forward.prices <- read_csv(forward_path) |>
  select(secid, date, exdate = expiration, am_settlement = AMSettlement,
         forward_price = ForwardPrice)

# All strikes and both option types share a forward for the same SPX date, expiry and settlement.
options.data <- left_join(
  options.data, forward.prices,
  by = c("secid", "date", "exdate", "am_settlement"),
  relationship = "many-to-one"
)

options.data <- options.data |>
  # A morning settlement shortens the maturity by one day under this convention.
  mutate(ttm = as.numeric(exdate - date, units = "days") - am_settlement)|>
  filter(between(ttm,7,360)) |>
  # Require both trades on the quote date and contracts outstanding.
  filter((!is.na(volume)) & (!is.na(open_interest))) |>
  filter((volume > 0) & (open_interest > 0)) |>
  # Calibration divides price errors by vega, the price sensitivity to implied volatility.
  filter((!is.na(impl_volatility)) & (!is.na(vega))) |>
  filter((vega > 0) & (impl_volatility > 0)) |> 
  # The vendor records strikes in thousandths of an index point. K and the
  # SPX close must share units to identify out-of-the-money calls and puts.
  mutate(K = strike_price / 1000) |>
  mutate(price = 0.5 * (best_bid + best_offer)) |>
  left_join(index.price, by = "date") |>
  filter((cp_flag == "C" & K > close) | (cp_flag == "P" & K < close))

options.data <- options.data |>
  filter(
    date >= as.Date("2022-03-01"),
    date < as.Date("2025-09-01"),
    best_bid > 0,
    best_offer >= best_bid,
    K > 0,
    close > 0
  ) |>
  # Use the bid-ask midpoint as the observed price and exclude quotes whose
  # spread exceeds 30% of that midpoint.
  mutate(relative_spread = (best_offer - best_bid) / price) |>
  filter(relative_spread <= 0.30)
  
output <- options.data |> 
  select(optionid,date,exdate,ttm, cp_flag, price, K, vega, best_bid, best_offer, impl_volatility,
         forward_price)

write_csv(output, "clean_data/options.csv")


