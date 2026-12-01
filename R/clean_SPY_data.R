library(dplyr)

data <- arrow::read_parquet("raw_data/SPY_raw_5min.parquet")

# Scheduled early closes in the input period.
short_days <- as.Date(c(
  "2022-11-25", "2023-07-03", "2023-11-24",
  "2024-07-03", "2024-11-29", "2024-12-24",
  "2025-07-03", "2025-11-28", "2025-12-24"
))

# The file stores New York wall-clock times without a timezone. Reading the
# clock in UTC preserves the stored hour regardless of the R session timezone.
bars <- data |>
  mutate(
    date = as.Date(datetime, tz = "UTC"),
    clock = format(datetime, "%H:%M", tz = "UTC"),
    short_day = date %in% short_days
  ) |>
  filter(clock >= "09:30", clock < if_else(short_day, "13:00", "16:00")) |>
  arrange(datetime)

# Unique timestamps on the five-minute grid make the bar count a coverage check.
stopifnot(!anyDuplicated(bars$datetime), all(as.numeric(bars$datetime) %% 300 == 0))

daily <- bars |>
  group_by(date) |>
  mutate(
    # Reset at each open so the first five-minute return excludes the overnight move.
    log_return = log(Close / lag(Close, default = first(Open)))
  ) |>
  summarise(
    n_bars = n(),
    # At five-minute intervals, a 6.5-hour session has 78 bars and an early close has 42.
    complete_session = n_bars == if_else(first(short_day), 42L, 78L),
    open = first(Open),
    high = max(High),
    low = min(Low),
    close = last(Close),
    volume = sum(as.double(Volume)),
    # Squaring counts moves in either direction. The square root gives daily
    # open-to-close volatility in decimal units (0.01 means 1%).
    realized_volatility = sqrt(sum(log_return^2)),
    .groups = "drop"
  ) |>
  # Retain the date and bar count for auditing. A partial session cannot
  # supply a full day's price summary or realized volatility.
  mutate(across(open:realized_volatility, ~ if_else(complete_session, .x, NA_real_)))

dir.create("clean_data", recursive = TRUE, showWarnings = FALSE)
readr::write_csv(daily, "clean_data/SPY_daily.csv")
