# Historical tests for the earlier R/data.R cleaning pipeline, which is absent from this copy.
# The submitted backtest and its checks are in R/run_backtest.R and tests/test_backtest.R.
source("R/data.R")
library(data.table)

# Units, missing nodes, negative rates, exact repeats and conflicting keys.
raw_rates <- data.table(date = "2024-01-02", days = c(10, 30, 30, 40, 40, 50, 0),
                        rate = c(2, 4, 4, 3, 5, NA, 2))
rates <- prepare_rate_curve(raw_rates)
stopifnot(nrow(rates$data) == 2, nrow(rates$rejected) == 5,
          identical(rates$data$rate, c(0.02, 0.04)))
negative <- prepare_rate_curve(data.table(date = "2024-01-02", days = 30, rate = -1))
stopifnot(negative$data$discount_factor > 1)
interp <- interpolate_rate_curve(rates$data, as.Date(c(rep("2024-01-02", 4), "2024-01-03")),
                                 c(10, 20, 5, 40, 20))
stopifnot(abs(interp$risk_free_rate[2] - 0.03) < 1e-12,
          abs(interp$discount_factor[2] - exp(-0.03 * 20 / 365)) < 1e-12,
          identical(interp$rate_status, c("exact", "interpolated", "outside_curve_tenors",
                                          "outside_curve_tenors", "missing_curve_date")),
          all(is.na(interp$risk_free_rate[3:5])))

base <- data.table(
  secid = 108105, date = "2024-01-02", symbol = "SPX test", exdate = "2024-01-22",
  cp_flag = "C", strike_price = 4500000, best_bid = 10, best_offer = 12,
  volume = 0, open_interest = 0, impl_volatility = 0.2, vega = 30,
  optionid = 1, am_settlement = 0, index_flag = 1,
  issuer = "CBOE S&P 500 INDEX", exercise_style = "E"
)
options <- base[rep(1, 12)]
options[, optionid := seq_len(.N)]
options[2, am_settlement := 1]
options[3, impl_volatility := NA_real_]
options[4, vega := -99.99]
options[5, best_offer := 9]
options[6, best_bid := 0]
options[7, exdate := date]
options[8, exercise_style := "A"]
options[9, date := "2024-01-03"]
options[10, exdate := "2024-03-22"]
options[11, optionid := 1] # exact duplicate
options[12, `:=`(optionid = 2, best_offer = 13, am_settlement = 1)] # conflict with row 2
panel <- prepare_option_panel(options, rates$data)
stopifnot(nrow(panel$data) == 3, nrow(panel$rejected) == 9,
          all(panel$data$strike == 4500), all(panel$data$mid_price == 11),
          all(panel$data$vega == 30), all(panel$data$volume == 0),
          sum(is.na(panel$data$risk_free_rate)) == 2,
          all(is.na(panel$data$spot)), all(is.na(panel$data$forward)),
          !any(panel$data$calibration_inputs_complete),
          panel$missingness[column == "impl_volatility", source_missing] == 1,
          panel$missingness[column == "vega", sentinel_missing] == 1,
          panel$rejected[rejection_reason == "conflicting_duplicate_key", .N] == 2)
am <- prepare_option_panel(options[2], rates$data)$data
stopifnot(am$maturity_days == 19, abs(am$maturity_years - 19 / 365) < 1e-12)
empty <- prepare_option_panel(options[3], rates$data)
stopifnot(nrow(empty$data) == 0, nrow(empty$rejected) == 1)
bad_date <- copy(base)
bad_date[, date := "2024-02-30"]
stopifnot(nrow(prepare_option_panel(bad_date, rates$data)$data) == 0)

# Integration: duplicates straddle tiny chunks; reruns cannot leave stale parts.
scratch <- tempfile("data-cleaning-test-")
dir.create(scratch)
on.exit_cleanup <- function() unlink(scratch, recursive = TRUE)
tryCatch({
  zip_csv <- function(x, csv, zip) {
    fwrite(x, file.path(scratch, csv), na = "NA")
    old <- setwd(scratch)
    on.exit(setwd(old))
    utils::zip(zip, files = csv, flags = "-q")
  }
  zip_csv(raw_rates, "rates.csv", "risk_free.csv.zip")
  integration <- rbind(base, base, base, base)
  integration[3:4, `:=`(date = "2024-01-03", optionid = 2)]
  zip_csv(integration, "options.csv", "option_prices.csv.zip")
  first <- run_data_cleaning(scratch, chunk_size = 1)
  stopifnot(first$summary[dataset == "option_prices", clean_rows] == 2,
            first$summary[dataset == "option_prices", rejected_rows] == 2)
  first_parts <- list.files(file.path(first$output_dir, "option_prices"))
  second <- run_data_cleaning(scratch, chunk_size = 100)
  clean <- as.data.table(as.data.frame(arrow::open_dataset(file.path(second$output_dir, "option_prices"))))
  stopifnot(nrow(clean) == 2, !anyDuplicated(clean[, .(secid, date, optionid)]),
            isTRUE(all.equal(as.data.frame(first$summary), as.data.frame(second$summary))),
            length(first_parts) == 2)
}, finally = on.exit_cleanup())
cat("Data-cleaning checks passed.\n")
