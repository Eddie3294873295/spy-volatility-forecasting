# Forecasting daily volatility in SPY

Open [the report](Report.html) for the results. It contains the figures and equations and can be read offline. Each forecast is made at one trading close for SPY's next open-to-close realized volatility.

## Results

Across 627 out-of-sample sessions, adding a rough Heston estimate of SPX spot volatility to HAR reduced QLIKE by 9.8% and RMSE by 2.2% relative to plain HAR. See the [model scores](output/model_scores.csv) and [monthly comparisons](output/figures/).

## Forecast design

- The initial history is March 1, 2022 through the close of March 1, 2023. The 627 evaluation targets run from March 2, 2023 through August 29, 2025.
- The training window includes the forecast close and starts one calendar year earlier. Both HAR models require all 22 predictor sessions and the training target to fall inside the window. The first fit uses 230 complete training examples.
- Gaussian GARCH(1,1) fits close-to-close log returns and outputs the square root of next-day conditional variance. HAR predicts log daily volatility from log daily volatility and the logs of the mean volatility over five and 22 sessions.
- HAR + rough Heston adds the logarithm of the annualized SPX spot volatility. Structural parameters are estimated on the first trading day of March, June, September and December. Spot estimates recorded after the first forecast keep their original parameters when used in later HAR fits.

## Running the analysis with your own licensed inputs

Download or clone the project. To read the completed analysis offline, open `Report.html` in a browser. The repository includes the source code, report, figures and aggregate scores. Market datasets, daily forecasts and calibration checkpoints are excluded.

To reproduce the analysis, supply `clean_data/SPY_daily.csv`, `clean_data/options.csv`, `clean_data/risk_free.csv`, `raw_data/SPY_supplemental_closes.csv` and `raw_data/SPY_supplemental_realized_volatility.csv`. The [report source](Report.Rmd) describes the providers and cleaning rules. The [data parser](R/data_parser.R) defines the expected fields.

With R and Pandoc available, run these commands from the project root. The recalibration step regenerates the quarterly fits and rolling forecasts.

```sh
Rscript setup.R
Rscript R/run_backtest.R --recalibrate
Rscript R/evaluate.R
Rscript -e "rmarkdown::render('Report.Rmd')"
```
