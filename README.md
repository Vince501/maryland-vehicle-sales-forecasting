# Maryland Vehicle Sales Forecasting

An R time-series coursework project comparing monthly vehicle sales forecasts and examining seasonality and disruption.

## Approach

The analysis explores trends and seasonal patterns, compares naive and seasonal-naive benchmarks with ETS and ARIMA-family models, and evaluates forecasts on a chronological validation period. Residual diagnostics help assess remaining autocorrelation.

## Finding

The seasonal-naive benchmark performed strongly in the recorded validation comparison. Model choice should be revisited as new data arrive, particularly around structural disruptions. The [forecast panels](figW4_10_final_forecast_panels.png) show the final model projections.

## Run locally

Install R and the dependencies.

```r
install.packages(c("forecast", "fable", "tsibble", "feasts", "dplyr",
                   "flextable", "officer", "tseries", "ggplot2"))
```

Run from the repository root.

```sh
Rscript forecasting.R
```

The script creates tables and charts under `outputs/`. The included CSV is the historical course snapshot, so results may differ from the current public dataset.

## Data

Source information is available through [Maryland Open Data](https://opendata.maryland.gov/) and the [Data.gov catalog](https://catalog.data.gov/dataset/mva-vehicle-sales-counts-by-month-for-calendar-year-2002-through-august-2025). This project is an educational analysis.
