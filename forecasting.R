# =============================================================================
# WEEK 1: Project Setup and Exploratory Time Series Analysis
# Project: Maryland Motor Vehicle Sales Forecasting
# Author: Vincent Mutungi
# Date: March 23 - March 29
# =============================================================================
getwd()
# Run from the repository root.
getwd()

## Section 1: Load Packages

# install.packages(c("forecast", "fable", "tsibble", "feasts", "dplyr", "flextable", "officer", "tseries", "ggplot2"))

library(forecast)
library(fable)
library(tsibble)
library(feasts)
library(dplyr)
library(flextable)
library(officer)
library(tseries)
library(ggplot2)

## Output Folder Setup

dir.create("outputs/week1/plots",  recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/week1/tables", recursive = TRUE, showWarnings = FALSE)

plots.dir  <- "outputs/week1/plots/"
tables.dir <- "outputs/week1/tables/"


## Section 2: Import and Inspect Dataset

vehicle.data <- read.csv("MVA_Vehicle_Sales.csv", stringsAsFactors = FALSE)

head(vehicle.data)
str(vehicle.data)
dim(vehicle.data)


## Section 3: Data Cleaning and Preparation

names(vehicle.data) <- c("Year", "Month", "Units.New", "Units.Used",
                         "Sales.New", "Sales.Used")

vehicle.data$Year  <- as.integer(trimws(vehicle.data$Year))
vehicle.data$Month <- trimws(vehicle.data$Month)

month.lookup <- c(JAN=1, FEB=2, MAR=3, APR=4, MAY=5, JUN=6,
                  JUL=7, AUG=8, SEP=9, OCT=10, NOV=11, DEC=12)

vehicle.data$Month.Num   <- month.lookup[toupper(vehicle.data$Month)]
vehicle.data$Total.Units <- vehicle.data$Units.New + vehicle.data$Units.Used
vehicle.data             <- vehicle.data[order(vehicle.data$Year,
                                               vehicle.data$Month.Num), ]
head(vehicle.data)


## Section 4: Missing Value and Anomaly Check

colSums(is.na(vehicle.data))

# Summary Statistics Table
summary.stats <- data.frame(
  Variable = c("Units.New", "Units.Used", "Total.Units"),
  Min      = c(min(vehicle.data$Units.New),
               min(vehicle.data$Units.Used),
               min(vehicle.data$Total.Units)),
  Mean     = round(c(mean(vehicle.data$Units.New),
                     mean(vehicle.data$Units.Used),
                     mean(vehicle.data$Total.Units)), 1),
  Median   = c(median(vehicle.data$Units.New),
               median(vehicle.data$Units.Used),
               median(vehicle.data$Total.Units)),
  Max      = c(max(vehicle.data$Units.New),
               max(vehicle.data$Units.Used),
               max(vehicle.data$Total.Units)),
  SD       = round(c(sd(vehicle.data$Units.New),
                     sd(vehicle.data$Units.Used),
                     sd(vehicle.data$Total.Units)), 1)
)

ft.table1 <- flextable(summary.stats) |>
  set_caption("Table 1: Descriptive Statistics of Monthly Vehicle Unit Sales") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  autofit()
ft.table1
save_as_docx(ft.table1, path = file.path(tables.dir, "table1_descriptive_stats.docx"))

# Check for Zero or Negative Total Units
vehicle.data[vehicle.data$Total.Units <= 0, ]

# Check for Duplicate Year-Month Combinations
vehicle.data[duplicated(vehicle.data[, c("Year", "Month.Num")]), ]


## Section 5: Create Time Series Object

vehicle.ts <- ts(vehicle.data$Total.Units,
                 start = c(vehicle.data$Year[1], vehicle.data$Month.Num[1]),
                 frequency = 12)

vehicle.ts
start(vehicle.ts)
end(vehicle.ts)


## Section 6: Time Series Visualisations

# Annual Totals
annual.totals <- tapply(vehicle.data$Total.Units, vehicle.data$Year, sum)

annual.totals.table <- data.frame(
  Year        = as.integer(names(annual.totals)),
  Total.Units = as.integer(annual.totals)
)

ft.table2 <- flextable(annual.totals.table) |>
  set_caption("Table 2: Annual Total Vehicle Unit Sales (2002-2025)") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  autofit()
ft.table2
save_as_docx(ft.table2, path = file.path(tables.dir, "table2_annual_totals.docx"))

# Monthly Averages and Seasonal Strength
monthly.avg <- tapply(vehicle.data$Total.Units, vehicle.data$Month.Num, mean)
names(monthly.avg) <- c("Jan","Feb","Mar","Apr","May","Jun",
                        "Jul","Aug","Sep","Oct","Nov","Dec")

monthly.avg.table <- data.frame(
  Month           = names(monthly.avg),
  Average.Units   = round(as.numeric(monthly.avg), 0),
  Pct.of.Annual   = round(as.numeric(monthly.avg) / sum(monthly.avg) * 100, 2)
)

ft.table3 <- flextable(monthly.avg.table) |>
  set_caption("Table 3: Average Monthly Vehicle Sales Across All Years") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  autofit()
ft.table3
save_as_docx(ft.table3, path = file.path(tables.dir, "table3_monthly_averages.docx"))

round(max(monthly.avg) / min(monthly.avg), 3)  # seasonal strength index

# Save Plots as PNG

# Helper — Save Base R Plot to PNG and Embed in Flextable
save_plot_ft <- function(plot_expr, filename, caption,
                         width = 8, height = 4.5, res = 150) {
  png(filename, width = width, height = height, units = "in", res = res)
  plot_expr
  dev.off()
  flextable(data.frame(Figure = caption)) |>
    compose(j = "Figure",
            value = as_paragraph(as_image(src = filename,
                                          width = width, height = height))) |>
    set_caption(caption) |>
    border_remove() |>
    autofit()
}

# Figure 1a — Full Time Series, Every 2 Years
save_plot_ft(
  {
    plot(vehicle.ts, xlab = "", ylab = "Total Units Sold",
         main = "Maryland Monthly Vehicle Sales (Jan 2002 - Nov 2025) — Every 2 Years",
         bty = "l", xaxt = "n")
    axis(1, at = seq(2002, 2026, by = 2),
         labels = format(seq(as.Date("2002-01-01"), by = "2 years", length.out = 13), "%b %Y"),
         las = 2, cex.axis = 0.75)
  },
  file.path(plots.dir, "fig1a_monthly_timeseries_every2years.png"), "Figure 1a: Maryland Monthly Vehicle Sales — Every 2 Years"
)

# Figure 1b — Full Time Series, Every 1 Year
save_plot_ft(
  {
    plot(vehicle.ts, xlab = "", ylab = "Total Units Sold",
         main = "Maryland Monthly Vehicle Sales (Jan 2002 - Nov 2025) — Every 1 Year",
         bty = "l", xaxt = "n")
    axis(1, at = seq(2002, 2026, by = 1),
         labels = format(seq(as.Date("2002-01-01"), by = "1 year", length.out = 25), "%b %Y"),
         las = 2, cex.axis = 0.65)
  },
  file.path(plots.dir, "fig1b_monthly_timeseries_every1year.png"), "Figure 1b: Maryland Monthly Vehicle Sales — Every 1 Year"
)

# Figure 1c — Full Time Series, Every 3 Months with Grid
tick.dates  <- seq(as.Date("2002-01-01"), as.Date("2026-01-01"), by = "3 months")
tick.at     <- as.numeric(format(tick.dates, "%Y")) +
  (as.numeric(format(tick.dates, "%m")) - 1) / 12
tick.labels <- format(tick.dates, "%b %Y")
month.dates <- seq(as.Date("2002-01-01"), as.Date("2026-01-01"), by = "1 month")
month.at    <- as.numeric(format(month.dates, "%Y")) +
  (as.numeric(format(month.dates, "%m")) - 1) / 12

save_plot_ft(
  {
    plot(vehicle.ts, xlab = "", ylab = "Total Units Sold",
         main = "Maryland Monthly Vehicle Sales (Jan 2002 - Nov 2025) — Every 3 Months",
         bty = "l", xaxt = "n")
    abline(v = month.at, col = "grey85", lty = 3, lwd = 0.8)
    abline(v = tick.at,  col = "grey60", lty = 2, lwd = 0.9)
    abline(h = pretty(vehicle.data$Total.Units), col = "grey85", lty = 3, lwd = 0.8)
    lines(vehicle.ts)
    axis(1, at = tick.at, labels = tick.labels, las = 2, cex.axis = 0.55)
  },
  file.path(plots.dir, "fig1c_monthly_timeseries_every3months_grid.png"), "Figure 1c: Maryland Monthly Vehicle Sales — Every 3 Months with Grid",
  width = 10, height = 5
)

# Figure 1d — Quarterly Aggregated Series
vehicle.ts.q <- aggregate(vehicle.ts, nfrequency = 4, FUN = sum)
save_plot_ft(
  {
    plot(vehicle.ts.q, xlab = "", ylab = "Total Units Sold",
         main = "Maryland Quarterly Vehicle Sales (2002 - 2025)",
         bty = "l", xaxt = "n")
    axis(1, at = seq(2002, 2026, by = 1),
         labels = format(seq(as.Date("2002-01-01"), by = "1 year", length.out = 25), "%b %Y"),
         las = 2, cex.axis = 0.65)
  },
  file.path(plots.dir, "fig1d_quarterly_timeseries.png"), "Figure 1d: Maryland Quarterly Vehicle Sales (2002-2025)"
)

# Figure 2 — COVID-19 Zoom (2018-2022)
vehicle.ts.zoom <- window(vehicle.ts, start = c(2018, 1), end = c(2022, 12))
save_plot_ft(
  plot(vehicle.ts.zoom, xlab = "Year", ylab = "Total Units Sold",
       main = "Zoom: 2018-2022 (COVID-19 Impact)", bty = "l"),
  file.path(plots.dir, "fig2_covid19_zoom_2018_2022.png"), "Figure 2: Zoom — 2018-2022 COVID-19 Impact"
)

# Figure 3 — New vs Used Vehicle Sales
new.ts  <- ts(vehicle.data$Units.New,  start = c(2002, 1), frequency = 12)
used.ts <- ts(vehicle.data$Units.Used, start = c(2002, 1), frequency = 12)
save_plot_ft(
  {
    plot(new.ts, xlab = "Year", ylab = "Units Sold", ylim = c(0, 120000),
         main = "New vs Used Vehicle Sales", col = "steelblue", bty = "l")
    lines(used.ts, col = "darkorange", lty = 2)
    legend("topright", legend = c("New", "Used"),
           col = c("steelblue", "darkorange"), lty = c(1, 2), bty = "n")
  },
  file.path(plots.dir, "fig3_new_vs_used_vehicle_sales.png"), "Figure 3: New vs Used Monthly Vehicle Sales"
)

# Figure 3b — Trend Lines (Exponential and LOESS)
time.index   <- as.numeric(time(vehicle.ts))
log.fit      <- lm(log(vehicle.data$Total.Units) ~ time.index)
exp.fitted   <- ts(exp(fitted(log.fit)), start = start(vehicle.ts), frequency = 12)
loess.fit    <- loess(vehicle.data$Total.Units ~ time.index, span = 0.25)
loess.fitted <- ts(predict(loess.fit), start = start(vehicle.ts), frequency = 12)
save_plot_ft(
  {
    plot(vehicle.ts, xlab = "Year", ylab = "Total Units Sold",
         main = "Maryland Monthly Vehicle Sales with Trend Lines",
         col = "grey60", bty = "l")
    lines(exp.fitted,   col = "firebrick", lwd = 2, lty = 2)
    lines(loess.fitted, col = "steelblue", lwd = 2, lty = 1)
    legend("topright",
           legend = c("Actual Monthly Sales", "Global Exponential Trend", "Local LOESS Trend"),
           col    = c("grey60", "firebrick", "steelblue"),
           lty    = c(1, 2, 1), lwd = c(1, 2, 2), bty = "n")
  },
  file.path(plots.dir, "fig3b_trend_lines_exponential_loess.png"), "Figure 3b: Monthly Vehicle Sales with Exponential and LOESS Trend Lines"
)

# Figure 4 — Seasonal Plot by Year
year.labels <- as.character(2002:2025)
save_plot_ft(
  {
    seasonplot(vehicle.ts, year.labels = FALSE, col = rainbow(24),
               main = "Seasonal Plot: Monthly Vehicle Sales",
               ylab = "Total Units Sold")
    legend("topright", legend = year.labels,
           col = rainbow(24), lty = 1, lwd = 1.5,
           ncol = 4, cex = 0.6, bty = "n")
  },
  file.path(plots.dir, "fig4_seasonal_plot_by_year.png"), "Figure 4: Seasonal Plot — Monthly Vehicle Sales by Year"
)

# Figure 5 — Monthly Boxplots
save_plot_ft(
  boxplot(vehicle.ts ~ cycle(vehicle.ts),
          names = c("Jan","Feb","Mar","Apr","May","Jun",
                    "Jul","Aug","Sep","Oct","Nov","Dec"),
          xlab = "Month", ylab = "Total Units Sold",
          main = "Distribution of Monthly Sales by Month", bty = "l"),
  file.path(plots.dir, "fig5_monthly_boxplots_seasonality.png"), "Figure 5: Distribution of Monthly Vehicle Sales by Month"
)

# Figure 6 — Annual Totals Barplot
save_plot_ft(
  barplot(annual.totals, xlab = "Year", ylab = "Total Units Sold",
          main = "Annual Total Vehicle Sales in Maryland",
          col = "steelblue", border = NA),
  file.path(plots.dir, "fig6_annual_total_sales_barplot.png"), "Figure 6: Annual Total Vehicle Sales in Maryland"
)


## Section 7: STL Decomposition

vehicle.stl <- stl(vehicle.ts, s.window = "periodic")

save_plot_ft(
  plot(vehicle.stl, main = "STL Decomposition: Maryland Monthly Vehicle Sales"),
  file.path(plots.dir, "fig7_stl_decomposition.png"), "Figure 7: STL Decomposition of Maryland Monthly Vehicle Sales",
  height = 6
)

# Extract STL Components
stl.trend     <- vehicle.stl$time.series[, "trend"]
stl.seasonal  <- vehicle.stl$time.series[, "seasonal"]
stl.remainder <- vehicle.stl$time.series[, "remainder"]

range(stl.trend)
range(stl.seasonal)

var.trend     <- var(stl.trend)
var.seasonal  <- var(stl.seasonal)
var.remainder <- var(stl.remainder)
var.total     <- var.trend + var.seasonal + var.remainder

variance.table <- data.frame(
  Component  = c("Trend", "Seasonal", "Remainder"),
  Variance   = round(c(var.trend, var.seasonal, var.remainder), 4),
  Proportion = round(c(var.trend, var.seasonal, var.remainder) / var.total, 4)
)

ft.table4 <- flextable(variance.table) |>
  set_caption("Table 4: STL Variance Decomposition") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(j = "Proportion",
     bg = scales::col_numeric("Blues", domain = c(0, 1))(variance.table$Proportion)) |>
  autofit()
ft.table4
save_as_docx(ft.table4, path = file.path(tables.dir, "table4_stl_variance.docx"))


## Section 8: ACF and PACF Plots

acf.obj  <- Acf(vehicle.ts,  lag.max = 48, plot = FALSE)
pacf.obj <- Pacf(vehicle.ts, lag.max = 48, plot = FALSE)

ci.threshold <- qnorm(0.975) / sqrt(length(vehicle.ts))
round(ci.threshold, 4)

acf.values <- round(acf.obj$acf[2:49], 4)
names(acf.values) <- paste0("lag", 1:48)

pacf.values <- round(pacf.obj$acf[1:48], 4)
names(pacf.values) <- paste0("lag", 1:48)

acf.significant  <- which(abs(acf.values)  > ci.threshold)
pacf.significant <- which(abs(pacf.values) > ci.threshold)

# Full ACF and PACF Values Table
acf.pacf.table <- data.frame(
  Lag       = 1:48,
  ACF       = as.numeric(acf.values),
  PACF      = as.numeric(pacf.values),
  ACF.Sig   = abs(as.numeric(acf.values))  > ci.threshold,
  PACF.Sig  = abs(as.numeric(pacf.values)) > ci.threshold
)

ft.table5 <- flextable(acf.pacf.table) |>
  set_caption("Table 5: ACF and PACF Values at All Lags (1-48)") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ ACF.Sig  == TRUE, j = "ACF",  bg = "#D6EAF8") |>
  bg(i = ~ PACF.Sig == TRUE, j = "PACF", bg = "#D6EAF8") |>
  autofit()
ft.table5
save_as_docx(ft.table5, path = file.path(tables.dir, "table5_acf_pacf_all_lags.docx"))

# seasonal lags summary table
seasonal.lags  <- c(12, 24, 36, 48)
seasonal.table <- data.frame(
  Lag         = seasonal.lags,
  ACF         = round(acf.values[seasonal.lags], 4),
  PACF        = round(c(pacf.values[seasonal.lags[1:3]], NA), 4),
  ACF.Signif  = abs(acf.values[seasonal.lags]) > ci.threshold,
  PACF.Signif = abs(c(pacf.values[seasonal.lags[1:3]], NA)) > ci.threshold
)

ft.table6 <- flextable(seasonal.table) |>
  set_caption("Table 6: ACF and PACF at Key Seasonal Lags (12, 24, 36, 48)") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ ACF.Signif  == TRUE, j = "ACF",  bg = "#D6EAF8") |>
  bg(i = ~ PACF.Signif == TRUE, j = "PACF", bg = "#D6EAF8") |>
  autofit()
ft.table6
save_as_docx(ft.table6, path = file.path(tables.dir, "table6_seasonal_lags.docx"))

# ACF and PACF Plots
save_plot_ft(
  {
    par(mfrow = c(2, 1), mar = c(6, 4, 3, 2))
    Acf(vehicle.ts, lag.max = 48, xaxt = "n",
        main = "ACF: Maryland Total Monthly Vehicle Sales")
    axis(1, at = 1:48, labels = 1:48, cex.axis = 0.55, las = 2, gap.axis = 0)
    Pacf(vehicle.ts, lag.max = 48, xaxt = "n",
         main = "PACF: Maryland Total Monthly Vehicle Sales")
    axis(1, at = 1:48, labels = 1:48, cex.axis = 0.55, las = 2, gap.axis = 0)
    par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)
  },
  file.path(plots.dir, "fig8_acf_pacf_48lags.png"), "Figure 8: ACF and PACF — Maryland Total Monthly Vehicle Sales",
  width = 10, height = 7
)



# =============================================================================
# WEEK 2: Stationarity Testing and Data Preparation
# Date: March 30 - April 5
# =============================================================================
## Output Folder Setup -- Week 2 subfolders

dir.create("outputs/week2/plots",  recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/week2/tables", recursive = TRUE, showWarnings = FALSE)

plots.dir  <- "outputs/week2/plots/"
tables.dir <- "outputs/week2/tables/"

## Section 9: ADF Test — Original Series

# ADF Test — Two Specifications
adf.none  <- adf.test(vehicle.ts, alternative = "stationary", k = 0)
adf.drift <- adf.test(vehicle.ts, alternative = "stationary")

adf.none
adf.drift

adf.table.original <- data.frame(
  Series     = c("Original", "Original"),
  Spec       = c("No trend", "With drift"),
  ADF.Stat   = round(c(adf.none$statistic,  adf.drift$statistic),  4),
  Lag.Used   = c(adf.none$parameter,  adf.drift$parameter),
  p.value    = round(c(adf.none$p.value,  adf.drift$p.value),  4),
  Conclusion = ifelse(c(adf.none$p.value, adf.drift$p.value) < 0.05,
                      "Reject H0 — Stationary",
                      "Fail to Reject H0 — Non-Stationary")
)

ft.table7 <- flextable(adf.table.original) |>
  set_caption("Table 7: ADF Test Results — Original Series") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ p.value >= 0.05, bg = "#FADBD8") |>
  bg(i = ~ p.value <  0.05, bg = "#D5F5E3") |>
  autofit()
ft.table7
save_as_docx(ft.table7,
             path = file.path(tables.dir, "table7_adf_original_series.docx"))


## Section 10: Variance Check and Transformations

# Box-Cox Lambda
lambda <- BoxCox.lambda(vehicle.ts)
round(lambda, 4)

vehicle.ts.bc <- BoxCox(vehicle.ts, lambda)

save_plot_ft(
  {
    par(mfrow = c(3, 1), mar = c(4, 4, 3, 2))
    plot(vehicle.ts,    xlab = "Year", ylab = "Total Units Sold",
         main = "Original Series", bty = "l")
    plot(log(vehicle.ts), xlab = "Year", ylab = "log(Total Units Sold)",
         main = "Log-Transformed Series", bty = "l")
    plot(vehicle.ts.bc, xlab = "Year",
         ylab = paste0("BoxCox (lambda = ", round(lambda, 3), ")"),
         main = "Box-Cox Transformed Series", bty = "l")
    par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)
  },
  file.path(plots.dir, "fig9_original_log_boxcox_series.png"),
  "Figure 9: Original, Log-Transformed, and Box-Cox Transformed Series",
  width = 8, height = 9
)


## Section 11: First Differencing (d=1)

vehicle.ts.d1 <- diff(vehicle.ts, differences = 1)

save_plot_ft(
  {
    par(mfrow = c(2, 1), mar = c(4, 4, 3, 2))
    plot(vehicle.ts,    xlab = "Year", ylab = "Total Units Sold",
         main = "Original Series", bty = "l")
    plot(vehicle.ts.d1, xlab = "Year", ylab = "First Difference",
         main = "First Differenced Series (d=1)", bty = "l")
    abline(h = 0, col = "grey60", lty = 2)
    par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)
  },
  file.path(plots.dir, "fig10_first_differenced_series.png"),
  "Figure 10: Original vs First Differenced Series (d=1)",
  height = 7
)

adf.d1 <- adf.test(vehicle.ts.d1, alternative = "stationary")
adf.d1


## Section 12: Seasonal Differencing (D=1)

vehicle.ts.sd <- diff(vehicle.ts, lag = 12, differences = 1)

save_plot_ft(
  {
    par(mfrow = c(2, 1), mar = c(4, 4, 3, 2))
    plot(vehicle.ts,    xlab = "Year", ylab = "Total Units Sold",
         main = "Original Series", bty = "l")
    plot(vehicle.ts.sd, xlab = "Year", ylab = "Seasonal Difference (lag=12)",
         main = "Seasonally Differenced Series (D=1)", bty = "l")
    abline(h = 0, col = "grey60", lty = 2)
    par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)
  },
  file.path(plots.dir, "fig11_seasonal_differenced_series.png"),
  "Figure 11: Original vs Seasonally Differenced Series (D=1, lag=12)",
  height = 7
)

adf.sd <- adf.test(vehicle.ts.sd, alternative = "stationary")
adf.sd


## Section 13: Combined Differencing (d=1, D=1)

vehicle.ts.d1.sd <- diff(diff(vehicle.ts, lag = 12), differences = 1)

save_plot_ft(
  {
    par(mfrow = c(2, 1), mar = c(4, 4, 3, 2))
    plot(vehicle.ts,       xlab = "Year", ylab = "Total Units Sold",
         main = "Original Series", bty = "l")
    plot(vehicle.ts.d1.sd, xlab = "Year", ylab = "Combined Difference",
         main = "First + Seasonally Differenced Series (d=1, D=1)", bty = "l")
    abline(h = 0, col = "grey60", lty = 2)
    par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)
  },
  file.path(plots.dir, "fig12_combined_differenced_series.png"),
  "Figure 12: Combined First and Seasonal Differenced Series (d=1, D=1)",
  height = 7
)

adf.d1.sd <- adf.test(vehicle.ts.d1.sd, alternative = "stationary")
adf.d1.sd


## Section 14: Stationarity Comparison Across All Series

adf.comparison <- data.frame(
  Series     = c("Original",
                 "First Differenced (d=1)",
                 "Seasonally Differenced (D=1)",
                 "First + Seasonal Differenced (d=1, D=1)"),
  ADF.Stat   = round(c(adf.drift$statistic,
                       adf.d1$statistic,
                       adf.sd$statistic,
                       adf.d1.sd$statistic), 4),
  p.value    = round(c(adf.drift$p.value,
                       adf.d1$p.value,
                       adf.sd$p.value,
                       adf.d1.sd$p.value), 4),
  Stationary = ifelse(c(adf.drift$p.value,
                        adf.d1$p.value,
                        adf.sd$p.value,
                        adf.d1.sd$p.value) < 0.05, "Yes", "No")
)

ft.table8 <- flextable(adf.comparison) |>
  set_caption("Table 8: ADF Test Comparison — All Series Versions") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ Stationary == "No",  bg = "#FADBD8") |>
  bg(i = ~ Stationary == "Yes", bg = "#D5F5E3") |>
  autofit()
ft.table8
save_as_docx(ft.table8,
             path = file.path(tables.dir, "table8_adf_comparison_all_series.docx"))


## Section 15: ACF and PACF of the Stationary Series

vehicle.ts.final <- vehicle.ts.d1.sd

save_plot_ft(
  {
    par(mfrow = c(2, 1), mar = c(6, 4, 3, 2))
    Acf(vehicle.ts.final, lag.max = 48, xaxt = "n",
        main = "ACF: First + Seasonally Differenced Series (d=1, D=1)")
    axis(1, at = 1:48, labels = 1:48, cex.axis = 0.55, las = 2, gap.axis = 0)
    Pacf(vehicle.ts.final, lag.max = 48, xaxt = "n",
         main = "PACF: First + Seasonally Differenced Series (d=1, D=1)")
    axis(1, at = 1:48, labels = 1:48, cex.axis = 0.55, las = 2, gap.axis = 0)
    par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)
  },
  file.path(plots.dir, "fig13_acf_pacf_stationary_series.png"),
  "Figure 13: ACF and PACF of Stationary Series (d=1, D=1)",
  width = 10, height = 7
)

# Extract and Tabulate ACF and PACF of Stationary Series
acf.stat  <- Acf(vehicle.ts.final,  lag.max = 48, plot = FALSE)
pacf.stat <- Pacf(vehicle.ts.final, lag.max = 48, plot = FALSE)

ci.threshold.stat <- qnorm(0.975) / sqrt(length(vehicle.ts.final))

acf.stat.values  <- round(acf.stat$acf[2:49],  4)
pacf.stat.values <- round(pacf.stat$acf[1:48], 4)
names(acf.stat.values)  <- paste0("lag", 1:48)
names(pacf.stat.values) <- paste0("lag", 1:48)

which(abs(acf.stat.values)  > ci.threshold.stat)   # significant ACF lags
which(abs(pacf.stat.values) > ci.threshold.stat)   # significant PACF lags

acf.pacf.stat.table <- data.frame(
  Lag      = 1:48,
  ACF      = as.numeric(acf.stat.values),
  PACF     = as.numeric(pacf.stat.values),
  ACF.Sig  = abs(as.numeric(acf.stat.values))  > ci.threshold.stat,
  PACF.Sig = abs(as.numeric(pacf.stat.values)) > ci.threshold.stat
)

ft.table9 <- flextable(acf.pacf.stat.table) |>
  set_caption("Table 9: ACF and PACF of Stationary Series at All Lags (1-48)") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ ACF.Sig  == TRUE, j = "ACF",  bg = "#D6EAF8") |>
  bg(i = ~ PACF.Sig == TRUE, j = "PACF", bg = "#D6EAF8") |>
  autofit()
ft.table9
save_as_docx(ft.table9,
             path = file.path(tables.dir, "table9_acf_pacf_stationary_series.docx"))


## Section 16: Preprocessing Decisions Log

decisions.table <- data.frame(
  Step        = c("1. Stationarity test — original",
                  "2. Variance transformation",
                  "3. Regular differencing",
                  "4. Seasonal differencing",
                  "5. Combined differencing",
                  "6. Final series confirmed"),
  Decision    = c("ADF fails to reject H0 — series non-stationary",
                  paste0("Box-Cox lambda = ", round(lambda, 4),
                         "; assess whether transformation stabilises variance"),
                  "First difference (d=1) applied — trend removed",
                  "Seasonal difference (D=1, lag=12) applied — seasonality removed",
                  "d=1 and D=1 applied together — both components removed",
                  "ADF rejects H0 on combined series — confirmed stationary"),
  Implication = c("Differencing required before modelling",
                  "Stabilises variance if non-constant across the series",
                  "Eliminates the linear trend visible in STL decomposition",
                  "Eliminates the annual seasonal cycle confirmed by ACF",
                  "Stationary series ready for ARIMA/SARIMA order identification",
                  "Carry vehicle.ts.final into Week 3 model fitting")
)

ft.table10 <- flextable(decisions.table) |>
  set_caption("Table 10: Preprocessing Decisions Log") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ Step == "6. Final series confirmed", bg = "#D5F5E3") |>
  autofit()
ft.table10
save_as_docx(ft.table10,
             path = file.path(tables.dir, "table10_preprocessing_decisions.docx"))



# =============================================================================
# WEEK 3 — PART 1: Models Without Intervention Variables
# Date: April 6 - April 12
# Models: Naive | Seasonal Naive | ETS | ARIMA | SARIMA | TSLM | STL+ETS
# Evaluation: Training | Validation | Combined
# =============================================================================

# Output Folders — Week 3 Part 1

dir.create("outputs/week3/part1/plots",  recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/week3/part1/tables", recursive = TRUE, showWarnings = FALSE)

plots.dir  <- "outputs/week3/part1/plots/"
tables.dir <- "outputs/week3/part1/tables/"

pw <- 12; ph <- 5; phd <- 6.5; pht <- 8; res <- 120


# Data Setup

h     <- 24                                 # validation window: last 24 months
n     <- length(vehicle.ts)
train <- window(vehicle.ts, end   = c(2002, n - h))
valid <- window(vehicle.ts, start = c(2002, n - h + 1))
full  <- vehicle.ts                         # train + validation combined

length(train); length(valid)
start(train); end(train)
start(valid); end(valid)


# Helper — Save Forecast Plot to PNG

save_fc_plot <- function(fc, actual, title, filename,
                         width = pw, height = ph) {
  png(file.path(plots.dir, filename), width = width, height = height,
      units = "in", res = res)
  plot(fc, xlab = "Year", ylab = "Total Units Sold",
       main = title, bty = "l", lwd = 1.2)
  lines(actual, col = "firebrick", lwd = 2)
  legend("topright", legend = c("Forecast", "95% CI", "Actual"),
         col = c("steelblue", "lightblue", "firebrick"),
         lty = c(1, NA, 1), lwd = c(1.2, NA, 2),
         pch = c(NA, 15, NA), pt.cex = 2, bty = "n", cex = 1.0)
  dev.off()
}


# Helper — Extract Accuracy Row

get_acc <- function(acc, set = "Test set") {
  round(acc[set, c("ME", "RMSE", "MAE", "MAPE", "MASE")], 3)
}


# Helper — Save Flextable

save_ft <- function(ft, filename) {
  save_as_docx(ft, path = file.path(tables.dir, filename))
  ft
}

make_ft <- function(df, caption, footer = NULL) {
  ft <- flextable(df) |>
    set_caption(caption) |>
    bold(part = "header") |>
    bg(part = "header", bg = "#2C3E50") |>
    color(part = "header", color = "white") |>
    autofit()
  if (!is.null(footer)) ft <- ft |> add_footer_lines(footer)
  ft
}


# Train-Test Split Plot

png(file.path(plots.dir, "fig01_train_valid_split.png"),
    width = pw, height = ph, units = "in", res = res)
plot(vehicle.ts, xlab = "Year", ylab = "Total Units Sold",
     main = paste0("Train (n=", length(train), ") | Validation (n=", h,
                   ", Dec 2023 – Nov 2025)"),
     bty = "l", col = "steelblue", lwd = 1.2)
lines(valid, col = "firebrick", lwd = 2)
abline(v = time(valid)[1], col = "grey40", lty = 2, lwd = 1.5)
legend("topright", legend = c("Training", "Validation", "Split"),
       col = c("steelblue", "firebrick", "grey40"),
       lty = c(1, 1, 2), lwd = c(1.2, 2, 1.5), bty = "n")
dev.off()


# ================================================================
# MODEL 1: NAIVE
# ================================================================

# Fit on Training Set
fc_naive  <- naive(train, h = h, level = 95)

# Accuracy on Validation Set
acc_naive_valid <- accuracy(fc_naive, valid)
get_acc(acc_naive_valid)

# Refit on Full Series
fc_naive_full <- naive(full, h = h, level = 95)

# Plots
save_fc_plot(fc_naive,      valid, "Naive — Validation Forecast",    "fig02_naive_valid.png")
save_fc_plot(fc_naive_full, NULL,  "Naive — Full Series 24M Forecast","fig02b_naive_full.png")

# Accuracy Summary Table
naive_acc <- data.frame(
  Set      = c("Training", "Validation"),
  ME       = round(c(acc_naive_valid["Training set","ME"],   acc_naive_valid["Test set","ME"]),   2),
  RMSE     = round(c(acc_naive_valid["Training set","RMSE"], acc_naive_valid["Test set","RMSE"]), 2),
  MAE      = round(c(acc_naive_valid["Training set","MAE"],  acc_naive_valid["Test set","MAE"]),  2),
  MAPE     = round(c(acc_naive_valid["Training set","MAPE"], acc_naive_valid["Test set","MAPE"]), 2),
  MASE     = round(c(acc_naive_valid["Training set","MASE"], acc_naive_valid["Test set","MASE"]), 2)
)
save_ft(make_ft(naive_acc, "Table 1: Naive — Accuracy Summary"),
        "table01_naive_accuracy.docx")


# ================================================================
# MODEL 2: SEASONAL NAIVE
# ================================================================

# Fit on Training Set
fc_snaive  <- snaive(train, h = h, level = 95)

# Accuracy on Validation Set
acc_snaive_valid <- accuracy(fc_snaive, valid)
get_acc(acc_snaive_valid)

# Refit on Full Series
fc_snaive_full <- snaive(full, h = h, level = 95)

# Plots
save_fc_plot(fc_snaive,      valid, "Seasonal Naive — Validation Forecast",    "fig03_snaive_valid.png")
save_fc_plot(fc_snaive_full, NULL,  "Seasonal Naive — Full Series 24M Forecast","fig03b_snaive_full.png")

# Accuracy Summary Table
snaive_acc <- data.frame(
  Set  = c("Training", "Validation"),
  ME   = round(c(acc_snaive_valid["Training set","ME"],   acc_snaive_valid["Test set","ME"]),   2),
  RMSE = round(c(acc_snaive_valid["Training set","RMSE"], acc_snaive_valid["Test set","RMSE"]), 2),
  MAE  = round(c(acc_snaive_valid["Training set","MAE"],  acc_snaive_valid["Test set","MAE"]),  2),
  MAPE = round(c(acc_snaive_valid["Training set","MAPE"], acc_snaive_valid["Test set","MAPE"]), 2),
  MASE = round(c(acc_snaive_valid["Training set","MASE"], acc_snaive_valid["Test set","MASE"]), 2)
)
save_ft(make_ft(snaive_acc, "Table 2: Seasonal Naive — Accuracy Summary"),
        "table02_snaive_accuracy.docx")


# ================================================================
# MODEL 3: ETS
# ================================================================

# Fit on Training Set
fit_ets   <- ets(train)
fc_ets    <- forecast(fit_ets, h = h, level = 95)
summary(fit_ets)

# Accuracy on Validation Set
acc_ets_valid <- accuracy(fc_ets, valid)
get_acc(acc_ets_valid)

# Refit on Full Series
ets_code      <- gsub("ETS\\(|\\)|,", "", fit_ets$method)
fit_ets_full  <- ets(full, model = ets_code)
fc_ets_full   <- forecast(fit_ets_full, h = h, level = 95)
summary(fit_ets_full)

# Plots
save_fc_plot(fc_ets,      valid, paste0("ETS(", fit_ets$method, ") — Validation Forecast"),    "fig04_ets_valid.png")
save_fc_plot(fc_ets_full, NULL,  paste0("ETS(", fit_ets$method, ") — Full Series 24M Forecast"),"fig04b_ets_full.png")

png(file.path(plots.dir, "fig04c_ets_residuals.png"),
    width = pw, height = phd, units = "in", res = res)
checkresiduals(fit_ets)
dev.off()

# Parameter Table
ets_params <- data.frame(
  Parameter = names(fit_ets$par),
  Training  = round(as.numeric(fit_ets$par), 6),
  Full      = round(as.numeric(fit_ets_full$par), 6)
)
save_ft(make_ft(ets_params,
                paste0("Table 3a: ETS(", fit_ets$method, ") Parameters — Training vs Full"),
                paste0("Training AIC = ", round(fit_ets$aic, 2), " | Full AIC = ", round(fit_ets_full$aic, 2))),
        "table03a_ets_parameters.docx")

# Accuracy Summary Table
ets_acc <- data.frame(
  Set  = c("Training", "Validation"),
  ME   = round(c(acc_ets_valid["Training set","ME"],   acc_ets_valid["Test set","ME"]),   2),
  RMSE = round(c(acc_ets_valid["Training set","RMSE"], acc_ets_valid["Test set","RMSE"]), 2),
  MAE  = round(c(acc_ets_valid["Training set","MAE"],  acc_ets_valid["Test set","MAE"]),  2),
  MAPE = round(c(acc_ets_valid["Training set","MAPE"], acc_ets_valid["Test set","MAPE"]), 2),
  MASE = round(c(acc_ets_valid["Training set","MASE"], acc_ets_valid["Test set","MASE"]), 2)
)
save_ft(make_ft(ets_acc, "Table 3b: ETS — Accuracy Summary"),
        "table03b_ets_accuracy.docx")


# ================================================================
# MODEL 4: ARIMA (non-seasonal)
# ================================================================

# Fit on Training Set
fit_arima  <- auto.arima(train, seasonal = FALSE,
                         stepwise = FALSE, approximation = FALSE)
fc_arima   <- forecast(fit_arima, h = h, level = 95)
summary(fit_arima)

# Accuracy on Validation Set
acc_arima_valid <- accuracy(fc_arima, valid)
get_acc(acc_arima_valid)

# Refit on Full Series
fit_arima_full <- Arima(full, order = arimaorder(fit_arima)[1:3])
fc_arima_full  <- forecast(fit_arima_full, h = h, level = 95)
summary(fit_arima_full)

# Plots
save_fc_plot(fc_arima,      valid, paste0(fit_arima, " — Validation Forecast"),    "fig05_arima_valid.png")
save_fc_plot(fc_arima_full, NULL,  paste0(fit_arima, " — Full Series 24M Forecast"),"fig05b_arima_full.png")

png(file.path(plots.dir, "fig05c_arima_residuals.png"),
    width = pw, height = phd, units = "in", res = res)
checkresiduals(fit_arima)
dev.off()

# Coefficient Tables
arima_se   <- sqrt(diag(fit_arima$var.coef))
arima_coef <- data.frame(
  Term      = names(fit_arima$coef),
  Estimate  = round(fit_arima$coef, 6),
  Std.Error = round(arima_se,       6),
  z.value   = round(fit_arima$coef / arima_se, 4)
)
save_ft(make_ft(arima_coef,
                paste0("Table 4a: ARIMA Coefficients — ", fit_arima,
                       " (Training) — AIC = ", round(fit_arima$aic, 2))),
        "table04a_arima_coefficients.docx")

arima_full_se   <- sqrt(diag(fit_arima_full$var.coef))
arima_full_coef <- data.frame(
  Term      = names(fit_arima_full$coef),
  Estimate  = round(fit_arima_full$coef, 6),
  Std.Error = round(arima_full_se,       6),
  z.value   = round(fit_arima_full$coef / arima_full_se, 4)
)
save_ft(make_ft(arima_full_coef,
                paste0("Table 4b: ARIMA Coefficients — ", fit_arima_full,
                       " (Full Series) — AIC = ", round(fit_arima_full$aic, 2))),
        "table04b_arima_full_coefficients.docx")

arima_acc <- data.frame(
  Set  = c("Training", "Validation"),
  ME   = round(c(acc_arima_valid["Training set","ME"],   acc_arima_valid["Test set","ME"]),   2),
  RMSE = round(c(acc_arima_valid["Training set","RMSE"], acc_arima_valid["Test set","RMSE"]), 2),
  MAE  = round(c(acc_arima_valid["Training set","MAE"],  acc_arima_valid["Test set","MAE"]),  2),
  MAPE = round(c(acc_arima_valid["Training set","MAPE"], acc_arima_valid["Test set","MAPE"]), 2),
  MASE = round(c(acc_arima_valid["Training set","MASE"], acc_arima_valid["Test set","MASE"]), 2)
)
save_ft(make_ft(arima_acc, "Table 4c: ARIMA — Accuracy Summary"),
        "table04c_arima_accuracy.docx")


# ================================================================
# MODEL 5: SARIMA (seasonal)
# ================================================================

# Fit on Training Set
fit_sarima  <- auto.arima(train, seasonal = TRUE,
                          stepwise = FALSE, approximation = FALSE)
fc_sarima   <- forecast(fit_sarima, h = h, level = 95)
summary(fit_sarima)

# Accuracy on Validation Set
acc_sarima_valid <- accuracy(fc_sarima, valid)
get_acc(acc_sarima_valid)

# Refit on Full Series
fit_sarima_full <- Arima(full,
                         order    = arimaorder(fit_sarima)[1:3],
                         seasonal = list(order  = arimaorder(fit_sarima)[4:6],
                                         period = 12))
fc_sarima_full  <- forecast(fit_sarima_full, h = h, level = 95)
summary(fit_sarima_full)

# Plots
save_fc_plot(fc_sarima,      valid, paste0(fit_sarima, " — Validation Forecast"),    "fig06_sarima_valid.png")
save_fc_plot(fc_sarima_full, NULL,  paste0(fit_sarima, " — Full Series 24M Forecast"),"fig06b_sarima_full.png")

png(file.path(plots.dir, "fig06c_sarima_residuals.png"),
    width = pw, height = phd, units = "in", res = res)
checkresiduals(fit_sarima)
dev.off()

# Coefficient Tables
sarima_se   <- sqrt(diag(fit_sarima$var.coef))
sarima_coef <- data.frame(
  Term      = names(fit_sarima$coef),
  Estimate  = round(fit_sarima$coef, 6),
  Std.Error = round(sarima_se,       6),
  z.value   = round(fit_sarima$coef / sarima_se, 4)
)
save_ft(make_ft(sarima_coef,
                paste0("Table 5a: SARIMA Coefficients — ", fit_sarima,
                       " (Training) — AIC = ", round(fit_sarima$aic, 2))),
        "table05a_sarima_coefficients.docx")

sarima_full_se   <- sqrt(diag(fit_sarima_full$var.coef))
sarima_full_coef <- data.frame(
  Term      = names(fit_sarima_full$coef),
  Estimate  = round(fit_sarima_full$coef, 6),
  Std.Error = round(sarima_full_se,       6),
  z.value   = round(fit_sarima_full$coef / sarima_full_se, 4)
)
save_ft(make_ft(sarima_full_coef,
                paste0("Table 5b: SARIMA Coefficients — ", fit_sarima_full,
                       " (Full Series) — AIC = ", round(fit_sarima_full$aic, 2))),
        "table05b_sarima_full_coefficients.docx")

sarima_acc <- data.frame(
  Set  = c("Training", "Validation"),
  ME   = round(c(acc_sarima_valid["Training set","ME"],   acc_sarima_valid["Test set","ME"]),   2),
  RMSE = round(c(acc_sarima_valid["Training set","RMSE"], acc_sarima_valid["Test set","RMSE"]), 2),
  MAE  = round(c(acc_sarima_valid["Training set","MAE"],  acc_sarima_valid["Test set","MAE"]),  2),
  MAPE = round(c(acc_sarima_valid["Training set","MAPE"], acc_sarima_valid["Test set","MAPE"]), 2),
  MASE = round(c(acc_sarima_valid["Training set","MASE"], acc_sarima_valid["Test set","MASE"]), 2)
)
save_ft(make_ft(sarima_acc, "Table 5c: SARIMA — Accuracy Summary"),
        "table05c_sarima_accuracy.docx")


# ================================================================
# MODEL 6: TSLM (trend + seasonality)
# ================================================================

# Fit on Training Set
fit_tslm  <- tslm(train ~ trend + season)
fc_tslm   <- forecast(fit_tslm, h = h, level = 95)
summary(fit_tslm)

# Accuracy on Validation Set
acc_tslm_valid <- accuracy(fc_tslm, valid)
get_acc(acc_tslm_valid)

# Refit on Full Series
fit_tslm_full <- tslm(full ~ trend + season)
fc_tslm_full  <- forecast(fit_tslm_full, h = h, level = 95)
summary(fit_tslm_full)

# Plots
save_fc_plot(fc_tslm,      valid, "TSLM — Validation Forecast",    "fig07_tslm_valid.png")
save_fc_plot(fc_tslm_full, NULL,  "TSLM — Full Series 24M Forecast","fig07b_tslm_full.png")

png(file.path(plots.dir, "fig07c_tslm_residuals.png"),
    width = pw, height = phd, units = "in", res = res)
checkresiduals(fit_tslm)
dev.off()

# Coefficient Tables
tslm_coef <- as.data.frame(summary(fit_tslm)$coefficients)
tslm_coef$Term <- rownames(tslm_coef)
tslm_coef <- tslm_coef[, c("Term","Estimate","Std. Error","t value","Pr(>|t|)")]
tslm_coef[, 2:5] <- round(tslm_coef[, 2:5], 4)
save_ft(make_ft(tslm_coef,
                paste0("Table 6a: TSLM Coefficients (Training) — R2 = ",
                       round(summary(fit_tslm)$r.squared, 4)),
                "Green rows: significant at 5% level"),
        "table06a_tslm_coefficients.docx") |>
  bg(i = ~ `Pr(>|t|)` < 0.05, bg = "#D5F5E3") |> autofit()

tslm_full_coef <- as.data.frame(summary(fit_tslm_full)$coefficients)
tslm_full_coef$Term <- rownames(tslm_full_coef)
tslm_full_coef <- tslm_full_coef[, c("Term","Estimate","Std. Error","t value","Pr(>|t|)")]
tslm_full_coef[, 2:5] <- round(tslm_full_coef[, 2:5], 4)
save_ft(make_ft(tslm_full_coef,
                paste0("Table 6b: TSLM Coefficients (Full Series) — R2 = ",
                       round(summary(fit_tslm_full)$r.squared, 4))),
        "table06b_tslm_full_coefficients.docx")

tslm_acc <- data.frame(
  Set  = c("Training", "Validation"),
  ME   = round(c(acc_tslm_valid["Training set","ME"],   acc_tslm_valid["Test set","ME"]),   2),
  RMSE = round(c(acc_tslm_valid["Training set","RMSE"], acc_tslm_valid["Test set","RMSE"]), 2),
  MAE  = round(c(acc_tslm_valid["Training set","MAE"],  acc_tslm_valid["Test set","MAE"]),  2),
  MAPE = round(c(acc_tslm_valid["Training set","MAPE"], acc_tslm_valid["Test set","MAPE"]), 2),
  MASE = round(c(acc_tslm_valid["Training set","MASE"], acc_tslm_valid["Test set","MASE"]), 2)
)
save_ft(make_ft(tslm_acc, "Table 6c: TSLM — Accuracy Summary"),
        "table06c_tslm_accuracy.docx")


# ================================================================
# MODEL 7: STL + ETS
# ================================================================

# Fit on Training Set
fit_stlm  <- stlm(train, s.window = "periodic", method = "ets")
fc_stlm   <- forecast(fit_stlm, h = h, level = 95)
summary(fit_stlm)

# Accuracy on Validation Set
acc_stlm_valid <- accuracy(fc_stlm, valid)
get_acc(acc_stlm_valid)

# Refit on Full Series
fit_stlm_full <- stlm(full, s.window = "periodic", method = "ets")
fc_stlm_full  <- forecast(fit_stlm_full, h = h, level = 95)
summary(fit_stlm_full)

# Plots
save_fc_plot(fc_stlm,      valid, "STL + ETS — Validation Forecast",    "fig08_stlm_valid.png")
save_fc_plot(fc_stlm_full, NULL,  "STL + ETS — Full Series 24M Forecast","fig08b_stlm_full.png")

png(file.path(plots.dir, "fig08c_stlm_residuals.png"),
    width = pw, height = phd, units = "in", res = res)
checkresiduals(fit_stlm$model)
dev.off()

stlm_acc <- data.frame(
  Set  = c("Training", "Validation"),
  ME   = round(c(acc_stlm_valid["Training set","ME"],   acc_stlm_valid["Test set","ME"]),   2),
  RMSE = round(c(acc_stlm_valid["Training set","RMSE"], acc_stlm_valid["Test set","RMSE"]), 2),
  MAE  = round(c(acc_stlm_valid["Training set","MAE"],  acc_stlm_valid["Test set","MAE"]),  2),
  MAPE = round(c(acc_stlm_valid["Training set","MAPE"], acc_stlm_valid["Test set","MAPE"]), 2),
  MASE = round(c(acc_stlm_valid["Training set","MASE"], acc_stlm_valid["Test set","MASE"]), 2)
)
save_ft(make_ft(stlm_acc, "Table 7: STL + ETS — Accuracy Summary"),
        "table07_stlm_accuracy.docx")


# Overall Comparison Table — All Part 1 Models

comparison <- data.frame(
  Model    = c("Naive","Seasonal Naive","ETS","ARIMA","SARIMA","TSLM","STL+ETS"),
  Train.RMSE = round(c(
    acc_naive_valid["Training set","RMSE"],
    acc_snaive_valid["Training set","RMSE"],
    acc_ets_valid["Training set","RMSE"],
    acc_arima_valid["Training set","RMSE"],
    acc_sarima_valid["Training set","RMSE"],
    acc_tslm_valid["Training set","RMSE"],
    acc_stlm_valid["Training set","RMSE"]
  ), 2),
  Valid.RMSE = round(c(
    acc_naive_valid["Test set","RMSE"],
    acc_snaive_valid["Test set","RMSE"],
    acc_ets_valid["Test set","RMSE"],
    acc_arima_valid["Test set","RMSE"],
    acc_sarima_valid["Test set","RMSE"],
    acc_tslm_valid["Test set","RMSE"],
    acc_stlm_valid["Test set","RMSE"]
  ), 2),
  Valid.MAPE = round(c(
    acc_naive_valid["Test set","MAPE"],
    acc_snaive_valid["Test set","MAPE"],
    acc_ets_valid["Test set","MAPE"],
    acc_arima_valid["Test set","MAPE"],
    acc_sarima_valid["Test set","MAPE"],
    acc_tslm_valid["Test set","MAPE"],
    acc_stlm_valid["Test set","MAPE"]
  ), 2),
  Valid.MASE = round(c(
    acc_naive_valid["Test set","MASE"],
    acc_snaive_valid["Test set","MASE"],
    acc_ets_valid["Test set","MASE"],
    acc_arima_valid["Test set","MASE"],
    acc_sarima_valid["Test set","MASE"],
    acc_tslm_valid["Test set","MASE"],
    acc_stlm_valid["Test set","MASE"]
  ), 2)
)

comparison$Rank.Valid.RMSE <- rank(comparison$Valid.RMSE)
comparison <- comparison[order(comparison$Rank.Valid.RMSE), ]

ft.comp <- flextable(comparison) |>
  set_caption("Table 8: Part 1 — All Models Performance Summary (No Intervention)") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ Rank.Valid.RMSE == 1, bg = "#D5F5E3") |>
  bg(i = ~ Rank.Valid.RMSE == 2, bg = "#EBF5FB") |>
  bold(i = ~ Rank.Valid.RMSE == 1) |>
  add_footer_lines("No intervention variables. Validation: Dec 2023–Nov 2025 (n=24).") |>
  autofit()
ft.comp
save_as_docx(ft.comp, path = file.path(tables.dir, "table08_overall_comparison.docx"))


# All Models Comparison Plot

png(file.path(plots.dir, "fig09_all_models_comparison.png"),
    width = pw, height = ph, units = "in", res = res)
plot(vehicle.ts, col = "grey70", lwd = 1.2, bty = "l",
     xlab = "Year", ylab = "Total Units Sold",
     main = "Part 1 — All Models vs Validation (No Intervention)")
lines(fc_naive$mean,   col = "grey40",    lty = 3, lwd = 1.5)
lines(fc_snaive$mean,  col = "purple",    lty = 3, lwd = 1.5)
lines(fc_ets$mean,     col = "orange",    lty = 2, lwd = 1.5)
lines(fc_arima$mean,   col = "darkgreen", lty = 2, lwd = 1.5)
lines(fc_sarima$mean,  col = "steelblue", lty = 2, lwd = 1.5)
lines(fc_tslm$mean,    col = "brown",     lty = 2, lwd = 1.5)
lines(fc_stlm$mean,    col = "navy",      lty = 2, lwd = 1.5)
lines(valid,           col = "black",     lty = 1, lwd = 2)
abline(v = time(valid)[1], col = "grey40", lty = 2)
legend("topright",
       legend = c("Actual","Naive","Seasonal Naive","ETS",
                  "ARIMA","SARIMA","TSLM","STL+ETS"),
       col    = c("black","grey40","purple","orange",
                  "darkgreen","steelblue","brown","navy"),
       lty    = c(1,3,3,2,2,2,2,2),
       lwd    = c(2,1.5,1.5,1.5,1.5,1.5,1.5,1.5),
       bty = "n", cex = 0.85)
dev.off()

# =============================================================================
# WEEK 3 — PART 2: Models With 2008 Financial Crisis Intervention
# Crisis window: Sep 2008 – Mar 2010
# Models: TSLM + Crisis | ARIMAX + Crisis
# =============================================================================

dir.create("outputs/week3/part2/plots",  recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/week3/part2/tables", recursive = TRUE, showWarnings = FALSE)

plots.dir  <- "outputs/week3/part2/plots/"
tables.dir <- "outputs/week3/part2/tables/"



# 2008 Crisis Dummy Variable

# Sep 2008 – March 2010: peak of US financial crisis impact on auto market
crisis08 <- ts(
  as.numeric((time(vehicle.ts) >= 2008 + 8/12) &
               (time(vehicle.ts) <= 2010 + 3/12)),
  start = start(vehicle.ts), frequency = 12)

crisis08_train  <- window(crisis08, end   = end(train))
crisis08_valid  <- window(crisis08, start = start(valid))
crisis08_full   <- crisis08
crisis08_future <- rep(0, h)    # no repeat of the 2008 crisis assumed

sum(crisis08_train)   # should be 15
sum(crisis08_valid)   # should be 0


# Crisis Impact Plot

png(file.path(plots.dir, "fig01_crisis08_dummy.png"),
    width = pw, height = ph, units = "in", res = res)
plot(vehicle.ts, xlab = "Year", ylab = "Total Units Sold",
     main = "Maryland Vehicle Sales — 2008 Financial Crisis Window",
     bty = "l", col = "grey60", lwd = 1.2)
rect(2008 + 8/12, par("usr")[3], 2010 + 3/12, par("usr")[4],
     col = rgb(1, 0.6, 0.6, 0.25), border = NA)
abline(v = c(2008 + 8/12, 2010 + 3/12), col = "firebrick", lty = 2, lwd = 1.2)
lines(vehicle.ts, col = "grey60", lwd = 1.2)
legend("topright", legend = c("Monthly Sales", "2008 Crisis Window"),
       col = c("grey60", rgb(1, 0.6, 0.6, 0.5)),
       lty = c(1, NA), pch = c(NA, 15), pt.cex = 2, bty = "n")
dev.off()


# ================================================================
# MODEL 1: TSLM + 2008 Crisis
# ================================================================

# Fit on Training Set
fit_tslm_c08  <- tslm(train ~ trend + season + crisis08_train)
fc_tslm_c08   <- forecast(fit_tslm_c08,
                          newdata = data.frame(
                            trend          = (length(train) + 1):(length(train) + h),
                            crisis08_train = crisis08_valid),
                          h = h, level = 95)
summary(fit_tslm_c08)

# Accuracy on Validation Set
acc_tslm_c08 <- accuracy(fc_tslm_c08, valid)
acc_tslm_c08

# Refit on Full Series
fit_tslm_c08_full <- tslm(full ~ trend + season + crisis08_full)
fc_tslm_c08_full  <- forecast(fit_tslm_c08_full,
                              newdata = data.frame(
                                trend          = (length(full) + 1):(length(full) + h),
                                crisis08_full  = crisis08_future),
                              h = h, level = 95)
summary(fit_tslm_c08_full)

# Plots
png(file.path(plots.dir, "fig02_tslm_c08_valid.png"),
    width = pw, height = ph, units = "in", res = res)
plot(fc_tslm_c08, xlab = "Year", ylab = "Total Units Sold",
     main = "TSLM + 2008 Crisis — Validation Forecast",
     bty = "l", flty = 2, lwd = 1.2)
lines(valid, col = "firebrick", lwd = 2)
legend("topright", legend = c("Forecast", "95% CI", "Actual"),
       col = c("steelblue","lightblue","firebrick"), lty = c(1,NA,1),
       lwd = c(1.2,NA,2), pch = c(NA,15,NA), pt.cex = 2, bty = "n")
dev.off()

png(file.path(plots.dir, "fig02b_tslm_c08_full.png"),
    width = pw, height = ph, units = "in", res = res)
plot(fc_tslm_c08_full, xlab = "Year", ylab = "Total Units Sold",
     main = "TSLM + 2008 Crisis — Full Series 24M Forecast",
     bty = "l", flty = 2, lwd = 1.2)
dev.off()

png(file.path(plots.dir, "fig02c_tslm_c08_residuals.png"),
    width = pw, height = phd, units = "in", res = res)
checkresiduals(fit_tslm_c08)
dev.off()

# Coefficient Tables
tslm_c08_coef <- as.data.frame(summary(fit_tslm_c08)$coefficients)
tslm_c08_coef$Term <- rownames(tslm_c08_coef)
tslm_c08_coef <- tslm_c08_coef[, c("Term","Estimate","Std. Error","t value","Pr(>|t|)")]
tslm_c08_coef[, 2:5] <- round(tslm_c08_coef[, 2:5], 4)

flextable(tslm_c08_coef) |>
  set_caption(paste0("Table 1a: TSLM + 2008 Crisis Coefficients (Training) — R2 = ",
                     round(summary(fit_tslm_c08)$r.squared, 4))) |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ `Pr(>|t|)` < 0.05, bg = "#D5F5E3") |>
  add_footer_lines("crisis08_train = average monthly impact of 2008 crisis.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table01a_tslm_c08_coef_train.docx"))

tslm_c08_full_coef <- as.data.frame(summary(fit_tslm_c08_full)$coefficients)
tslm_c08_full_coef$Term <- rownames(tslm_c08_full_coef)
tslm_c08_full_coef <- tslm_c08_full_coef[, c("Term","Estimate","Std. Error","t value","Pr(>|t|)")]
tslm_c08_full_coef[, 2:5] <- round(tslm_c08_full_coef[, 2:5], 4)

flextable(tslm_c08_full_coef) |>
  set_caption(paste0("Table 1b: TSLM + 2008 Crisis Coefficients (Full Series) — R2 = ",
                     round(summary(fit_tslm_c08_full)$r.squared, 4))) |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ `Pr(>|t|)` < 0.05, bg = "#D5F5E3") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table01b_tslm_c08_coef_full.docx"))

# Accuracy Summary Table
tslm_c08_acc <- data.frame(
  Set  = c("Training", "Validation"),
  ME   = round(c(acc_tslm_c08["Training set","ME"],   acc_tslm_c08["Test set","ME"]),   2),
  RMSE = round(c(acc_tslm_c08["Training set","RMSE"], acc_tslm_c08["Test set","RMSE"]), 2),
  MAE  = round(c(acc_tslm_c08["Training set","MAE"],  acc_tslm_c08["Test set","MAE"]),  2),
  MAPE = round(c(acc_tslm_c08["Training set","MAPE"], acc_tslm_c08["Test set","MAPE"]), 2),
  MASE = round(c(acc_tslm_c08["Training set","MASE"], acc_tslm_c08["Test set","MASE"]), 2)
)
flextable(tslm_c08_acc) |>
  set_caption("Table 1c: TSLM + 2008 Crisis — Accuracy Summary") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table01c_tslm_c08_accuracy.docx"))


# ================================================================
# MODEL 2: ARIMAX + 2008 Crisis
# ================================================================

# Fit on Training Set
fit_arimax_c08  <- auto.arima(train,
                              xreg         = as.matrix(crisis08_train),
                              seasonal     = TRUE,
                              stepwise     = FALSE,
                              approximation = FALSE)
fc_arimax_c08   <- forecast(fit_arimax_c08,
                            xreg  = as.matrix(crisis08_valid),
                            h     = h,
                            level = 95)
summary(fit_arimax_c08)

# Accuracy on Validation Set
acc_arimax_c08 <- accuracy(fc_arimax_c08, valid)
acc_arimax_c08

# Refit on Full Series
fit_arimax_c08_full <- Arima(full,
                             order    = arimaorder(fit_arimax_c08)[1:3],
                             seasonal = list(order  = arimaorder(fit_arimax_c08)[4:6],
                                             period = 12),
                             xreg = as.matrix(crisis08_full))
fc_arimax_c08_full  <- forecast(fit_arimax_c08_full,
                                xreg  = as.matrix(crisis08_future),
                                h     = h,
                                level = 95)
summary(fit_arimax_c08_full)

# Plots
png(file.path(plots.dir, "fig03_arimax_c08_valid.png"),
    width = pw, height = ph, units = "in", res = res)
plot(fc_arimax_c08, xlab = "Year", ylab = "Total Units Sold",
     main = paste0("ARIMAX (", fit_arimax_c08, ") + 2008 Crisis — Validation Forecast"),
     bty = "l", flty = 2, lwd = 1.2)
lines(valid, col = "firebrick", lwd = 2)
legend("topright", legend = c("Forecast", "95% CI", "Actual"),
       col = c("steelblue","lightblue","firebrick"), lty = c(1,NA,1),
       lwd = c(1.2,NA,2), pch = c(NA,15,NA), pt.cex = 2, bty = "n")
dev.off()

png(file.path(plots.dir, "fig03b_arimax_c08_full.png"),
    width = pw, height = ph, units = "in", res = res)
plot(fc_arimax_c08_full, xlab = "Year", ylab = "Total Units Sold",
     main = paste0("ARIMAX (", fit_arimax_c08, ") + 2008 Crisis — Full Series 24M Forecast"),
     bty = "l", flty = 2, lwd = 1.2)
dev.off()

png(file.path(plots.dir, "fig03c_arimax_c08_residuals.png"),
    width = pw, height = phd, units = "in", res = res)
checkresiduals(fit_arimax_c08)
dev.off()

# Coefficient Tables
arimax_c08_se   <- sqrt(diag(fit_arimax_c08$var.coef))
arimax_c08_coef <- data.frame(
  Term      = names(fit_arimax_c08$coef),
  Estimate  = round(fit_arimax_c08$coef, 6),
  Std.Error = round(arimax_c08_se,       6),
  z.value   = round(fit_arimax_c08$coef / arimax_c08_se, 4)
)
flextable(arimax_c08_coef) |>
  set_caption(paste0("Table 2a: ARIMAX + 2008 Crisis Coefficients (Training) — ",
                     fit_arimax_c08, " — AIC = ", round(fit_arimax_c08$aic, 2))) |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  add_footer_lines("xreg = estimated monthly sales reduction during 2008 crisis.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table02a_arimax_c08_coef_train.docx"))

arimax_c08_full_se   <- sqrt(diag(fit_arimax_c08_full$var.coef))
arimax_c08_full_coef <- data.frame(
  Term      = names(fit_arimax_c08_full$coef),
  Estimate  = round(fit_arimax_c08_full$coef, 6),
  Std.Error = round(arimax_c08_full_se,        6),
  z.value   = round(fit_arimax_c08_full$coef / arimax_c08_full_se, 4)
)
flextable(arimax_c08_full_coef) |>
  set_caption(paste0("Table 2b: ARIMAX + 2008 Crisis Coefficients (Full Series) — ",
                     fit_arimax_c08_full, " — AIC = ", round(fit_arimax_c08_full$aic, 2))) |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table02b_arimax_c08_coef_full.docx"))

arimax_c08_acc <- data.frame(
  Set  = c("Training", "Validation"),
  ME   = round(c(acc_arimax_c08["Training set","ME"],   acc_arimax_c08["Test set","ME"]),   2),
  RMSE = round(c(acc_arimax_c08["Training set","RMSE"], acc_arimax_c08["Test set","RMSE"]), 2),
  MAE  = round(c(acc_arimax_c08["Training set","MAE"],  acc_arimax_c08["Test set","MAE"]),  2),
  MAPE = round(c(acc_arimax_c08["Training set","MAPE"], acc_arimax_c08["Test set","MAPE"]), 2),
  MASE = round(c(acc_arimax_c08["Training set","MASE"], acc_arimax_c08["Test set","MASE"]), 2)
)
flextable(arimax_c08_acc) |>
  set_caption("Table 2c: ARIMAX + 2008 Crisis — Accuracy Summary") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table02c_arimax_c08_accuracy.docx"))


# Part 2 Comparison — vs Part 1 Baseline

part2_comp <- data.frame(
  Model = c("TSLM (No Intervention)", "TSLM + 2008 Crisis",
            "SARIMA (No Intervention)", "ARIMAX + 2008 Crisis"),
  Train.RMSE = round(c(
    acc_tslm_valid["Training set","RMSE"],
    acc_tslm_c08["Training set","RMSE"],
    acc_sarima_valid["Training set","RMSE"],
    acc_arimax_c08["Training set","RMSE"]
  ), 2),
  Valid.RMSE = round(c(
    acc_tslm_valid["Test set","RMSE"],
    acc_tslm_c08["Test set","RMSE"],
    acc_sarima_valid["Test set","RMSE"],
    acc_arimax_c08["Test set","RMSE"]
  ), 2),
  Valid.MAPE = round(c(
    acc_tslm_valid["Test set","MAPE"],
    acc_tslm_c08["Test set","MAPE"],
    acc_sarima_valid["Test set","MAPE"],
    acc_arimax_c08["Test set","MAPE"]
  ), 2)
)

flextable(part2_comp) |>
  set_caption("Table 3: Part 2 — Impact of 2008 Crisis Intervention on Model Performance") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = c(2, 4), bg = "#FEF9E7") |>
  add_footer_lines("Yellow: models with 2008 crisis dummy.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table03_part2_comparison.docx"))

# =============================================================================
# WEEK 3 — PART 3: Models With COVID-19 Intervention
# COVID window: Jan 2020 – Dec 2021
# Models: TSLM + COVID | ARIMAX + COVID
# =============================================================================

dir.create("outputs/week3/part3/plots",  recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/week3/part3/tables", recursive = TRUE, showWarnings = FALSE)

plots.dir  <- "outputs/week3/part3/plots/"
tables.dir <- "outputs/week3/part3/tables/"



# COVID Dummy Variable

covid <- ts(
  as.numeric((time(vehicle.ts) >= 2020 + 1/12) &
               (time(vehicle.ts) <= 2021 + 12/12)),
  start = start(vehicle.ts), frequency = 12)

covid_train  <- window(covid, end   = end(train))
covid_valid  <- window(covid, start = start(valid))
covid_full   <- covid
covid_future <- rep(0, h)

sum(covid_train)   # should be 21 months (Jan 2020 – Dec 2021)
sum(covid_valid)   # should be 0 (validation is Dec 2023 – Nov 2025)


# COVID Impact Plot

png(file.path(plots.dir, "fig01_covid_dummy.png"),
    width = pw, height = ph, units = "in", res = res)
plot(vehicle.ts, xlab = "Year", ylab = "Total Units Sold",
     main = "Maryland Vehicle Sales — COVID-19 Intervention Window",
     bty = "l", col = "grey60", lwd = 1.2)
rect(2020 + 1/12, par("usr")[3], 2021 + 12/12, par("usr")[4],
     col = rgb(1, 0.6, 0.6, 0.25), border = NA)
abline(v = c(2020 + 1/12, 2021 + 12/12), col = "firebrick", lty = 2, lwd = 1.2)
lines(vehicle.ts, col = "grey60", lwd = 1.2)
legend("topright", legend = c("Monthly Sales", "COVID Window (Jan 2020 – Dec 2021)"),
       col = c("grey60", rgb(1, 0.6, 0.6, 0.5)),
       lty = c(1, NA), pch = c(NA, 15), pt.cex = 2, bty = "n")
dev.off()


# ================================================================
# MODEL 1: TSLM + COVID
# ================================================================

fit_tslm_cv  <- tslm(train ~ trend + season + covid_train)
fc_tslm_cv   <- forecast(fit_tslm_cv,
                         newdata = data.frame(
                           trend       = (length(train) + 1):(length(train) + h),
                           covid_train = covid_valid),
                         h = h, level = 95)
summary(fit_tslm_cv)

acc_tslm_cv <- accuracy(fc_tslm_cv, valid)
acc_tslm_cv

fit_tslm_cv_full <- tslm(full ~ trend + season + covid_full)
fc_tslm_cv_full  <- forecast(fit_tslm_cv_full,
                             newdata = data.frame(
                               trend      = (length(full) + 1):(length(full) + h),
                               covid_full = covid_future),
                             h = h, level = 95)
summary(fit_tslm_cv_full)

png(file.path(plots.dir, "fig02_tslm_cv_valid.png"),
    width = pw, height = ph, units = "in", res = res)
plot(fc_tslm_cv, xlab = "Year", ylab = "Total Units Sold",
     main = "TSLM + COVID — Validation Forecast", bty = "l", flty = 2, lwd = 1.2)
lines(valid, col = "firebrick", lwd = 2)
legend("topright", legend = c("Forecast", "95% CI", "Actual"),
       col = c("steelblue","lightblue","firebrick"), lty = c(1,NA,1),
       lwd = c(1.2,NA,2), pch = c(NA,15,NA), pt.cex = 2, bty = "n")
dev.off()

png(file.path(plots.dir, "fig02b_tslm_cv_full.png"),
    width = pw, height = ph, units = "in", res = res)
plot(fc_tslm_cv_full, xlab = "Year", ylab = "Total Units Sold",
     main = "TSLM + COVID — Full Series 24M Forecast", bty = "l", flty = 2, lwd = 1.2)
dev.off()

png(file.path(plots.dir, "fig02c_tslm_cv_residuals.png"),
    width = pw, height = phd, units = "in", res = res)
checkresiduals(fit_tslm_cv)
dev.off()

tslm_cv_coef <- as.data.frame(summary(fit_tslm_cv)$coefficients)
tslm_cv_coef$Term <- rownames(tslm_cv_coef)
tslm_cv_coef <- tslm_cv_coef[, c("Term","Estimate","Std. Error","t value","Pr(>|t|)")]
tslm_cv_coef[, 2:5] <- round(tslm_cv_coef[, 2:5], 4)
flextable(tslm_cv_coef) |>
  set_caption(paste0("Table 1a: TSLM + COVID Coefficients (Training) — R2 = ",
                     round(summary(fit_tslm_cv)$r.squared, 4))) |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ `Pr(>|t|)` < 0.05, bg = "#D5F5E3") |>
  add_footer_lines("covid_train = average monthly sales reduction during COVID.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table01a_tslm_cv_coef_train.docx"))

tslm_cv_full_coef <- as.data.frame(summary(fit_tslm_cv_full)$coefficients)
tslm_cv_full_coef$Term <- rownames(tslm_cv_full_coef)
tslm_cv_full_coef <- tslm_cv_full_coef[, c("Term","Estimate","Std. Error","t value","Pr(>|t|)")]
tslm_cv_full_coef[, 2:5] <- round(tslm_cv_full_coef[, 2:5], 4)
flextable(tslm_cv_full_coef) |>
  set_caption(paste0("Table 1b: TSLM + COVID Coefficients (Full Series) — R2 = ",
                     round(summary(fit_tslm_cv_full)$r.squared, 4))) |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ `Pr(>|t|)` < 0.05, bg = "#D5F5E3") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table01b_tslm_cv_coef_full.docx"))

tslm_cv_acc <- data.frame(
  Set  = c("Training", "Validation"),
  ME   = round(c(acc_tslm_cv["Training set","ME"],   acc_tslm_cv["Test set","ME"]),   2),
  RMSE = round(c(acc_tslm_cv["Training set","RMSE"], acc_tslm_cv["Test set","RMSE"]), 2),
  MAE  = round(c(acc_tslm_cv["Training set","MAE"],  acc_tslm_cv["Test set","MAE"]),  2),
  MAPE = round(c(acc_tslm_cv["Training set","MAPE"], acc_tslm_cv["Test set","MAPE"]), 2),
  MASE = round(c(acc_tslm_cv["Training set","MASE"], acc_tslm_cv["Test set","MASE"]), 2)
)
flextable(tslm_cv_acc) |>
  set_caption("Table 1c: TSLM + COVID — Accuracy Summary") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table01c_tslm_cv_accuracy.docx"))


# ================================================================
# MODEL 2: ARIMAX + COVID
# ================================================================

fit_arimax_cv  <- auto.arima(train,
                             xreg         = as.matrix(covid_train),
                             seasonal     = TRUE,
                             stepwise     = FALSE,
                             approximation = FALSE)
fc_arimax_cv   <- forecast(fit_arimax_cv,
                           xreg  = as.matrix(covid_valid),
                           h     = h,
                           level = 95)
summary(fit_arimax_cv)

acc_arimax_cv <- accuracy(fc_arimax_cv, valid)
acc_arimax_cv

fit_arimax_cv_full <- Arima(full,
                            order    = arimaorder(fit_arimax_cv)[1:3],
                            seasonal = list(order  = arimaorder(fit_arimax_cv)[4:6],
                                            period = 12),
                            xreg = as.matrix(covid_full))
fc_arimax_cv_full  <- forecast(fit_arimax_cv_full,
                               xreg  = as.matrix(covid_future),
                               h     = h,
                               level = 95)
summary(fit_arimax_cv_full)

png(file.path(plots.dir, "fig03_arimax_cv_valid.png"),
    width = pw, height = ph, units = "in", res = res)
plot(fc_arimax_cv, xlab = "Year", ylab = "Total Units Sold",
     main = paste0("ARIMAX (", fit_arimax_cv, ") + COVID — Validation Forecast"),
     bty = "l", flty = 2, lwd = 1.2)
lines(valid, col = "firebrick", lwd = 2)
legend("topright", legend = c("Forecast", "95% CI", "Actual"),
       col = c("steelblue","lightblue","firebrick"), lty = c(1,NA,1),
       lwd = c(1.2,NA,2), pch = c(NA,15,NA), pt.cex = 2, bty = "n")
dev.off()

png(file.path(plots.dir, "fig03b_arimax_cv_full.png"),
    width = pw, height = ph, units = "in", res = res)
plot(fc_arimax_cv_full, xlab = "Year", ylab = "Total Units Sold",
     main = paste0("ARIMAX (", fit_arimax_cv, ") + COVID — Full Series 24M Forecast"),
     bty = "l", flty = 2, lwd = 1.2)
dev.off()

png(file.path(plots.dir, "fig03c_arimax_cv_residuals.png"),
    width = pw, height = phd, units = "in", res = res)
checkresiduals(fit_arimax_cv)
dev.off()

arimax_cv_se   <- sqrt(diag(fit_arimax_cv$var.coef))
arimax_cv_coef <- data.frame(
  Term      = names(fit_arimax_cv$coef),
  Estimate  = round(fit_arimax_cv$coef, 6),
  Std.Error = round(arimax_cv_se,       6),
  z.value   = round(fit_arimax_cv$coef / arimax_cv_se, 4)
)
flextable(arimax_cv_coef) |>
  set_caption(paste0("Table 2a: ARIMAX + COVID Coefficients (Training) — ",
                     fit_arimax_cv, " — AIC = ", round(fit_arimax_cv$aic, 2))) |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  add_footer_lines("xreg = estimated monthly impact of COVID disruption.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table02a_arimax_cv_coef_train.docx"))

arimax_cv_full_se   <- sqrt(diag(fit_arimax_cv_full$var.coef))
arimax_cv_full_coef <- data.frame(
  Term      = names(fit_arimax_cv_full$coef),
  Estimate  = round(fit_arimax_cv_full$coef, 6),
  Std.Error = round(arimax_cv_full_se,        6),
  z.value   = round(fit_arimax_cv_full$coef / arimax_cv_full_se, 4)
)
flextable(arimax_cv_full_coef) |>
  set_caption(paste0("Table 2b: ARIMAX + COVID Coefficients (Full Series) — ",
                     fit_arimax_cv_full, " — AIC = ", round(fit_arimax_cv_full$aic, 2))) |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table02b_arimax_cv_coef_full.docx"))

arimax_cv_acc <- data.frame(
  Set  = c("Training", "Validation"),
  ME   = round(c(acc_arimax_cv["Training set","ME"],   acc_arimax_cv["Test set","ME"]),   2),
  RMSE = round(c(acc_arimax_cv["Training set","RMSE"], acc_arimax_cv["Test set","RMSE"]), 2),
  MAE  = round(c(acc_arimax_cv["Training set","MAE"],  acc_arimax_cv["Test set","MAE"]),  2),
  MAPE = round(c(acc_arimax_cv["Training set","MAPE"], acc_arimax_cv["Test set","MAPE"]), 2),
  MASE = round(c(acc_arimax_cv["Training set","MASE"], acc_arimax_cv["Test set","MASE"]), 2)
)
flextable(arimax_cv_acc) |>
  set_caption("Table 2c: ARIMAX + COVID — Accuracy Summary") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table02c_arimax_cv_accuracy.docx"))

# Part 3 comparison
part3_comp <- data.frame(
  Model = c("TSLM (No Intervention)", "TSLM + COVID",
            "SARIMA (No Intervention)", "ARIMAX + COVID"),
  Train.RMSE = round(c(
    acc_tslm_valid["Training set","RMSE"],
    acc_tslm_cv["Training set","RMSE"],
    acc_sarima_valid["Training set","RMSE"],
    acc_arimax_cv["Training set","RMSE"]
  ), 2),
  Valid.RMSE = round(c(
    acc_tslm_valid["Test set","RMSE"],
    acc_tslm_cv["Test set","RMSE"],
    acc_sarima_valid["Test set","RMSE"],
    acc_arimax_cv["Test set","RMSE"]
  ), 2),
  Valid.MAPE = round(c(
    acc_tslm_valid["Test set","MAPE"],
    acc_tslm_cv["Test set","MAPE"],
    acc_sarima_valid["Test set","MAPE"],
    acc_arimax_cv["Test set","MAPE"]
  ), 2)
)

flextable(part3_comp) |>
  set_caption("Table 3: Part 3 — Impact of COVID Intervention on Model Performance") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = c(2, 4), bg = "#FEF9E7") |>
  add_footer_lines("Yellow: models with COVID dummy.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table03_part3_comparison.docx"))

# =============================================================================
# WEEK 3 — PART 4: Models With Both Interventions (2008 Crisis + COVID)
# Project: Maryland Motor Vehicle Sales Forecasting
# =============================================================================
# Source parts 1, 2, and 3 first — all dummies and objects carry forward
# =============================================================================

dir.create("outputs/week3/part4/plots",  recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/week3/part4/tables", recursive = TRUE, showWarnings = FALSE)

plots.dir  <- "outputs/week3/part4/plots/"
tables.dir <- "outputs/week3/part4/tables/"



# ================================
# Combined Regressor Matrices
# ================================

xreg_both_train  <- cbind(Crisis2008 = crisis08_train, COVID = covid_train)
xreg_both_valid  <- cbind(Crisis2008 = crisis08_valid, COVID = covid_valid)
xreg_both_full   <- cbind(Crisis2008 = crisis08_full,  COVID = covid_full)
xreg_both_future <- cbind(Crisis2008 = crisis08_future, COVID = covid_future)

# Intervention overview plot
png(file.path(plots.dir, "fig01_both_interventions.png"),
    width = pw, height = ph, units = "in", res = res)
plot(vehicle.ts, xlab = "Year", ylab = "Total Units Sold",
     main = "Maryland Vehicle Sales — Both Intervention Windows",
     bty = "l", col = "grey60", lwd = 1.2)
rect(2008 + 8/12, par("usr")[3], 2010 + 3/12, par("usr")[4],
     col = rgb(0.2, 0.4, 1, 0.2), border = NA)
rect(2020 + 1/12, par("usr")[3], 2021 + 12/12, par("usr")[4],
     col = rgb(1, 0.3, 0.3, 0.2), border = NA)
lines(vehicle.ts, col = "grey60", lwd = 1.2)
legend("topright",
       legend = c("Monthly Sales", "2008 Crisis", "COVID-19"),
       col    = c("grey60", rgb(0.2,0.4,1,0.4), rgb(1,0.3,0.3,0.4)),
       lty = c(1, NA, NA), pch = c(NA, 15, 15), pt.cex = 2, bty = "n")
dev.off()


# ================================================================
# MODEL 1: TSLM + Both Interventions
# ================================================================

fit_tslm_both  <- tslm(train ~ trend + season + crisis08_train + covid_train)
fc_tslm_both   <- forecast(fit_tslm_both,
                           newdata = data.frame(
                             trend          = (length(train) + 1):(length(train) + h),
                             crisis08_train = crisis08_valid,
                             covid_train    = covid_valid),
                           h = h, level = 95)
summary(fit_tslm_both)

acc_tslm_both <- accuracy(fc_tslm_both, valid)
acc_tslm_both

fit_tslm_both_full <- tslm(full ~ trend + season + crisis08_full + covid_full)
fc_tslm_both_full  <- forecast(fit_tslm_both_full,
                               newdata = data.frame(
                                 trend         = (length(full) + 1):(length(full) + h),
                                 crisis08_full = crisis08_future,
                                 covid_full    = covid_future),
                               h = h, level = 95)
summary(fit_tslm_both_full)

png(file.path(plots.dir, "fig02_tslm_both_valid.png"),
    width = pw, height = ph, units = "in", res = res)
plot(fc_tslm_both, xlab = "Year", ylab = "Total Units Sold",
     main = "TSLM + 2008 Crisis + COVID — Validation Forecast",
     bty = "l", flty = 2, lwd = 1.2)
lines(valid, col = "firebrick", lwd = 2)
legend("topright", legend = c("Forecast", "95% CI", "Actual"),
       col = c("steelblue","lightblue","firebrick"), lty = c(1,NA,1),
       lwd = c(1.2,NA,2), pch = c(NA,15,NA), pt.cex = 2, bty = "n")
dev.off()

png(file.path(plots.dir, "fig02b_tslm_both_full.png"),
    width = pw, height = ph, units = "in", res = res)
plot(fc_tslm_both_full, xlab = "Year", ylab = "Total Units Sold",
     main = "TSLM + 2008 Crisis + COVID — Full Series 24M Forecast",
     bty = "l", flty = 2, lwd = 1.2)
dev.off()

png(file.path(plots.dir, "fig02c_tslm_both_residuals.png"),
    width = pw, height = phd, units = "in", res = res)
checkresiduals(fit_tslm_both)
dev.off()

tslm_both_coef <- as.data.frame(summary(fit_tslm_both)$coefficients)
tslm_both_coef$Term <- rownames(tslm_both_coef)
tslm_both_coef <- tslm_both_coef[, c("Term","Estimate","Std. Error","t value","Pr(>|t|)")]
tslm_both_coef[, 2:5] <- round(tslm_both_coef[, 2:5], 4)
flextable(tslm_both_coef) |>
  set_caption(paste0("Table 1a: TSLM + Both Interventions (Training) — R2 = ",
                     round(summary(fit_tslm_both)$r.squared, 4))) |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ `Pr(>|t|)` < 0.05, bg = "#D5F5E3") |>
  add_footer_lines("Both coefficients estimated simultaneously.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table01a_tslm_both_coef_train.docx"))

tslm_both_full_coef <- as.data.frame(summary(fit_tslm_both_full)$coefficients)
tslm_both_full_coef$Term <- rownames(tslm_both_full_coef)
tslm_both_full_coef <- tslm_both_full_coef[, c("Term","Estimate","Std. Error","t value","Pr(>|t|)")]
tslm_both_full_coef[, 2:5] <- round(tslm_both_full_coef[, 2:5], 4)
flextable(tslm_both_full_coef) |>
  set_caption(paste0("Table 1b: TSLM + Both Interventions (Full Series) — R2 = ",
                     round(summary(fit_tslm_both_full)$r.squared, 4))) |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ `Pr(>|t|)` < 0.05, bg = "#D5F5E3") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table01b_tslm_both_coef_full.docx"))

tslm_both_acc <- data.frame(
  Set  = c("Training","Validation"),
  ME   = round(c(acc_tslm_both["Training set","ME"],   acc_tslm_both["Test set","ME"]),   2),
  RMSE = round(c(acc_tslm_both["Training set","RMSE"], acc_tslm_both["Test set","RMSE"]), 2),
  MAE  = round(c(acc_tslm_both["Training set","MAE"],  acc_tslm_both["Test set","MAE"]),  2),
  MAPE = round(c(acc_tslm_both["Training set","MAPE"], acc_tslm_both["Test set","MAPE"]), 2),
  MASE = round(c(acc_tslm_both["Training set","MASE"], acc_tslm_both["Test set","MASE"]), 2)
)
flextable(tslm_both_acc) |>
  set_caption("Table 1c: TSLM + Both Interventions — Accuracy Summary") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table01c_tslm_both_accuracy.docx"))


# ================================================================
# MODEL 2: ARIMAX + Both Interventions
# ================================================================

fit_arimax_both  <- auto.arima(train,
                               xreg         = xreg_both_train,
                               seasonal     = TRUE,
                               stepwise     = FALSE,
                               approximation = FALSE)
fc_arimax_both   <- forecast(fit_arimax_both,
                             xreg  = xreg_both_valid,
                             h     = h,
                             level = 95)
summary(fit_arimax_both)

acc_arimax_both <- accuracy(fc_arimax_both, valid)
acc_arimax_both

fit_arimax_both_full <- Arima(full,
                              order    = arimaorder(fit_arimax_both)[1:3],
                              seasonal = list(order  = arimaorder(fit_arimax_both)[4:6],
                                              period = 12),
                              xreg = xreg_both_full)
fc_arimax_both_full  <- forecast(fit_arimax_both_full,
                                 xreg  = xreg_both_future,
                                 h     = h,
                                 level = 95)
summary(fit_arimax_both_full)

png(file.path(plots.dir, "fig03_arimax_both_valid.png"),
    width = pw, height = ph, units = "in", res = res)
plot(fc_arimax_both, xlab = "Year", ylab = "Total Units Sold",
     main = paste0("ARIMAX (", fit_arimax_both, ") + Both Interventions — Validation"),
     bty = "l", flty = 2, lwd = 1.2)
lines(valid, col = "firebrick", lwd = 2)
legend("topright", legend = c("Forecast", "95% CI", "Actual"),
       col = c("steelblue","lightblue","firebrick"), lty = c(1,NA,1),
       lwd = c(1.2,NA,2), pch = c(NA,15,NA), pt.cex = 2, bty = "n")
dev.off()

png(file.path(plots.dir, "fig03b_arimax_both_full.png"),
    width = pw, height = ph, units = "in", res = res)
plot(fc_arimax_both_full, xlab = "Year", ylab = "Total Units Sold",
     main = paste0("ARIMAX (", fit_arimax_both, ") + Both Interventions — Full Series"),
     bty = "l", flty = 2, lwd = 1.2)
dev.off()

png(file.path(plots.dir, "fig03c_arimax_both_residuals.png"),
    width = pw, height = phd, units = "in", res = res)
checkresiduals(fit_arimax_both)
dev.off()

arimax_both_se   <- sqrt(diag(fit_arimax_both$var.coef))
arimax_both_coef <- data.frame(
  Term      = names(fit_arimax_both$coef),
  Estimate  = round(fit_arimax_both$coef, 6),
  Std.Error = round(arimax_both_se,       6),
  z.value   = round(fit_arimax_both$coef / arimax_both_se, 4)
)
flextable(arimax_both_coef) |>
  set_caption(paste0("Table 2a: ARIMAX + Both Interventions (Training) — ",
                     fit_arimax_both, " — AIC = ", round(fit_arimax_both$aic, 2))) |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  add_footer_lines("Both coefficients estimated simultaneously, controlling for ARIMA structure.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table02a_arimax_both_coef_train.docx"))

arimax_both_full_se   <- sqrt(diag(fit_arimax_both_full$var.coef))
arimax_both_full_coef <- data.frame(
  Term      = names(fit_arimax_both_full$coef),
  Estimate  = round(fit_arimax_both_full$coef, 6),
  Std.Error = round(arimax_both_full_se,        6),
  z.value   = round(fit_arimax_both_full$coef / arimax_both_full_se, 4)
)
flextable(arimax_both_full_coef) |>
  set_caption(paste0("Table 2b: ARIMAX + Both Interventions (Full Series) — ",
                     fit_arimax_both_full, " — AIC = ", round(fit_arimax_both_full$aic, 2))) |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table02b_arimax_both_coef_full.docx"))

arimax_both_acc <- data.frame(
  Set  = c("Training","Validation"),
  ME   = round(c(acc_arimax_both["Training set","ME"],   acc_arimax_both["Test set","ME"]),   2),
  RMSE = round(c(acc_arimax_both["Training set","RMSE"], acc_arimax_both["Test set","RMSE"]), 2),
  MAE  = round(c(acc_arimax_both["Training set","MAE"],  acc_arimax_both["Test set","MAE"]),  2),
  MAPE = round(c(acc_arimax_both["Training set","MAPE"], acc_arimax_both["Test set","MAPE"]), 2),
  MASE = round(c(acc_arimax_both["Training set","MASE"], acc_arimax_both["Test set","MASE"]), 2)
)
flextable(arimax_both_acc) |>
  set_caption("Table 2c: ARIMAX + Both Interventions — Accuracy Summary") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table02c_arimax_both_accuracy.docx"))


# Master Comparison — All Parts Combined

master_comp <- data.frame(
  Model = c(
    "Naive", "Seasonal Naive", "ETS", "ARIMA", "SARIMA", "TSLM", "STL+ETS",
    "TSLM + 2008 Crisis", "ARIMAX + 2008 Crisis",
    "TSLM + COVID", "ARIMAX + COVID",
    "TSLM + Both", "ARIMAX + Both"
  ),
  Intervention = c(
    rep("None", 7),
    "2008 Crisis", "2008 Crisis",
    "COVID", "COVID",
    "Both", "Both"
  ),
  Train.RMSE = round(c(
    acc_naive_valid["Training set","RMSE"],
    acc_snaive_valid["Training set","RMSE"],
    acc_ets_valid["Training set","RMSE"],
    acc_arima_valid["Training set","RMSE"],
    acc_sarima_valid["Training set","RMSE"],
    acc_tslm_valid["Training set","RMSE"],
    acc_stlm_valid["Training set","RMSE"],
    acc_tslm_c08["Training set","RMSE"],
    acc_arimax_c08["Training set","RMSE"],
    acc_tslm_cv["Training set","RMSE"],
    acc_arimax_cv["Training set","RMSE"],
    acc_tslm_both["Training set","RMSE"],
    acc_arimax_both["Training set","RMSE"]
  ), 2),
  Valid.RMSE = round(c(
    acc_naive_valid["Test set","RMSE"],
    acc_snaive_valid["Test set","RMSE"],
    acc_ets_valid["Test set","RMSE"],
    acc_arima_valid["Test set","RMSE"],
    acc_sarima_valid["Test set","RMSE"],
    acc_tslm_valid["Test set","RMSE"],
    acc_stlm_valid["Test set","RMSE"],
    acc_tslm_c08["Test set","RMSE"],
    acc_arimax_c08["Test set","RMSE"],
    acc_tslm_cv["Test set","RMSE"],
    acc_arimax_cv["Test set","RMSE"],
    acc_tslm_both["Test set","RMSE"],
    acc_arimax_both["Test set","RMSE"]
  ), 2),
  Valid.MAPE = round(c(
    acc_naive_valid["Test set","MAPE"],
    acc_snaive_valid["Test set","MAPE"],
    acc_ets_valid["Test set","MAPE"],
    acc_arima_valid["Test set","MAPE"],
    acc_sarima_valid["Test set","MAPE"],
    acc_tslm_valid["Test set","MAPE"],
    acc_stlm_valid["Test set","MAPE"],
    acc_tslm_c08["Test set","MAPE"],
    acc_arimax_c08["Test set","MAPE"],
    acc_tslm_cv["Test set","MAPE"],
    acc_arimax_cv["Test set","MAPE"],
    acc_tslm_both["Test set","MAPE"],
    acc_arimax_both["Test set","MAPE"]
  ), 2),
  Valid.MASE = round(c(
    acc_naive_valid["Test set","MASE"],
    acc_snaive_valid["Test set","MASE"],
    acc_ets_valid["Test set","MASE"],
    acc_arima_valid["Test set","MASE"],
    acc_sarima_valid["Test set","MASE"],
    acc_tslm_valid["Test set","MASE"],
    acc_stlm_valid["Test set","MASE"],
    acc_tslm_c08["Test set","MASE"],
    acc_arimax_c08["Test set","MASE"],
    acc_tslm_cv["Test set","MASE"],
    acc_arimax_cv["Test set","MASE"],
    acc_tslm_both["Test set","MASE"],
    acc_arimax_both["Test set","MASE"]
  ), 2)
)

master_comp$Rank <- rank(master_comp$Valid.RMSE)
master_comp      <- master_comp[order(master_comp$Rank), ]

flextable(master_comp) |>
  set_caption("Table 3: Master Comparison — All Models Across All Parts") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ Intervention == "None",        bg = "#FDFEFE") |>
  bg(i = ~ Intervention == "2008 Crisis", bg = "#EBF5FB") |>
  bg(i = ~ Intervention == "COVID",       bg = "#FEF9E7") |>
  bg(i = ~ Intervention == "Both",        bg = "#EAFAF1") |>
  bg(i = ~ Rank == 1, bg = "#D5F5E3") |>
  bold(i = ~ Rank == 1) |>
  add_footer_lines("White=none | Blue=2008 | Yellow=COVID | Green=both. Best model in dark green.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table03_master_comparison.docx"))

# =============================================================================
# WEEK 3 — PART 5: Debiasing, Differencing and Smoothing
# A. Debiasing | B. Differencing | C. Smoothing (tsclean)
# =============================================================================
# Output Folders — Week 3 Part 5

dir.create("outputs/week3/part5/plots",  recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/week3/part5/tables", recursive = TRUE, showWarnings = FALSE)

plots.dir  <- "outputs/week3/part5/plots/"
tables.dir <- "outputs/week3/part5/tables/"



# Helper — Accuracy from Raw Vectors

raw_acc <- function(forecast_vec, actual_vec, train_vec, model_name) {
  e      <- as.numeric(actual_vec)  - as.numeric(forecast_vec)
  naive1 <- as.numeric(diff(train_vec))          # naive benchmark for MASE
  data.frame(
    Model     = model_name,
    ME        = round(mean(e),                                  2),
    RMSE      = round(sqrt(mean(e^2)),                          2),
    MAE       = round(mean(abs(e)),                             2),
    MAPE      = round(mean(abs(e / as.numeric(actual_vec))) * 100, 2),
    MASE      = round(mean(abs(e)) / mean(abs(naive1)),         4)
  )
}


# Helper — Save PNG Plot

save_png <- function(expr, filename, width = pw, height = ph) {
  png(file.path(plots.dir, filename),
      width = width, height = height, units = "in", res = res)
  force(expr)
  dev.off()
}


# Reference — Best Models from Parts 1-4 (Must Be in Environment)


# Section A — Debiasing

debias <- function(fc, model_fit = NULL) {
  # compute mean residual on training set
  if (!is.null(model_fit)) {
    bias <- mean(residuals(model_fit), na.rm = TRUE)
  } else {
    bias <- mean(fc$residuals, na.rm = TRUE)
  }
  # shift point forecast by negative bias (correct over-prediction)
  fc_db        <- fc
  fc_db$mean   <- fc$mean - bias
  fc_db$lower  <- fc$lower - bias
  fc_db$upper  <- fc$upper - bias
  list(fc = fc_db, bias = round(bias, 2))
}

# Apply Debiasing
db_snaive   <- debias(fc_snaive)
db_ets      <- debias(fc_ets,     fit_ets)
db_stlm     <- debias(fc_stlm,    fit_stlm$model)
db_arimax_cv   <- debias(fc_arimax_cv,   fit_arimax_cv)
db_arimax_both <- debias(fc_arimax_both, fit_arimax_both)

data.frame(
  Model = c("Seasonal Naive","ETS","STL+ETS","ARIMAX+COVID","ARIMAX+Both"),
  Bias  = c(db_snaive$bias, db_ets$bias, db_stlm$bias,
            db_arimax_cv$bias, db_arimax_both$bias)
)

# Accuracy — Debiased vs Original
acc_db_snaive      <- raw_acc(db_snaive$fc$mean,      valid, train, "SNaive (Debiased)")
acc_db_ets         <- raw_acc(db_ets$fc$mean,         valid, train, "ETS (Debiased)")
acc_db_stlm        <- raw_acc(db_stlm$fc$mean,        valid, train, "STL+ETS (Debiased)")
acc_db_arimax_cv   <- raw_acc(db_arimax_cv$fc$mean,   valid, train, "ARIMAX+COVID (Debiased)")
acc_db_arimax_both <- raw_acc(db_arimax_both$fc$mean, valid, train, "ARIMAX+Both (Debiased)")

# Original Accuracy for Comparison
acc_orig_snaive      <- raw_acc(fc_snaive$mean,      valid, train, "SNaive (Original)")
acc_orig_ets         <- raw_acc(fc_ets$mean,         valid, train, "ETS (Original)")
acc_orig_stlm        <- raw_acc(fc_stlm$mean,        valid, train, "STL+ETS (Original)")
acc_orig_arimax_cv   <- raw_acc(fc_arimax_cv$mean,   valid, train, "ARIMAX+COVID (Original)")
acc_orig_arimax_both <- raw_acc(fc_arimax_both$mean, valid, train, "ARIMAX+Both (Original)")

debias_comp <- rbind(
  acc_orig_snaive,   acc_db_snaive,
  acc_orig_ets,      acc_db_ets,
  acc_orig_stlm,     acc_db_stlm,
  acc_orig_arimax_cv,   acc_db_arimax_cv,
  acc_orig_arimax_both, acc_db_arimax_both
)
debias_comp$Rank.RMSE <- rank(debias_comp$RMSE)
debias_comp <- debias_comp[order(debias_comp$Rank.RMSE), ]

# Debiased Forecast Plots
save_png({
  par(mfrow = c(2, 1), mar = c(4, 5, 3, 2))
  plot(db_ets$fc, main = "ETS (Debiased) vs Validation",
       xlab = "Year", ylab = "Total Units Sold", bty = "l", lwd = 1.2)
  lines(valid, col = "firebrick", lwd = 2)
  legend("topright", legend = c("Debiased Forecast", "95% CI", "Actual"),
         col = c("steelblue","lightblue","firebrick"),
         lty = c(1,NA,1), lwd = c(1.2,NA,2),
         pch = c(NA,15,NA), pt.cex = 2, bty = "n", cex = 0.9)
  plot(db_arimax_cv$fc, main = "ARIMAX+COVID (Debiased) vs Validation",
       xlab = "Year", ylab = "Total Units Sold", bty = "l", lwd = 1.2)
  lines(valid, col = "firebrick", lwd = 2)
  legend("topright", legend = c("Debiased Forecast", "95% CI", "Actual"),
         col = c("steelblue","lightblue","firebrick"),
         lty = c(1,NA,1), lwd = c(1.2,NA,2),
         pch = c(NA,15,NA), pt.cex = 2, bty = "n", cex = 0.9)
  par(mfrow = c(1,1), mar = c(5,4,4,2)+0.1)
}, "fig01_debiased_forecasts.png", height = phd)

# Debiasing Comparison Table
flextable(debias_comp) |>
  set_caption("Table 1: Section A — Debiasing Impact on Forecast Accuracy") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ grepl("Debiased", Model), bg = "#EBF5FB") |>
  bg(i = ~ Rank.RMSE == 1, bg = "#D5F5E3") |>
  bold(i = ~ Rank.RMSE == 1) |>
  add_footer_lines("Blue: debiased versions. Bias correction = mean training residual.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table01_debiasing_comparison.docx"))


# Section B — Differencing

# First-Differenced Training Series
train.d1      <- diff(train, differences = 1)
last.train    <- as.numeric(tail(train, 1))   # anchor for back-transformation

# B1 — ETS on Differenced Series
fit_ets_d1    <- ets(train.d1)
fc_ets_d1_raw <- forecast(fit_ets_d1, h = h, level = 95)
summary(fit_ets_d1)

# Back-Transform via Cumulative Sum
fc_ets_d1_bt  <- ts(
  last.train + cumsum(as.numeric(fc_ets_d1_raw$mean)),
  start = start(valid), frequency = 12)
fc_ets_d1_lo  <- ts(
  last.train + cumsum(as.numeric(fc_ets_d1_raw$lower)),
  start = start(valid), frequency = 12)
fc_ets_d1_hi  <- ts(
  last.train + cumsum(as.numeric(fc_ets_d1_raw$upper)),
  start = start(valid), frequency = 12)

acc_ets_d1 <- raw_acc(fc_ets_d1_bt, valid, train, "ETS (Differenced)")

save_png({
  plot(vehicle.ts, col = "grey70", bty = "l", lwd = 1.2,
       xlab = "Year", ylab = "Total Units Sold",
       main = "ETS on Differenced Series — Back-Transformed vs Validation",
       xlim = c(start(vehicle.ts)[1], end(valid)[1] + 0.5))
  lines(fc_ets_d1_bt, col = "steelblue", lwd = 2)
  lines(fc_ets_d1_lo, col = "lightblue", lwd = 1, lty = 2)
  lines(fc_ets_d1_hi, col = "lightblue", lwd = 1, lty = 2)
  lines(valid, col = "firebrick", lwd = 2)
  abline(v = time(valid)[1], col = "grey40", lty = 2)
  legend("topright", legend = c("ETS(D1) Forecast","95% CI","Actual"),
         col = c("steelblue","lightblue","firebrick"),
         lty = c(1,2,1), lwd = c(2,1,2), bty = "n")
}, "fig02_ets_differenced.png")

# B2 — STL+ETS on Differenced Series
fit_stlm_d1    <- stlm(train.d1, s.window = "periodic", method = "ets")
fc_stlm_d1_raw <- forecast(fit_stlm_d1, h = h, level = 95)

fc_stlm_d1_bt  <- ts(
  last.train + cumsum(as.numeric(fc_stlm_d1_raw$mean)),
  start = start(valid), frequency = 12)

acc_stlm_d1 <- raw_acc(fc_stlm_d1_bt, valid, train, "STL+ETS (Differenced)")

save_png({
  plot(vehicle.ts, col = "grey70", bty = "l", lwd = 1.2,
       xlab = "Year", ylab = "Total Units Sold",
       main = "STL+ETS on Differenced Series — Back-Transformed vs Validation",
       xlim = c(start(vehicle.ts)[1], end(valid)[1] + 0.5))
  lines(fc_stlm_d1_bt, col = "steelblue", lwd = 2)
  lines(valid, col = "firebrick", lwd = 2)
  abline(v = time(valid)[1], col = "grey40", lty = 2)
  legend("topright", legend = c("STL+ETS(D1) Forecast","Actual"),
         col = c("steelblue","firebrick"), lty = 1, lwd = 2, bty = "n")
}, "fig03_stlm_differenced.png")

# B3 — SARIMA on Differenced Series
fit_sarima_d1    <- auto.arima(train.d1, seasonal = TRUE,
                               stepwise = FALSE, approximation = FALSE)
fc_sarima_d1_raw <- forecast(fit_sarima_d1, h = h, level = 95)
summary(fit_sarima_d1)

fc_sarima_d1_bt  <- ts(
  last.train + cumsum(as.numeric(fc_sarima_d1_raw$mean)),
  start = start(valid), frequency = 12)

acc_sarima_d1 <- raw_acc(fc_sarima_d1_bt, valid, train, "SARIMA (Differenced)")

save_png({
  plot(vehicle.ts, col = "grey70", bty = "l", lwd = 1.2,
       xlab = "Year", ylab = "Total Units Sold",
       main = "SARIMA on Differenced Series — Back-Transformed vs Validation",
       xlim = c(start(vehicle.ts)[1], end(valid)[1] + 0.5))
  lines(fc_sarima_d1_bt, col = "steelblue", lwd = 2)
  lines(valid, col = "firebrick", lwd = 2)
  abline(v = time(valid)[1], col = "grey40", lty = 2)
  legend("topright", legend = c("SARIMA(D1) Forecast","Actual"),
         col = c("steelblue","firebrick"), lty = 1, lwd = 2, bty = "n")
}, "fig04_sarima_differenced.png")

# Residual diagnostics — differenced models
save_png({
  par(mfrow = c(2,1), mar = c(4,5,3,2))
  checkresiduals(fit_ets_d1,   main = "ETS (Differenced) Residuals")
  checkresiduals(fit_sarima_d1,main = "SARIMA (Differenced) Residuals")
  par(mfrow = c(1,1), mar = c(5,4,4,2)+0.1)
}, "fig05_differenced_residuals.png", height = phd)

# Differencing comparison table
diff_comp <- rbind(
  raw_acc(fc_ets$mean,   valid, train, "ETS (Original)"),
  acc_ets_d1,
  raw_acc(fc_stlm$mean,  valid, train, "STL+ETS (Original)"),
  acc_stlm_d1,
  raw_acc(fc_sarima$mean,valid, train, "SARIMA (Original)"),
  acc_sarima_d1
)
diff_comp$Rank.RMSE <- rank(diff_comp$RMSE)
diff_comp <- diff_comp[order(diff_comp$Rank.RMSE), ]

flextable(diff_comp) |>
  set_caption("Table 2: Section B — Differencing Impact on Forecast Accuracy") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ grepl("Differenced", Model), bg = "#EBF5FB") |>
  bg(i = ~ Rank.RMSE == 1, bg = "#D5F5E3") |>
  bold(i = ~ Rank.RMSE == 1) |>
  add_footer_lines("Blue: differenced models. Back-transformed via cumsum to original scale.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table02_differencing_comparison.docx"))


# Section C — Smoothing (tsclean Pre-Processing)

train.clean <- tsclean(train)

# Compare Raw vs Cleaned Training Series
save_png({
  par(mfrow = c(2,1), mar = c(4,5,3,2))
  plot(train, col = "grey50", bty = "l", lwd = 1.2,
       xlab = "Year", ylab = "Total Units Sold",
       main = "Original vs tsclean Adjusted Training Series")
  lines(train.clean, col = "steelblue", lwd = 1.5)
  legend("topright", legend = c("Original","tsclean"),
         col = c("grey50","steelblue"), lty = 1,
         lwd = c(1.2,1.5), bty = "n")
  plot(train - train.clean, col = "firebrick", bty = "l", lwd = 1.2,
       xlab = "Year", ylab = "Adjustment (units)",
       main = "tsclean Adjustment — Original minus Cleaned")
  abline(h = 0, col = "grey60", lty = 2)
  par(mfrow = c(1,1), mar = c(5,4,4,2)+0.1)
}, "fig06_tsclean_adjustment.png", height = phd)

# C1 — ETS on Cleaned Series
fit_ets_cl    <- ets(train.clean)
fc_ets_cl     <- forecast(fit_ets_cl,  h = h, level = 95)
acc_ets_cl    <- raw_acc(fc_ets_cl$mean, valid, train, "ETS (Cleaned)")
summary(fit_ets_cl)

# C2 — STL+ETS on Cleaned Series
fit_stlm_cl   <- stlm(train.clean, s.window = "periodic", method = "ets")
fc_stlm_cl    <- forecast(fit_stlm_cl, h = h, level = 95)
acc_stlm_cl   <- raw_acc(fc_stlm_cl$mean, valid, train, "STL+ETS (Cleaned)")

# C3 — SARIMA on Cleaned Series
fit_sarima_cl <- auto.arima(train.clean, seasonal = TRUE,
                            stepwise = FALSE, approximation = FALSE)
fc_sarima_cl  <- forecast(fit_sarima_cl, h = h, level = 95)
acc_sarima_cl <- raw_acc(fc_sarima_cl$mean, valid, train, "SARIMA (Cleaned)")
summary(fit_sarima_cl)

# C4 — ARIMAX + COVID on Cleaned Series
fit_arimax_cv_cl  <- auto.arima(train.clean,
                                xreg         = as.matrix(covid_train),
                                seasonal     = TRUE,
                                stepwise     = FALSE,
                                approximation = FALSE)
fc_arimax_cv_cl   <- forecast(fit_arimax_cv_cl,
                              xreg  = as.matrix(covid_valid),
                              h     = h, level = 95)
acc_arimax_cv_cl  <- raw_acc(fc_arimax_cv_cl$mean, valid, train, "ARIMAX+COVID (Cleaned)")
summary(fit_arimax_cv_cl)

# C5 — ARIMAX + Both on Cleaned Series
fit_arimax_both_cl <- auto.arima(train.clean,
                                 xreg         = xreg_both_train,
                                 seasonal     = TRUE,
                                 stepwise     = FALSE,
                                 approximation = FALSE)
fc_arimax_both_cl  <- forecast(fit_arimax_both_cl,
                               xreg  = xreg_both_valid,
                               h     = h, level = 95)
acc_arimax_both_cl <- raw_acc(fc_arimax_both_cl$mean, valid, train, "ARIMAX+Both (Cleaned)")

# Cleaned Model Forecast Plots
save_png({
  par(mfrow = c(2,1), mar = c(4,5,3,2))
  plot(fc_sarima_cl, bty = "l", lwd = 1.2, xlab = "Year",
       ylab = "Total Units Sold",
       main = paste0("SARIMA (Cleaned: ", fit_sarima_cl, ") vs Validation"))
  lines(valid, col = "firebrick", lwd = 2)
  legend("topright", legend = c("Forecast","95% CI","Actual"),
         col = c("steelblue","lightblue","firebrick"),
         lty = c(1,NA,1), lwd = c(1.2,NA,2),
         pch = c(NA,15,NA), pt.cex = 2, bty = "n", cex = 0.9)
  plot(fc_arimax_cv_cl, bty = "l", lwd = 1.2, xlab = "Year",
       ylab = "Total Units Sold",
       main = paste0("ARIMAX+COVID (Cleaned: ", fit_arimax_cv_cl, ") vs Validation"))
  lines(valid, col = "firebrick", lwd = 2)
  legend("topright", legend = c("Forecast","95% CI","Actual"),
         col = c("steelblue","lightblue","firebrick"),
         lty = c(1,NA,1), lwd = c(1.2,NA,2),
         pch = c(NA,15,NA), pt.cex = 2, bty = "n", cex = 0.9)
  par(mfrow = c(1,1), mar = c(5,4,4,2)+0.1)
}, "fig07_cleaned_forecasts.png", height = phd)

# Residual Diagnostics — Cleaned SARIMA
save_png(
  checkresiduals(fit_sarima_cl,
                 main = paste0("SARIMA (Cleaned: ", fit_sarima_cl, ") Residuals")),
  "fig08_sarima_cleaned_residuals.png", height = phd)

# Smoothing Comparison Table
smooth_comp <- rbind(
  raw_acc(fc_ets$mean,    valid, train, "ETS (Original)"),
  acc_ets_cl,
  raw_acc(fc_stlm$mean,   valid, train, "STL+ETS (Original)"),
  acc_stlm_cl,
  raw_acc(fc_sarima$mean, valid, train, "SARIMA (Original)"),
  acc_sarima_cl,
  raw_acc(fc_arimax_cv$mean,   valid, train, "ARIMAX+COVID (Original)"),
  acc_arimax_cv_cl,
  raw_acc(fc_arimax_both$mean, valid, train, "ARIMAX+Both (Original)"),
  acc_arimax_both_cl
)
smooth_comp$Rank.RMSE <- rank(smooth_comp$RMSE)
smooth_comp <- smooth_comp[order(smooth_comp$Rank.RMSE), ]

flextable(smooth_comp) |>
  set_caption("Table 3: Section C — tsclean Smoothing Impact on Forecast Accuracy") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ grepl("Cleaned", Model), bg = "#EBF5FB") |>
  bg(i = ~ Rank.RMSE == 1, bg = "#D5F5E3") |>
  bold(i = ~ Rank.RMSE == 1) |>
  add_footer_lines("Blue: tsclean-adjusted training. Accuracy on raw validation series.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table03_smoothing_comparison.docx"))


# =============================================================================
# SECTION D: COMBINED — BEST PRE-PROCESSING STRATEGY PER MODEL
# Apply Debiasing on top of best pre-processing where beneficial
# =============================================================================

# Debias the Best Cleaned Model
best_clean_fc   <- fc_sarima_cl     # update after seeing Table 3 results
best_clean_fit  <- fit_sarima_cl
db_sarima_cl    <- debias(best_clean_fc, best_clean_fit)
acc_db_sarima_cl <- raw_acc(db_sarima_cl$fc$mean, valid, train,
                            "SARIMA (Cleaned + Debiased)")

# Debias ARIMAX+COVID Cleaned
db_arimax_cv_cl <- debias(fc_arimax_cv_cl, fit_arimax_cv_cl)
acc_db_arimax_cv_cl <- raw_acc(db_arimax_cv_cl$fc$mean, valid, train,
                               "ARIMAX+COVID (Cleaned + Debiased)")

# Full Part 5 Summary Table
part5_summary <- rbind(
  # Section A best
  acc_orig_snaive,
  acc_db_snaive,
  acc_orig_ets,
  acc_db_ets,
  acc_orig_stlm,
  acc_db_stlm,
  acc_orig_arimax_cv,
  acc_db_arimax_cv,
  # Section B best
  acc_ets_d1,
  acc_stlm_d1,
  acc_sarima_d1,
  # Section C best
  acc_sarima_cl,
  acc_arimax_cv_cl,
  acc_arimax_both_cl,
  # Section D combined
  acc_db_sarima_cl,
  acc_db_arimax_cv_cl
)

part5_summary$Rank.RMSE <- rank(part5_summary$RMSE)
part5_summary <- part5_summary[order(part5_summary$Rank.RMSE), ]

flextable(part5_summary) |>
  set_caption("Table 4: Part 5 — Full Pre-Processing Summary (All Strategies)") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ grepl("Debiased", Model),            bg = "#FEF9E7") |>
  bg(i = ~ grepl("Differenced", Model),          bg = "#EBF5FB") |>
  bg(i = ~ grepl("Cleaned", Model) &
       !grepl("Debiased", Model),                bg = "#EAFAF1") |>
  bg(i = ~ grepl("Cleaned.*Debiased", Model),    bg = "#D6EAF8") |>
  bg(i = ~ Rank.RMSE == 1,                       bg = "#D5F5E3") |>
  bold(i = ~ Rank.RMSE == 1) |>
  add_footer_lines("Yellow=debiased | Blue=diff | Green=cleaned | Dark blue=cleaned+debiased.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table04_part5_full_summary.docx"))


# Section E — Final Master Comparison (Parts 1-5 Combined)

# Combine Parts 1-4 Results with Part 5
master_all <- data.frame(
  Model = c(
    "Seasonal Naive",    "STL+ETS",           "ETS",
    "ARIMAX+Both",       "ARIMAX+COVID",       "TSLM+2008Crisis",
    "TSLM",              "ARIMA",              "TSLM+COVID",
    "TSLM+Both",         "Naive",              "SARIMA",
    "ARIMAX+2008Crisis",
    # Part 5 new entries — fill from part5_summary after running
    "ETS (Debiased)",    "STL+ETS (Debiased)", "ARIMAX+COVID (Debiased)",
    "ETS (Differenced)", "SARIMA (Differenced)",
    "SARIMA (Cleaned)",  "ARIMAX+COVID (Cleaned)",
    "SARIMA (Cleaned+Debiased)", "ARIMAX+COVID (Cleaned+Debiased)"
  ),
  Part = c(
    rep("1-4", 13),
    rep("5A", 3), rep("5B", 2), rep("5C", 2), rep("5D", 2)
  ),
  Valid.RMSE = c(
    # Parts 1-4 — from master table already computed
    acc_snaive_valid["Test set","RMSE"],
    acc_stlm_valid["Test set","RMSE"],
    acc_ets_valid["Test set","RMSE"],
    acc_arimax_both["Test set","RMSE"],
    acc_arimax_cv["Test set","RMSE"],
    acc_tslm_c08["Test set","RMSE"],
    acc_tslm_valid["Test set","RMSE"],
    acc_arima_valid["Test set","RMSE"],
    acc_tslm_cv["Test set","RMSE"],
    acc_tslm_both["Test set","RMSE"],
    acc_naive_valid["Test set","RMSE"],
    acc_sarima_valid["Test set","RMSE"],
    acc_arimax_c08["Test set","RMSE"],
    # Part 5
    acc_db_ets$RMSE,
    acc_db_stlm$RMSE,
    acc_db_arimax_cv$RMSE,
    acc_ets_d1$RMSE,
    acc_sarima_d1$RMSE,
    acc_sarima_cl$RMSE,
    acc_arimax_cv_cl$RMSE,
    acc_db_sarima_cl$RMSE,
    acc_db_arimax_cv_cl$RMSE
  ),
  Valid.MAPE = c(
    acc_snaive_valid["Test set","MAPE"],
    acc_stlm_valid["Test set","MAPE"],
    acc_ets_valid["Test set","MAPE"],
    acc_arimax_both["Test set","MAPE"],
    acc_arimax_cv["Test set","MAPE"],
    acc_tslm_c08["Test set","MAPE"],
    acc_tslm_valid["Test set","MAPE"],
    acc_arima_valid["Test set","MAPE"],
    acc_tslm_cv["Test set","MAPE"],
    acc_tslm_both["Test set","MAPE"],
    acc_naive_valid["Test set","MAPE"],
    acc_sarima_valid["Test set","MAPE"],
    acc_arimax_c08["Test set","MAPE"],
    acc_db_ets$MAPE,
    acc_db_stlm$MAPE,
    acc_db_arimax_cv$MAPE,
    acc_ets_d1$MAPE,
    acc_sarima_d1$MAPE,
    acc_sarima_cl$MAPE,
    acc_arimax_cv_cl$MAPE,
    acc_db_sarima_cl$MAPE,
    acc_db_arimax_cv_cl$MAPE
  )
)

master_all$Valid.RMSE <- round(master_all$Valid.RMSE, 2)
master_all$Valid.MAPE <- round(master_all$Valid.MAPE, 2)
master_all$Rank       <- rank(master_all$Valid.RMSE)
master_all            <- master_all[order(master_all$Rank), ]

flextable(master_all) |>
  set_caption("Table 5: FINAL Master Comparison — All Parts, All Pre-Processing Strategies") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ Part == "1-4",                  bg = "#FDFEFE") |>
  bg(i = ~ Part == "5A",                   bg = "#FEF9E7") |>
  bg(i = ~ Part == "5B",                   bg = "#EBF5FB") |>
  bg(i = ~ Part == "5C",                   bg = "#EAFAF1") |>
  bg(i = ~ Part == "5D",                   bg = "#D6EAF8") |>
  bg(i = ~ Rank == 1,                      bg = "#D5F5E3") |>
  bold(i = ~ Rank == 1) |>
  add_footer_lines("White=1-4 | Yellow=Debiased | Blue=Diff | Green=Cleaned | Dark blue=Cleaned+Debiased") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "table05_final_master_comparison.docx"))

master_all[1, c("Model","Part","Valid.RMSE","Valid.MAPE","Rank")]


# =============================================================================
# WEEK 4: Model Evaluation, Diagnostics and Final Forecasting
# Date: April 13 - April 18
# M1: Seasonal Naive | M2: SARIMA (Cleaned) | M3: ARIMAX+COVID (Cleaned)
# =============================================================================

# Output Folders — Week 4

dir.create("outputs/week4/plots",  recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/week4/tables", recursive = TRUE, showWarnings = FALSE)

plots.dir  <- "outputs/week4/plots/"
tables.dir <- "outputs/week4/tables/"



# Step 1 — Refit Final Models

# Cleaned Series (Carries from Part 5)
if (!exists("train.clean")) train.clean <- tsclean(train)
full.clean <- tsclean(full)

# M1 — Seasonal Naive
m1.train <- snaive(train.clean, h = h, level = 95)
m1.full  <- snaive(full.clean,  h = h, level = 95)

# M2 — SARIMA (Cleaned)
if (!exists("fit_sarima_cl")) {
  fit_sarima_cl <- auto.arima(train.clean, seasonal = TRUE,
                              stepwise = FALSE, approximation = FALSE)
}
m2.train <- forecast(fit_sarima_cl, h = h, level = 95)

fit_sarima_cl_full <- Arima(full.clean,
                            order    = arimaorder(fit_sarima_cl)[1:3],
                            seasonal = list(order  = arimaorder(fit_sarima_cl)[4:6],
                                            period = 12))
m2.full <- forecast(fit_sarima_cl_full, h = h, level = 95)

# M3 — ARIMAX + COVID (Cleaned)
if (!exists("fit_arimax_cv_cl")) {
  fit_arimax_cv_cl <- auto.arima(train.clean,
                                 xreg         = as.matrix(covid_train),
                                 seasonal     = TRUE,
                                 stepwise     = FALSE,
                                 approximation = FALSE)
}
m3.train <- forecast(fit_arimax_cv_cl,
                     xreg  = as.matrix(covid_valid),
                     h     = h, level = 95)

fit_arimax_cv_cl_full <- Arima(full.clean,
                               order    = arimaorder(fit_arimax_cv_cl)[1:3],
                               seasonal = list(order  = arimaorder(fit_arimax_cv_cl)[4:6],
                                               period = 12),
                               xreg = as.matrix(covid_full))
m3.full <- forecast(fit_arimax_cv_cl_full,
                    xreg  = as.matrix(covid_future),
                    h     = h, level = 95)

# Confirm Model Specifications
data.frame(
  Model = c("M1: Seasonal Naive",
            paste0("M2: ", fit_sarima_cl),
            paste0("M3: ", fit_arimax_cv_cl)),
  AIC   = c(NA,
            round(fit_sarima_cl$aic, 2),
            round(fit_arimax_cv_cl$aic, 2))
)


# Step 2 — Accuracy Metrics on Validation Set

acc.m1 <- accuracy(m1.train, valid)
acc.m2 <- accuracy(m2.train, valid)
acc.m3 <- accuracy(m3.train, valid)

acc.m1; acc.m2; acc.m3

# Accuracy Helper Functions
acc_row <- function(acc_mat, model_name) {
  data.frame(
    Model = model_name,
    ME    = round(acc_mat["Test set", "ME"],   2),
    RMSE  = round(acc_mat["Test set", "RMSE"], 2),
    MAE   = round(acc_mat["Test set", "MAE"],  2),
    MAPE  = round(acc_mat["Test set", "MAPE"], 2),
    MASE  = round(acc_mat["Test set", "MASE"], 2)
  )
}

acc_train_row <- function(acc_mat, model_name) {
  data.frame(
    Model = model_name,
    ME    = round(acc_mat["Training set", "ME"],   2),
    RMSE  = round(acc_mat["Training set", "RMSE"], 2),
    MAE   = round(acc_mat["Training set", "MAE"],  2),
    MAPE  = round(acc_mat["Training set", "MAPE"], 2),
    MASE  = round(acc_mat["Training set", "MASE"], 2)
  )
}

# Training Set Accuracy
acc_train <- rbind(
  acc_train_row(acc.m1, "M1: Seasonal Naive"),
  acc_train_row(acc.m2, "M2: SARIMA (Cleaned)"),
  acc_train_row(acc.m3, "M3: ARIMAX+COVID (Cleaned)")
)

# Validation Set Accuracy
acc_valid <- rbind(
  acc_row(acc.m1, "M1: Seasonal Naive"),
  acc_row(acc.m2, "M2: SARIMA (Cleaned)"),
  acc_row(acc.m3, "M3: ARIMAX+COVID (Cleaned)")
)
acc_valid$Rank.RMSE <- rank(acc_valid$RMSE)

# Combined Training and Validation Accuracy
acc_combined <- rbind(
  transform(acc_train, Set = "Training"),
  transform(acc_valid[, -ncol(acc_valid)], Set = "Validation")
)
acc_combined <- acc_combined[order(acc_combined$Model, acc_combined$Set), ]
acc_combined <- acc_combined[, c("Model","Set","ME","RMSE","MAE","MAPE","MASE")]

# Table W4-1 — Training Accuracy
flextable(acc_train) |>
  set_caption("Table W4-1: Final Model Accuracy — Training Set") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  add_footer_lines("Fitted on tsclean-adjusted training series (Jan 2002 – Nov 2023).") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "tableW4_01_accuracy_training.docx"))

# Table W4-2 — Validation Accuracy
flextable(acc_valid) |>
  set_caption("Table W4-2: Final Model Accuracy — Validation Set (Dec 2023 – Nov 2025, n=24)") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ Rank.RMSE == 1, bg = "#D5F5E3") |>
  bg(i = ~ Rank.RMSE == 2, bg = "#EBF5FB") |>
  bold(i = ~ Rank.RMSE == 1) |>
  add_footer_lines("Evaluated on raw validation series. M1=benchmark | M2=complex | M3=scenario.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "tableW4_02_accuracy_validation.docx"))

# Table W4-3 — Combined Training and Validation
flextable(acc_combined) |>
  set_caption("Table W4-3: Final Model Accuracy — Training and Validation Combined") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ Set == "Validation", bg = "#EBF5FB") |>
  add_footer_lines("Blue = validation set. Large train/validation gap indicates overfitting.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "tableW4_03_accuracy_combined.docx"))


# Step 3 — Residual Time Plots

# M1 — Residuals Time Plot
png(file.path(plots.dir, "figW4_01_m1_snaive_residuals_timeplot.png"),
    width = pw, height = ph, units = "in", res = res)
plot(residuals(m1.train), xlab = "Year", ylab = "Residuals (Units)",
     main = "M1: Seasonal Naive — Residuals Time Plot",
     bty = "l", lwd = 1.2, col = "steelblue")
abline(h = 0, col = "firebrick", lty = 2, lwd = 1.2)
abline(h =  2 * sd(residuals(m1.train), na.rm = TRUE),
       col = "grey50", lty = 3)
abline(h = -2 * sd(residuals(m1.train), na.rm = TRUE),
       col = "grey50", lty = 3)
legend("topright", legend = c("Residuals", "Zero line", "±2 SD"),
       col = c("steelblue","firebrick","grey50"),
       lty = c(1,2,3), lwd = c(1.2,1.2,1), bty = "n")
dev.off()

# M2 — Residuals Time Plot
png(file.path(plots.dir, "figW4_02_m2_sarima_residuals_timeplot.png"),
    width = pw, height = ph, units = "in", res = res)
plot(residuals(fit_sarima_cl), xlab = "Year", ylab = "Residuals (Units)",
     main = paste0("M2: SARIMA (Cleaned) — Residuals Time Plot\n",
                   fit_sarima_cl),
     bty = "l", lwd = 1.2, col = "steelblue")
abline(h = 0, col = "firebrick", lty = 2, lwd = 1.2)
abline(h =  2 * sd(residuals(fit_sarima_cl), na.rm = TRUE),
       col = "grey50", lty = 3)
abline(h = -2 * sd(residuals(fit_sarima_cl), na.rm = TRUE),
       col = "grey50", lty = 3)
legend("topright", legend = c("Residuals","Zero line","±2 SD"),
       col = c("steelblue","firebrick","grey50"),
       lty = c(1,2,3), lwd = c(1.2,1.2,1), bty = "n")
dev.off()

# M3 — Residuals Time Plot
png(file.path(plots.dir, "figW4_03_m3_arimax_residuals_timeplot.png"),
    width = pw, height = ph, units = "in", res = res)
plot(residuals(fit_arimax_cv_cl), xlab = "Year", ylab = "Residuals (Units)",
     main = paste0("M3: ARIMAX+COVID (Cleaned) — Residuals Time Plot\n",
                   fit_arimax_cv_cl),
     bty = "l", lwd = 1.2, col = "steelblue")
abline(h = 0, col = "firebrick", lty = 2, lwd = 1.2)
abline(h =  2 * sd(residuals(fit_arimax_cv_cl), na.rm = TRUE),
       col = "grey50", lty = 3)
abline(h = -2 * sd(residuals(fit_arimax_cv_cl), na.rm = TRUE),
       col = "grey50", lty = 3)
legend("topright", legend = c("Residuals","Zero line","±2 SD"),
       col = c("steelblue","firebrick","grey50"),
       lty = c(1,2,3), lwd = c(1.2,1.2,1), bty = "n")
dev.off()

# Three-Panel Combined Residuals Plot
png(file.path(plots.dir, "figW4_04_all_models_residuals_timeplot.png"),
    width = pw, height = pht, units = "in", res = res)
par(mfrow = c(3,1), mar = c(4,5,3,2))
for (m in list(
  list(r = residuals(m1.train),        label = "M1: Seasonal Naive"),
  list(r = residuals(fit_sarima_cl),   label = paste0("M2: SARIMA (Cleaned) — ", fit_sarima_cl)),
  list(r = residuals(fit_arimax_cv_cl),label = paste0("M3: ARIMAX+COVID (Cleaned) — ", fit_arimax_cv_cl))
)) {
  plot(m$r, xlab = "Year", ylab = "Residuals", main = m$label,
       bty = "l", lwd = 1.0, col = "steelblue")
  abline(h = 0, col = "firebrick", lty = 2)
  abline(h =  2*sd(m$r, na.rm=TRUE), col = "grey50", lty = 3)
  abline(h = -2*sd(m$r, na.rm=TRUE), col = "grey50", lty = 3)
}
par(mfrow = c(1,1), mar = c(5,4,4,2)+0.1)
dev.off()


# Step 4 — Residual ACF Plots

# M1 — Residual ACF
png(file.path(plots.dir, "figW4_05_m1_snaive_residuals_acf.png"),
    width = pw, height = ph, units = "in", res = res)
Acf(residuals(m1.train), lag.max = 36,
    main = "M1: Seasonal Naive — ACF of Residuals",
    xlab = "Lag (months)", ylab = "ACF")
dev.off()

# M2 — Residual ACF
png(file.path(plots.dir, "figW4_06_m2_sarima_residuals_acf.png"),
    width = pw, height = ph, units = "in", res = res)
Acf(residuals(fit_sarima_cl), lag.max = 36,
    main = paste0("M2: SARIMA (Cleaned) — ACF of Residuals\n", fit_sarima_cl),
    xlab = "Lag (months)", ylab = "ACF")
dev.off()

# M3 — Residual ACF
png(file.path(plots.dir, "figW4_07_m3_arimax_residuals_acf.png"),
    width = pw, height = ph, units = "in", res = res)
Acf(residuals(fit_arimax_cv_cl), lag.max = 36,
    main = paste0("M3: ARIMAX+COVID (Cleaned) — ACF of Residuals\n",
                  fit_arimax_cv_cl),
    xlab = "Lag (months)", ylab = "ACF")
dev.off()

# Three-Panel Combined ACF
png(file.path(plots.dir, "figW4_08_all_models_residuals_acf.png"),
    width = pw, height = pht, units = "in", res = res)
par(mfrow = c(3,1), mar = c(4,5,3,2))
Acf(residuals(m1.train), lag.max = 36,
    main = "M1: Seasonal Naive — ACF of Residuals")
Acf(residuals(fit_sarima_cl), lag.max = 36,
    main = paste0("M2: SARIMA (Cleaned) — ACF of Residuals"))
Acf(residuals(fit_arimax_cv_cl), lag.max = 36,
    main = paste0("M3: ARIMAX+COVID (Cleaned) — ACF of Residuals"))
par(mfrow = c(1,1), mar = c(5,4,4,2)+0.1)
dev.off()


# Step 5 — Ljung-Box Test

lb_lag <- 24

lb.m1 <- Box.test(residuals(m1.train),        lag = lb_lag, type = "Ljung-Box")
lb.m2 <- Box.test(residuals(fit_sarima_cl),   lag = lb_lag, type = "Ljung-Box")
lb.m3 <- Box.test(residuals(fit_arimax_cv_cl),lag = lb_lag, type = "Ljung-Box")

lb.m1; lb.m2; lb.m3

# Ljung-Box Results Table
lb_table <- data.frame(
  Model       = c("M1: Seasonal Naive",
                  "M2: SARIMA (Cleaned)",
                  "M3: ARIMAX+COVID (Cleaned)"),
  Test.Lag    = lb_lag,
  Chi.Squared = round(c(lb.m1$statistic, lb.m2$statistic, lb.m3$statistic), 4),
  Degrees.Freedom = lb_lag,
  p.value     = round(c(lb.m1$p.value,    lb.m2$p.value,    lb.m3$p.value),    4),
  Result      = ifelse(c(lb.m1$p.value, lb.m2$p.value, lb.m3$p.value) > 0.05,
                       "Fail to Reject H0 (White Noise)",
                       "Reject H0 (Autocorrelation Remains)")
)

flextable(lb_table) |>
  set_caption(paste0("Table W4-4: Ljung-Box Test Results (Lag = ", lb_lag, ")")) |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ p.value > 0.05, bg = "#D5F5E3") |>
  bg(i = ~ p.value <= 0.05, bg = "#FADBD8") |>
  bold(i = ~ p.value <= 0.05) |>
  add_footer_lines("H0: White noise. Green = adequate fit. Red = autocorrelation remains. Lag=24.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "tableW4_04_ljungbox_test.docx"))

# Corrected Ljung-Box — Adjusted Degrees of Freedom
lb_arima_test <- function(fit, lag = 24, model_name) {
  res   <- residuals(fit)
  arma  <- fit$arma          # c(p, q, P, Q, m, d, D)
  p <- arma[1]; q <- arma[2]
  P <- arma[3]; Q <- arma[4]
  df <- lag - p - q - P - Q  # adjusted degrees of freedom
  df <- max(df, 1)            # floor at 1
  bt <- Box.test(res, lag = lag, type = "Ljung-Box", fitdf = df)
  data.frame(
    Model           = model_name,
    Lag             = lag,
    Chi.Squared     = round(bt$statistic, 4),
    Adj.df          = df,
    p.value         = round(bt$p.value,   4),
    Result          = ifelse(bt$p.value > 0.05,
                             "Fail to Reject H0 (White Noise)",
                             "Reject H0 (Autocorrelation Remains)")
  )
}

# M1 Uses Standard Test (No ARIMA Parameters)
lb_corrected <- rbind(
  data.frame(Model = "M1: Seasonal Naive", Lag = 24,
             Chi.Squared = round(lb.m1$statistic, 4),
             Adj.df = 24,
             p.value = round(lb.m1$p.value, 4),
             Result = "Reject H0 (Autocorrelation Remains)"),
  lb_arima_test(fit_sarima_cl,    24, "M2: SARIMA (Cleaned)"),
  lb_arima_test(fit_arimax_cv_cl, 24, "M3: ARIMAX+COVID (Cleaned)")
)

flextable(lb_corrected) |>
  set_caption("Table W4-4 (Corrected): Ljung-Box Test — Adjusted Degrees of Freedom") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ p.value > 0.05,  bg = "#D5F5E3") |>
  bg(i = ~ p.value <= 0.05, bg = "#FADBD8") |>
  bold(i = ~ p.value <= 0.05) |>
  add_footer_lines("df adjusted: lag - p - q - P - Q. Standard test over-rejects for ARIMA models.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "tableW4_04b_ljungbox_corrected.docx"))

# Additional Ljung-Box at Short Lags (10 and 12)
lb_short <- rbind(
  lb_arima_test(fit_sarima_cl,    10, "M2: SARIMA (Cleaned)"),
  lb_arima_test(fit_sarima_cl,    12, "M2: SARIMA (Cleaned)"),
  lb_arima_test(fit_arimax_cv_cl, 10, "M3: ARIMAX+COVID (Cleaned)"),
  lb_arima_test(fit_arimax_cv_cl, 12, "M3: ARIMAX+COVID (Cleaned)")
)

flextable(lb_short) |>
  set_caption("Table W4-4c: Ljung-Box Test — Short Lags (10 and 12)") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ p.value > 0.05,  bg = "#D5F5E3") |>
  bg(i = ~ p.value <= 0.05, bg = "#FADBD8") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "tableW4_04c_ljungbox_short_lags.docx"))

# Residual Standard Deviation
mean_sales <- mean(as.numeric(vehicle.ts), na.rm = TRUE)

data.frame(
  Model    = c("M1: Seasonal Naive","M2: SARIMA (Cleaned)","M3: ARIMAX+COVID (Cleaned)"),
  Resid.SD = c(round(sd(residuals(m1.train),         na.rm = TRUE), 0),
               round(sd(residuals(fit_sarima_cl),    na.rm = TRUE), 0),
               round(sd(residuals(fit_arimax_cv_cl), na.rm = TRUE), 0)),
  Pct.Mean = c(round(sd(residuals(m1.train),         na.rm = TRUE) / mean_sales * 100, 2),
               round(sd(residuals(fit_sarima_cl),    na.rm = TRUE) / mean_sales * 100, 2),
               round(sd(residuals(fit_arimax_cv_cl), na.rm = TRUE) / mean_sales * 100, 2))
)

# Extended SARIMA Specification — Addressing Residual Autocorrelation

# Helper — Ljung-Box with Adjusted Degrees of Freedom
lb_summary <- function(fit, lag = 24, model_name) {
  arma <- fit$arma   # c(p, q, P, Q, m, d, D)
  df   <- max(lag - arma[1] - arma[2] - arma[3] - arma[4], 1)
  bt   <- Box.test(residuals(fit), lag = lag, type = "Ljung-Box", fitdf = df)
  data.frame(
    Model       = model_name,
    ARIMA.Order = as.character(fit),
    AIC         = round(fit$aic,        2),
    Resid.SD    = round(sd(residuals(fit), na.rm = TRUE), 0),
    LB.ChiSq    = round(bt$statistic,   4),
    LB.Adj.df   = df,
    LB.pvalue   = round(bt$p.value,     4),
    Result      = ifelse(bt$p.value > 0.05,
                         "White Noise",
                         "Autocorrelation Remains")
  )
}

# Extract Base Model Orders
p <- arimaorder(fit_sarima_cl)[1]
d <- arimaorder(fit_sarima_cl)[2]
q <- arimaorder(fit_sarima_cl)[3]
P <- arimaorder(fit_sarima_cl)[4]
D <- arimaorder(fit_sarima_cl)[5]
Q <- arimaorder(fit_sarima_cl)[6]

paste0("Base model: ARIMA(", p, ",", d, ",", q, ")(", P, ",", D, ",", Q, ")[12]")

# Extension 1 — Increment q (Non-Seasonal MA)
fit_ext_q <- Arima(train.clean,
                   order    = c(p, d, q + 1),
                   seasonal = list(order = c(P, D, Q), period = 12))

# Extension 2 — Increment Q (Seasonal MA)
fit_ext_Q <- Arima(train.clean,
                   order    = c(p, d, q),
                   seasonal = list(order = c(P, D, Q + 1), period = 12))

# Extension 3 — Increment p (Non-Seasonal AR)
fit_ext_p <- Arima(train.clean,
                   order    = c(p + 1, d, q),
                   seasonal = list(order = c(P, D, Q), period = 12))

# Extension 4 — Increment P (Seasonal AR)
fit_ext_P <- Arima(train.clean,
                   order    = c(p, d, q),
                   seasonal = list(order = c(P + 1, D, Q), period = 12))

# Compare Single Extensions vs Base Model
ext_comparison <- rbind(
  lb_summary(fit_sarima_cl, 24, "Base SARIMA (Cleaned)"),
  lb_summary(fit_ext_q,     24, paste0("SARIMA q+1: (", p, d, q+1, ")(", P, D, Q, ")")),
  lb_summary(fit_ext_Q,     24, paste0("SARIMA Q+1: (", p, d, q, ")(", P, D, Q+1, ")")),
  lb_summary(fit_ext_p,     24, paste0("SARIMA p+1: (", p+1, d, q, ")(", P, D, Q, ")")),
  lb_summary(fit_ext_P,     24, paste0("SARIMA P+1: (", p, d, q, ")(", P+1, D, Q, ")"))
)

print(ext_comparison)

# Table
flextable(ext_comparison) |>
  set_caption("Table W4-4d: Extended SARIMA Specifications — AIC and Ljung-Box Comparison") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ LB.pvalue > 0.05,  bg = "#D5F5E3") |>
  bg(i = ~ LB.pvalue <= 0.05, bg = "#FADBD8") |>
  bg(i = ~ Model == "Base SARIMA (Cleaned)", bg = "#F8F9FA") |>
  bold(i = ~ AIC == min(AIC)) |>
  add_footer_lines("Lower AIC = better fit. Bold = lowest AIC. Green = white noise achieved.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "tableW4_04d_extended_sarima_comparison.docx"))

# Select Best Extension by AIC
best_ext_aic  <- ext_comparison$AIC
best_ext_name <- ext_comparison$Model[which.min(best_ext_aic)]
data.frame(
  Best.Extension = best_ext_name,
  AIC.Improvement = round(min(ext_comparison$AIC[-1]) - ext_comparison$AIC[1], 2)
)

# ACF of Best Extension Residuals
best_ext_fit <- list(fit_ext_q, fit_ext_Q, fit_ext_p, fit_ext_P)[[
  which.min(sapply(list(fit_ext_q, fit_ext_Q, fit_ext_p, fit_ext_P), function(f) f$aic))
]]

png(file.path(plots.dir, "figW4_11_best_ext_sarima_acf.png"),
    width = pw, height = ph, units = "in", res = res)
Acf(residuals(best_ext_fit), lag.max = 36,
    main = paste0("Best Extended SARIMA — ACF of Residuals\n",
                  best_ext_name))
dev.off()

# Two-Parameter Extensions — Q+1 Combined with Other Terms

fit_ext_QP <- Arima(train.clean,
                    order    = c(p, d, q),
                    seasonal = list(order = c(P + 1, D, Q + 1), period = 12))

fit_ext_Qq <- Arima(train.clean,
                    order    = c(p, d, q + 1),
                    seasonal = list(order = c(P, D, Q + 1), period = 12))

fit_ext_QP2 <- Arima(train.clean,
                     order    = c(p, d, q),
                     seasonal = list(order = c(P, D, Q + 2), period = 12))

ext_comparison2 <- rbind(
  lb_summary(fit_sarima_cl, 24, "Base: ARIMA(3,0,0)(0,1,1)[12]"),
  lb_summary(fit_ext_Q,     24, "Best single: ARIMA(3,0,0)(0,1,2)[12]"),
  lb_summary(fit_ext_QP,    24, "Combined Q+1 P+1: ARIMA(3,0,0)(1,1,2)[12]"),
  lb_summary(fit_ext_Qq,    24, "Combined Q+1 q+1: ARIMA(3,0,1)(0,1,2)[12]"),
  lb_summary(fit_ext_QP2,   24, "Q+2: ARIMA(3,0,0)(0,1,3)[12]")
)

print(ext_comparison2)

flextable(ext_comparison2) |>
  set_caption("Table W4-4e: Extended SARIMA — Two-Parameter Extensions") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = ~ LB.pvalue > 0.05,  bg = "#D5F5E3") |>
  bg(i = ~ LB.pvalue <= 0.05, bg = "#FADBD8") |>
  bg(i = ~ Model == "Base: ARIMA(3,0,0)(0,1,1)[12]", bg = "#F8F9FA") |>
  bold(i = ~ AIC == min(AIC)) |>
  add_footer_lines("Best = lowest AIC with largest LB improvement. Green = white noise achieved.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "tableW4_04e_extended_sarima2.docx"))

# Final Confirmation — Extension Search Summary

data.frame(
  Metric = c("Chi-sq threshold (p=0.05, df=18)",
             "Current best chi-sq",
             "Remaining gap",
             "Avg reduction per parameter",
             "Parameters still needed",
             "Conclusion"),
  Value  = c(round(qchisq(0.95, 18), 2),
             42.24,
             round(42.24 - qchisq(0.95, 18), 2),
             round((59.88 - 42.24) / 2, 2),
             "~2",
             "Structural regime, not ARIMA order")
)

# ARIMA Extension Investigation — Final Summary Table
extension_summary <- data.frame(
  Stage = c(
    "Base model",
    "Best single extension",
    "Best two-parameter extension",
    "Threshold required (p=0.05)",
    "Remaining gap",
    "Avg reduction per parameter",
    "Est. parameters still needed"
  ),
  Detail = c(
    "ARIMA(3,0,0)(0,1,1)[12]",
    "ARIMA(3,0,0)(0,1,2)[12] — Q+1",
    "ARIMA(3,0,1)(0,1,2)[12] — Q+1 q+1",
    "Chi-sq < 28.87 at df=18",
    "42.24 - 28.87 = 13.37 points",
    "(59.88 - 42.24) / 2 = 8.82 per param",
    "~2 more (would overfit at n=263)"
  ),
  Chi.Squared = c(59.88, 48.18, 42.24, 28.87, 13.37, 8.82, NA),
  AIC         = c(5017.08, 5012.98, 5014.30, NA, NA, NA, NA),
  Resid.SD    = c(4906, 4815, 4806, NA, NA, NA, NA),
  Conclusion  = c(
    "Baseline — reject H0",
    "Improved — still reject H0",
    "Best achievable — still reject H0",
    "Target not reached",
    "Structural regime cause confirmed",
    "Diminishing returns confirmed",
    "Extension search closed"
  )
)

flextable(extension_summary) |>
  set_caption("Table W4-4f: ARIMA Extension Investigation — Final Summary") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = c(1, 2, 3), bg = "#FADBD8") |>
  bg(i = c(4, 5, 6, 7), bg = "#EBF5FB") |>
  bold(i = 7) |>
  add_footer_lines("Red=specifications tested. Blue=thresholds. Conclusion: structural, not ARIMA.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir,
                                "tableW4_04f_arima_extension_final_summary.docx"))

# Extension search closed — see Table W4-4f for full summary

# Update M2 to Best AIC Specification
fit_sarima_final <- Arima(full.clean,
                          order    = c(3, 0, 0),
                          seasonal = list(order = c(0, 1, 2), period = 12))

m2.full.updated <- forecast(fit_sarima_final, h = h, level = 95)

data.frame(
  Item  = c("M2 Updated To","AIC Improvement (cross-dataset artefact)","Resid SD"),
  Value = c("ARIMA(3,0,0)(0,1,2)[12]",
            round(fit_sarima_final$aic - fit_sarima_cl$aic, 2),
            round(sd(residuals(fit_sarima_final)), 0))
)

# Verify — Compare AICs on Same Dataset
fit_base_full  <- Arima(full.clean,
                        order    = c(3, 0, 0),
                        seasonal = list(order = c(0, 1, 1), period = 12))

fit_ext_Q_full <- Arima(full.clean,
                        order    = c(3, 0, 0),
                        seasonal = list(order = c(0, 1, 2), period = 12))

data.frame(
  Model    = c("Base ARIMA(3,0,0)(0,1,1)","Extended ARIMA(3,0,0)(0,1,2)","True AIC Improvement"),
  AIC      = c(round(fit_base_full$aic, 2),
               round(fit_ext_Q_full$aic, 2),
               round(fit_ext_Q_full$aic - fit_base_full$aic, 2)),
  Resid.SD = c(round(sd(residuals(fit_base_full)),  0),
               round(sd(residuals(fit_ext_Q_full)), 0),
               NA)
)

# Reforecast from Updated Full-Series Model
m2.full.final <- forecast(fit_ext_Q_full, h = h, level = 95)

# Verify Update is Sensible
data.frame(
  Version  = c("M2 Original","M2 Updated"),
  Min.Fcst = c(round(min(m2.full$mean),       0), round(min(m2.full.final$mean), 0)),
  Max.Fcst = c(round(max(m2.full$mean),       0), round(max(m2.full.final$mean), 0))
)

# Rebuild Combined Forecast Table with Updated M2
# Build month_labels here — needed before Step 7
fc_year      <- end(full.clean)[1] + (end(full.clean)[2] == 12)
fc_month     <- ifelse(end(full.clean)[2] == 12, 1, end(full.clean)[2] + 1)
fc_start     <- as.Date(paste(fc_year, sprintf("%02d", fc_month), "01", sep = "-"))
fc_months    <- seq(fc_start, by = "month", length.out = h)
month_labels <- format(fc_months, "%b %Y")

fc_wide_final <- data.frame(
  Month       = month_labels,
  M1.Forecast = format(round(as.numeric(m1.full$mean),      0), big.mark = ","),
  M1.Lo95     = format(round(as.numeric(m1.full$lower),     0), big.mark = ","),
  M1.Hi95     = format(round(as.numeric(m1.full$upper),     0), big.mark = ","),
  M2.Forecast = format(round(as.numeric(m2.full.final$mean), 0), big.mark = ","),
  M2.Lo95     = format(round(as.numeric(m2.full.final$lower),0), big.mark = ","),
  M2.Hi95     = format(round(as.numeric(m2.full.final$upper),0), big.mark = ","),
  M3.Forecast = format(round(as.numeric(m3.full$mean),      0), big.mark = ","),
  M3.Lo95     = format(round(as.numeric(m3.full$lower),     0), big.mark = ","),
  M3.Hi95     = format(round(as.numeric(m3.full$upper),     0), big.mark = ",")
)
names(fc_wide_final) <- c(
  "Month",
  "M1 Forecast", "M1 Lo95", "M1 Hi95",
  "M2 Forecast", "M2 Lo95", "M2 Hi95",
  "M3 Forecast", "M3 Lo95", "M3 Hi95"
)

flextable(fc_wide_final) |>
  set_caption(
    "Table W4-5e: Final 24-Month Forecasts — Updated M2 ARIMA(3,0,0)(0,1,2)[12]") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = seq(1, h, 2), bg = "#F8F9FA") |>
  add_header_row(
    values     = c("", "M1: Seasonal Naive",
                   "M2: SARIMA(3,0,0)(0,1,2)[12]",
                   "M3: ARIMAX+COVID (Cleaned)"),
    colwidths  = c(1, 3, 3, 3)) |>
  align(part = "header", align = "center") |>
  # Vertical dividers between model groups (after Month col, after M1 group, after M2 group)
  vline(j = c(1, 4, 7), border = fp_border(color = "#2C3E50", width = 1.5), part = "all") |>
  add_footer_lines("M2: ARIMA(0,1,1)→(0,1,2), AIC -4.10. Forecast: Dec 2025–Nov 2027.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir,
                                "tableW4_05e_final_forecasts_updated_m2.docx"))


# Final Confirmed Values for Report
data.frame(
  Item  = c("Model","AIC (full series)","AIC vs base","Resid SD","Resid SD % of mean"),
  Value = c("ARIMA(3,0,0)(0,1,2)[12]",
            round(fit_ext_Q_full$aic, 2),
            round(fit_ext_Q_full$aic - fit_base_full$aic, 2),
            round(sd(residuals(fit_ext_Q_full)), 0),
            round(sd(residuals(fit_ext_Q_full)) /
                    mean(as.numeric(vehicle.ts), na.rm = TRUE) * 100, 2))
)
# Note: 461-point AIC improvement was a cross-dataset artefact — true improvement is -4.04
# Step 6 — Final 24-Month Forecast Visualisation

# Single-Panel Overlay — All Three Models
png(file.path(plots.dir, "figW4_09_final_forecast_all_models.png"),
    width = pw, height = ph, units = "in", res = res)

# Set Plot Range
xlim_end <- end(full.clean)[1] + 3

plot(full.clean, xlab = "Year", ylab = "Total Units Sold",
     main = "Maryland Motor Vehicle Sales — 24-Month Forecast (Dec 2025 – Nov 2027)",
     bty = "l", col = "grey60", lwd = 1.2,
     xlim = c(start(full.clean)[1], xlim_end),
     ylim = c(40000, 130000))

# M2 — SARIMA Prediction Interval Band
polygon(c(time(m2.full$lower), rev(time(m2.full$upper))),
        c(as.numeric(m2.full$lower), rev(as.numeric(m2.full$upper))),
        col = rgb(0.27, 0.51, 0.71, 0.15), border = NA)

# M3 — ARIMAX Prediction Interval Band
polygon(c(time(m3.full$lower), rev(time(m3.full$upper))),
        c(as.numeric(m3.full$lower), rev(as.numeric(m3.full$upper))),
        col = rgb(0.6, 0.2, 0.2, 0.12), border = NA)

# M1 — Seasonal Naive Prediction Interval Band
polygon(c(time(m1.full$lower), rev(time(m1.full$upper))),
        c(as.numeric(m1.full$lower), rev(as.numeric(m1.full$upper))),
        col = rgb(0.1, 0.5, 0.1, 0.12), border = NA)

# Forecast Lines
lines(m1.full$mean, col = "darkgreen",  lwd = 2,   lty = 1)
lines(m2.full$mean, col = "steelblue",  lwd = 2,   lty = 1)
lines(m3.full$mean, col = "firebrick",  lwd = 2,   lty = 2)

# Forecast Origin Line
abline(v = time(full.clean)[length(full.clean)],
       col = "grey30", lty = 2, lwd = 1.2)
text(x  = time(full.clean)[length(full.clean)] + 0.05,
     y  = 125000,
     labels = "Forecast\norigin",
     col = "grey30", cex = 0.85, adj = 0)

legend("bottomleft",
       legend = c("Historical Sales",
                  "M1: Seasonal Naive (95% CI)",
                  "M2: SARIMA Cleaned (95% CI)",
                  "M3: ARIMAX+COVID Cleaned (95% CI)"),
       col    = c("grey60", "darkgreen", "steelblue", "firebrick"),
       lty    = c(1, 1, 1, 2),
       lwd    = c(1.2, 2, 2, 2),
       bty    = "n", cex = 0.9)
dev.off()

# Individual Model Panels — Validation Period Overlay
png(file.path(plots.dir, "figW4_10_final_forecast_panels.png"),
    width = pw, height = pht, units = "in", res = res)
par(mfrow = c(3,1), mar = c(4,5,3,2))

for (m in list(
  list(fc = m2.train, full_fc = m2.full, label = "M2: SARIMA (Cleaned)", col = "steelblue"),
  list(fc = m3.train, full_fc = m3.full, label = "M3: ARIMAX+COVID (Cleaned)", col = "firebrick"),
  list(fc = m1.train, full_fc = m1.full, label = "M1: Seasonal Naive", col = "darkgreen")
)) {
  plot(m$fc, xlab = "Year", ylab = "Total Units Sold",
       main = paste0(m$label, " — Validation Forecast"),
       bty = "l", lwd = 1.2)
  lines(valid, col = "black", lwd = 2)
  legend("topright",
         legend = c("Forecast","95% CI","Actual"),
         col    = c(m$col, "lightblue","black"),
         lty    = c(1,NA,1), lwd = c(1.2,NA,2),
         pch    = c(NA,15,NA), pt.cex = 2, bty = "n", cex = 0.9)
}
par(mfrow = c(1,1), mar = c(5,4,4,2)+0.1)
dev.off()

# ================================================================
# Time Series + Fitted Values + Predicted Values
# ================================================================

png(file.path(plots.dir, "figW4_RUBRIC_fitted_vs_predicted.png"), 
    width = 10, height = 5, units = "in", res = 150)

# 1. Plot the original full time series (Actuals)
plot(full.clean, xlab = "Year", ylab = "Total Units Sold", 
     main = "SARIMA: Actuals vs. Fitted vs. Predicted", 
     bty = "l", col = "black", lwd = 1.5,
     xlim = c(start(full.clean)[1], end(m2.full.final$mean)[1] + 1),
     ylim = c(40000, 130000))

# 2. Overlay the FITTED values from the training set in a different color
# (Using fitted() extracts the in-sample fitted values from the model)
lines(fitted(fit_ext_Q_full), col = "darkorange", lwd = 1.5, lty = 2)

# 3. Overlay the PREDICTED point values in a third color
lines(m2.full.final$mean, col = "steelblue", lwd = 2, lty = 1)

# Add a clean legend
legend("bottomleft", 
       legend = c("Actual Time Series", "Model Fitted Values", "Predicted Future Values"),
       col = c("black", "darkorange", "steelblue"), 
       lty = c(1, 2, 1), 
       lwd = c(1.5, 1.5, 2), 
       bty = "n")

dev.off()

# Step 7 — Table of Predicted Values

# Build Month Labels for Forecast Horizon
fc_year  <- end(full.clean)[1] + (end(full.clean)[2] == 12)
fc_month <- ifelse(end(full.clean)[2] == 12, 1, end(full.clean)[2] + 1)
fc_start <- as.Date(paste(fc_year, sprintf("%02d", fc_month), "01", sep = "-"))
fc_months    <- seq(fc_start, by = "month", length.out = h)
month_labels <- format(fc_months, "%b %Y")

# Individual Model Forecast Tables
make_fc_table <- function(fc_obj, model_label, table_num) {
  df <- data.frame(
    Month    = month_labels,
    Forecast = format(round(as.numeric(fc_obj$mean),  0), big.mark = ","),
    Lo.95    = format(round(as.numeric(fc_obj$lower), 0), big.mark = ","),
    Hi.95    = format(round(as.numeric(fc_obj$upper), 0), big.mark = ",")
  )
  names(df) <- c("Month", "Point Forecast", "Lower 95% CI", "Upper 95% CI")
  flextable(df) |>
    set_caption(paste0(table_num, ": ", model_label,
                       " — 24-Month Forecast Values (Dec 2025 – Nov 2027)")) |>
    bold(part = "header") |>
    bg(part = "header", bg = "#2C3E50") |>
    color(part = "header", color = "white") |>
    bg(i = seq(1, h, 2), bg = "#F8F9FA") |>
    add_footer_lines("Units: total monthly vehicle sales (new + used). 95% CI shown.") |>
    autofit()
}

ft.m1 <- make_fc_table(m1.full, "M1: Seasonal Naive",         "Table W4-5a")
ft.m2 <- make_fc_table(m2.full, "M2: SARIMA (Cleaned)",       "Table W4-5b")
ft.m3 <- make_fc_table(m3.full, "M3: ARIMAX+COVID (Cleaned)", "Table W4-5c")

ft.m1; ft.m2; ft.m3

save_as_docx(ft.m1, path = file.path(tables.dir, "tableW4_05a_forecast_values_snaive.docx"))
save_as_docx(ft.m2, path = file.path(tables.dir, "tableW4_05b_forecast_values_sarima.docx"))
save_as_docx(ft.m3, path = file.path(tables.dir, "tableW4_05c_forecast_values_arimax.docx"))

# Combined Wide-Format Forecast Table
fc_wide <- data.frame(
  Month          = month_labels,
  M1.Forecast    = format(round(as.numeric(m1.full$mean),  0), big.mark = ","),
  M1.Lo95        = format(round(as.numeric(m1.full$lower), 0), big.mark = ","),
  M1.Hi95        = format(round(as.numeric(m1.full$upper), 0), big.mark = ","),
  M2.Forecast    = format(round(as.numeric(m2.full$mean),  0), big.mark = ","),
  M2.Lo95        = format(round(as.numeric(m2.full$lower), 0), big.mark = ","),
  M2.Hi95        = format(round(as.numeric(m2.full$upper), 0), big.mark = ","),
  M3.Forecast    = format(round(as.numeric(m3.full$mean),  0), big.mark = ","),
  M3.Lo95        = format(round(as.numeric(m3.full$lower), 0), big.mark = ","),
  M3.Hi95        = format(round(as.numeric(m3.full$upper), 0), big.mark = ",")
)
names(fc_wide) <- c(
  "Month",
  "M1 Forecast", "M1 Lo95", "M1 Hi95",
  "M2 Forecast", "M2 Lo95", "M2 Hi95",
  "M3 Forecast", "M3 Lo95", "M3 Hi95"
)

flextable(fc_wide) |>
  set_caption("Table W4-5d: All Models — 24-Month Forecast Values Combined (Dec 2025 – Nov 2027)") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  bg(i = seq(1, h, 2), bg = "#F8F9FA") |>
  add_header_row(
    values = c("", "M1: Seasonal Naive", "M2: SARIMA (Cleaned)", "M3: ARIMAX+COVID (Cleaned)"),
    colwidths = c(1, 3, 3, 3)) |>
  align(part = "header", align = "center") |>
  add_footer_lines("M1=benchmark | M2=complex | M3=scenario. 95% CI shown.") |>
  autofit() |>
  save_as_docx(path = file.path(tables.dir, "tableW4_05d_forecast_values_combined.docx"))


# Step 8 — Figure and Table Index

index_figs <- data.frame(
  Figure = c(
    "figW4_01", "figW4_02", "figW4_03", "figW4_04",
    "figW4_05", "figW4_06", "figW4_07", "figW4_08",
    "figW4_09", "figW4_10"
  ),
  Description = c(
    "M1 Seasonal Naive — Residuals Time Plot",
    "M2 SARIMA (Cleaned) — Residuals Time Plot",
    "M3 ARIMAX+COVID (Cleaned) — Residuals Time Plot",
    "All Models — Residuals Time Plot (3-panel)",
    "M1 Seasonal Naive — ACF of Residuals",
    "M2 SARIMA (Cleaned) — ACF of Residuals",
    "M3 ARIMAX+COVID (Cleaned) — ACF of Residuals",
    "All Models — ACF of Residuals (3-panel)",
    "Final Forecast — All Three Models Overlaid (24-Month)",
    "Final Forecast — Individual Model Panels with Validation Overlay"
  )
)

index_tabs <- data.frame(
  Table = c(
    "W4-1", "W4-2", "W4-3", "W4-4",
    "W4-5a", "W4-5b", "W4-5c", "W4-5d"
  ),
  Description = c(
    "Final Model Accuracy — Training Set",
    "Final Model Accuracy — Validation Set",
    "Final Model Accuracy — Training and Validation Combined",
    "Ljung-Box Test Results (Lag = 24)",
    "M1: Seasonal Naive — 24-Month Forecast Values",
    "M2: SARIMA (Cleaned) — 24-Month Forecast Values",
    "M3: ARIMAX+COVID (Cleaned) — 24-Month Forecast Values",
    "All Models — 24-Month Forecast Values Combined"
  )
)

ft.fig.index <- flextable(index_figs) |>
  set_caption("Week 4 — Figure Index") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  autofit()

ft.tab.index <- flextable(index_tabs) |>
  set_caption("Week 4 — Table Index") |>
  bold(part = "header") |>
  bg(part = "header", bg = "#2C3E50") |>
  color(part = "header", color = "white") |>
  autofit()

ft.fig.index; ft.tab.index

save_as_docx(ft.fig.index, path = file.path(tables.dir, "tableW4_index_figures.docx"))
save_as_docx(ft.tab.index, path = file.path(tables.dir, "tableW4_index_tables.docx"))


# Completion Summary

data.frame(
  Model       = c("M1: Seasonal Naive",
                  paste0("M2: ", fit_sarima_cl),
                  paste0("M3: ", fit_arimax_cv_cl)),
  Valid.MAPE  = c(round(acc.m1["Test set","MAPE"], 2),
                  round(acc.m2["Test set","MAPE"], 2),
                  round(acc.m3["Test set","MAPE"], 2)),
  LB.p.value  = c(round(lb.m1$p.value, 4),
                  round(lb.m2$p.value, 4),
                  round(lb.m3$p.value, 4))
)
