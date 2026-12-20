# Manila Climate Analytics

**STS3409 · Computational Statistics · Group Assignment 1**

This R Shiny dashboard explores daily temperature, precipitation and wind speed in the Manila area, Philippines. The three NASA Giovanni GLDAS series cover 1950–2009, with 21,915 days per variable. The app fits distributions by maximum likelihood and compares uncertainty estimates across seasons.

## Run locally

1. Extract the ZIP into an empty directory. Keep all nine files together with their original names.
2. In RStudio, select **Session → Set Working Directory → Choose Directory** and choose the directory that contains both `ui.R` and `server.R`.
3. Use a current version of R (at least 4.0). Run the following commands in the R console. Installing packages requires an internet connection.

```r
install.packages(c("shiny", "plotly", "htmlwidgets"))
shiny::runApp(".")
```

Once the packages are installed, only `shiny::runApp(".")` is needed from that directory. The app loads and cleans all three CSVs automatically. If the app reports a missing file, check `list.files()` against the table below.

## Repository contents

| File | Purpose |
|---|---|
| [ui.R](ui.R) | Shiny interface, embedded styling, controls and tab layout |
| [server.R](server.R) | Likelihood functions, score equations, Fisher information, confidence intervals, seasonal analysis, diagnostics, charts and results download |
| [clean_data.R](clean_data.R) | Reads NASA metadata, converts units and checks dates, duplicates and values |
| [air_temperature.csv](air_temperature.csv) | Mean near-surface air temperature in kelvin |
| [rainfall_rate.csv](rainfall_rate.csv) | Mean total precipitation rate in kg m⁻² s⁻¹ |
| [wind_speed.csv](wind_speed.csv) | Mean near-surface wind speed in m/s |
| [DATA_DICTIONARY.md](DATA_DICTIONARY.md) | Source, fields, units, cleaning rules and results definitions |
| [DESCRIPTION](DESCRIPTION) | R and package dependencies |
| [README.md](README.md) | Setup instructions and a reproducible example |

## Check the analysis

Select **Daily precipitation**, the full 1950–2009 range, the **wet season** (June–November), **Gamma** and positive-only fitting. The 60 complete wet seasons contain 10,980 days. After separating 2,030 zero days, the fit uses 8,950 positive observations. The estimated shape is approximately 0.6202 and the rate is 0.04580.

In **Inference**, compare the 95% Wald and profile likelihood intervals. To examine dependence, run the season-year bootstrap with 999 resamples and seed 3409. In **Diagnostics**, compare the fitted and empirical distributions, inspect the Q–Q plot and examine residuals over time. Compare AIC or BIC only for models fitted to identical observations and units.

The data describe area averages. The daily means cannot establish extreme temperatures or peak gusts. Restricting attention to a season can reduce seasonal mixing, but days within it may remain correlated. Whole-season resampling retains that sequence and assumes that separate season-years are approximately independent and comparable. See **Methods & source** for references.

## Optional data check

Run the following commands from the same directory to reproduce the daily table and quality report outside Shiny.

```r
source("clean_data.R")
daily <- clean_data(write_files = TRUE)
```

This writes `manila_daily.csv` and `quality_report_local.csv`. Both are generated outputs. The dashboard needs only the nine files listed above.
