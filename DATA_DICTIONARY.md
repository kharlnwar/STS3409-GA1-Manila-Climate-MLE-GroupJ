# Manila climate data dictionary

The source files cover 1 January 1950 through 31 December 2009. Each file contains 21,915 daily values for a single variable, averaged over the Manila study area. All three series use the same calendar. The cleaned table has 65,745 rows and 21,915 distinct dates.

## Data source

[NASA Giovanni](https://giovanni.gsfc.nasa.gov/giovanni/) generated the area-averaged time series from [GLDAS](https://ldas.gsfc.nasa.gov/gldas), product `GLDAS_CLSM025_D` version 2.0 at 0.25° resolution. The requested rectangle extended from 120.75°E to 121.25°E and 14.35°N to 14.85°N. The source metadata reports data bounds of 120.875–121.125°E and 14.375–14.625°N. These values describe regional gridded model output. Treat the results as historical area averages.

The filenames are shortened. The original NASA file contents are unchanged. Each CSV contains a metadata header, reproduction URL, fill value and a table beginning with `time`. The first column records the UTC calendar date. The second column holds one of the following fields, with surrounding spaces trimmed.

| Local file | Raw header | Meaning | Daily value used by the app |
|---|---|---|---|
| [rainfall_rate.csv](rainfall_rate.csv) | `mean_GLDAS_CLSM025_D_2_0_Rainf_f_tavg` | Mean precipitation rate in kg m⁻² s⁻¹ | Multiply by 86,400 seconds per day to obtain mm/day |
| [air_temperature.csv](air_temperature.csv) | `GLDAS_CLSM025_D_2_0_Tair_f_tavg` | Mean near-surface air temperature in K | Subtract 273.15 to obtain °C |
| [wind_speed.csv](wind_speed.csv) | `GLDAS_CLSM025_D_2_0_Wind_f_tavg` | Mean near-surface wind speed in m/s | Retain m/s |

## Cleaned daily measurements

Run `source("clean_data.R")` followed by `daily <- clean_data(write_files = TRUE)` to create `manila_daily.csv` and `quality_report_local.csv`. The app applies the same conversions in memory. The importer reads only the three named inputs, so generated results can remain alongside the originals.

| Field | R type | Meaning |
|---|---|---|
| `Date` | Date | ISO date in YYYY-MM-DD format. Together with Variable it identifies a measurement. |
| `Variable` | character | One of `Air temperature (degrees C)`, `Daily precipitation (mm/day)` and `Wind speed (m/s)`. |
| `Value` | numeric | Daily value in the unit named in Variable. Rainfall and wind are nonnegative. |

The importer reads the header after the metadata, parses dates and ignores rows without valid dates. It maps empty or invalid measurements, fill values such as −9999, non-finite numbers and implausibly large sentinels to missing values. It collapses matching duplicates for the same field and day, preferring a recorded value over a missing one. Conflicting duplicates stop the import. The cleaning script verifies unique date and variable pairs, full date coverage, nonnegative rainfall and wind speed, and finite measurements before writing outputs. No values are imputed.

| Series | Valid days | Missing dates | Zero days | Mean |
|---|---:|---:|---:|---:|
| Air temperature | 21,915 | 0 | 0 | 26.800 °C |
| Daily precipitation | 21,915 | 0 | 7,091 | 7.670 mm/day |
| Wind speed | 21,915 | 0 | 0 | 5.627 m/s |

## From days to statistical samples

The explorer uses the selected days. The model uses complete season-years within the date filter. For wet seasons (June–November) and full years, `BlockYear` matches the calendar year. For dry seasons (December–May), December takes the following year's label. Over the full record, 60 complete wet seasons and 59 complete dry seasons are available.

A zero is an observed dry day. Positive rainfall models estimate amounts conditional on rainfall being greater than zero. For the full wet-season example, 10,980 days enter the complete blocks, 2,030 are zero and 8,950 enter the positive-amount fit. The all-day CDF combines the estimated zero fraction with the fitted positive CDF.

## Statistical results

**Download results** creates `manila_mle_results.csv` with a row for each estimated parameter. The export dictionary below describes each field. `Parent_days` is the number of days in complete blocks and `N` is the number used to fit the distribution. A confidence level of 0.95 means 95%. The model-based standard error is `SE`. Whole-season estimates use the `Block.` prefix. Check `Bootstrap.status` before interpreting blank bootstrap fields.

| Distribution | Parameter units |
|---|---|
| Normal | mu and sigma use the observation unit |
| Gamma | shape is dimensionless and rate is the reciprocal of the observation unit |
| Weibull | shape is dimensionless and scale uses the observation unit |
| Exponential | rate is the reciprocal of the observation unit |

Compare log-likelihood, AIC and BIC only across models fitted to identical observations and units.

### Results export dictionary

| Field | Type | Unit | Definition |
|---|---|---|---|
| `Parameter` | string | name | Normal uses mu and sigma. Gamma uses shape and rate. Weibull uses shape and scale. Exponential uses rate. |
| `Estimate` | double | parameter | Maximum likelihood estimate. See the unit conventions in DATA_DICTIONARY.md. |
| `SE` | double | parameter | Model-based standard error from inverse expected Fisher information. |
| `Wald.lower` | double | parameter | Lower endpoint of the symmetric Wald interval. |
| `Wald.upper` | double | parameter | Upper endpoint of the symmetric Wald interval. |
| `Profile.lower` | double | parameter | Lower profile likelihood endpoint. Blank if the root cannot be bracketed. |
| `Profile.upper` | double | parameter | Upper profile likelihood endpoint. Blank if the root cannot be bracketed. |
| `Variable` | string | label | Daily climate variable fitted, including units. |
| `Units` | string | physical unit | deg C, mm/day or m/s. Applies to observations. |
| `Distribution` | string | family | Normal, Gamma, Weibull or Exponential. |
| `Season` | string | scope | wet = June-November, dry = December-May, all = January-December. |
| `Start` | date | date | Inclusive start of the requested filter before complete-block selection. |
| `End` | date | date | Inclusive end of the requested filter before complete-block selection. |
| `Complete_blocks` | integer | blocks | Full season-years or calendar years used in estimation. |
| `Parent_days` | integer | days | Days in complete blocks before any positive-value filtering. |
| `N` | integer | days | Daily observations actually used in the fitted likelihood. |
| `Excluded_days` | integer | days | Parent_days minus N. Excludes any losses before complete-block selection from this count. |
| `Positive_only_enabled` | logical | TRUE/FALSE | Checkbox setting. Normal keeps all parent days even if checked. |
| `Zero_fraction` | double | proportion | Share of parent days equal to zero before fitting, between 0 and 1. |
| `LogLikelihood` | double | natural log | Sum of fitted log densities for N observations. |
| `AIC` | double | criterion | 2k - 2 log-likelihood. Compare only the same observations and units. |
| `BIC` | double | criterion | k log(N) - 2 log-likelihood. k is the number of parameters. |
| `Confidence` | double | proportion | Nominal confidence level, for example 0.95 for 95 percent. |
| `Source` | string | product | NASA Giovanni GLDAS_CLSM025_D v2.0. |
| `Country` | string | name | Philippines. |
| `StudyArea` | string | name | Manila area as defined by the Giovanni bounding box. |
| `Block.SE` | double | parameter | Standard deviation of the successful season-year bootstrap estimates. |
| `Block.lower` | double | parameter | Lower bootstrap percentile endpoint. |
| `Block.upper` | double | parameter | Upper bootstrap percentile endpoint. |
| `Block.SE.over.iid.SE` | double | ratio | Block.SE divided by SE. |
| `Bootstrap.B` | integer | resamples | Number of resamples requested in the matching run. |
| `Bootstrap.Seed` | integer | seed | Reproducible random seed of the matching bootstrap run. |
| `Bootstrap.Successes` | integer | fits | Successful bootstrap fits. |
| `Bootstrap.Failures` | integer | fits | Failed bootstrap fits. |
| `Bootstrap.Zero.lower` | double | proportion | Lower percentile bound for the zero-rainfall fraction, available for precipitation only. |
| `Bootstrap.Zero.upper` | double | proportion | Upper percentile bound for the zero-rainfall fraction, available for precipitation only. |
| `Bootstrap.status` | string | run state | Not run, Current run, Unavailable with reason, or intervals withheld after too few successful fits. |

## Optional quality report dictionary

One row describes each climate series. Dates cover the full source record.

| Field | Type | Unit | Definition |
|---|---|---|---|
| `Variable` | string | label | Name and unit of the series reviewed. |
| `Start` | date | UTC day | First available date. |
| `End` | date | UTC day | Last available date. |
| `Rows` | integer | measurements | Rows for this variable after merging. |
| `Missing_dates` | integer | days | Dates absent from the inclusive 1950-01-01 to 2009-12-31 calendar. |
| `Invalid_values` | integer | measurements | Missing or non-finite measurements. |
| `Zero_days` | integer | days | Count of exactly zero measurements. |
| `Minimum` | double | per Variable | Smallest valid daily measurement. |
| `Mean` | double | per Variable | Arithmetic mean of valid daily measurements. |
| `Maximum` | double | per Variable | Largest valid daily measurement. |
