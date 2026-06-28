# Financial Contagion Analysis — European Stock Markets

An R implementation of the **Forbes & Rigobon (2002)** bias-corrected correlation test, used to detect financial contagion between European stock markets during two major crises: COVID-19 and the Russia-Ukraine War.

## What it does

A naive comparison of correlations across crisis and non-crisis periods is misleading — correlations mechanically increase when volatility rises, even without true contagion. This analysis corrects for that bias and tests whether the *adjusted* correlation increase is statistically significant, which is the proper definition of contagion.

The test covers all six pairwise combinations of four markets across four time periods:

| Period | Date range |
|---|---|
| Pre-COVID | up to Jan 2020 |
| COVID crisis | Jan 2020 – Jun 2020 |
| Pre-War | Jun 2020 – Feb 24, 2022 |
| War crisis | Feb 24, 2022 onwards |

## Markets

| Index | Country | Ticker (Stooq) |
|---|---|---|
| OMXC25 | Denmark | `^omxc25_d` |
| DAX | Germany | `^dax_d` |
| ATH General Index | Greece | `^ath_d` |
| WIG20 | Poland | `wig20_d` |

## Data

Download daily closing prices from [Stooq.pl](https://stooq.pl):

1. Go to [stooq.pl](https://stooq.pl) and search for each index
2. Download historical daily data as CSV
3. Place all four files in the same directory as the script

## Methodology

The Forbes & Rigobon bias-corrected correlation adjusts the raw Pearson correlation for the increase in variance during a crisis:

```
rho_adjusted = rho / sqrt(1 + delta * (1 - rho²))
```

where `delta` is the relative change in variance between the pre-crisis and crisis period. The t-statistic then tests whether the adjusted crisis correlation significantly exceeds the adjusted pre-crisis correlation (one-sided test at 5% significance).

## Requirements

```r
install.packages(c("readr", "dplyr", "tidyr", "ggplot2", "openxlsx"))
```

## Running the analysis

```r
source("contagion_analysis.R")
```

Outputs:
- Console: t-statistics and contagion verdict for each pair and crisis
- `correlations_by_period.png` — bar chart of raw correlations across all periods
- `contagion_results.xlsx` — full results table

## Key concepts demonstrated

- Forbes & Rigobon (2002) contagion testing methodology
- Bias correction for heteroskedasticity in correlation analysis
- Financial time series processing in R
- Multi-period comparative analysis across two distinct crises

## Reference

Forbes, K. J., & Rigobon, R. (2002). *No contagion, only interdependence: Measuring stock market comovements.* The Journal of Finance, 57(5), 2223–2261.
