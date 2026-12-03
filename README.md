# Forecasting Victoria Retail Turnover Using SARIMA Models

Final project for **MATH1318 Time Series Analysis** (Assignment 3). The project fits seasonal ARIMA (SARIMA) models to monthly retail turnover in Victoria, Australia, and forecasts the next 10 months.

## Table of Contents

- [Overview](#overview)
- [Data](#data)
- [Method](#method)
- [Result](#result)
- [Requirements](#requirements)
- [How to Run](#how-to-run)
- [Project Structure](#project-structure)
- [Authors](#authors)
- [License](#license)

## Overview

The research question of the report is:

> What is the most suitable SARIMA model for forecasting Victoria monthly retail turnover for the next 10 months?

Retail turnover is expected to show strong annual seasonality (for example, the end-of-year Christmas peak), which is why SARIMA modelling is used.

## Data

- **File:** `Turnover_Victoria_Total_Industry.csv`
- **Source:** Australian Bureau of Statistics, *Retail Trade, Australia* (as stated in the final report).
- **Coverage:** 120 monthly observations, January 2015 to December 2024. The file has no missing values.

| Column | Type | Description |
|---|---|---|
| `Series` | text | Month label in `Mon-YYYY` format (for example `Jan-2015`) |
| `Retail_Turnover` | numeric | Monthly retail turnover for Victoria, total industry |

The observed values range from 5283.1 (Feb-2015) to 12079.3 (Dec-2024). The file starts with a UTF-8 byte order mark, which `readr::read_csv` handles.

## Method

The analysis follows these steps (see the report for details and outputs). This is a group project; **Kieu Hoang Anh was mainly responsible for steps 7, 8 and 9.**

1. Data preparation and summary statistics.
2. Exploratory time series analysis and lag-1 / lag-2 plots.
3. Stationarity and normality checks (ACF/PACF, ADF and PP tests, Shapiro-Wilk test).
4. Box-Cox and log transformation checks.
5. Seasonal and first differencing, and preliminary SARIMA identification.
6. EACF and BIC search for ARMA orders.
7. **(Kieu Hoang Anh)** Estimation of candidate SARIMA models with ML, CSS and CSS-ML, and model comparison (AIC, BIC, accuracy measures).
8. **(Kieu Hoang Anh)** Overfitting exploration, coefficient tests and residual diagnostics.
9. **(Kieu Hoang Anh)** A 10-month forecast with the final model.

## Result

The report selects **SARIMA(5,1,4)x(0,1,1)[12]** as the final model and uses it to forecast January to October 2025. The forecast table (with 80% and 95% intervals) and plots are produced when the report is rendered; see the report files listed below.

## Requirements

- R (version not specified in the project files)
- R packages used by the code: `dplyr`, `magrittr`, `readr`, `tidyverse`, `tidyr`, `ggplot2`, `knitr`, `TSA`, `fUnitRoots`, `lmtest`, `tseries`, `forecast`, `FitAR`
- To render the R Markdown report: `rmarkdown` (the report uses `html_document` output)

Install the packages from R:

```r
install.packages(c("dplyr", "magrittr", "readr", "tidyverse", "tidyr", "ggplot2",
                   "knitr", "rmarkdown", "TSA", "fUnitRoots", "lmtest",
                   "tseries", "forecast", "FitAR"))
```

## How to Run

**Analysis script.** Open `TS_A3_code-2.R` in R or RStudio, set the working directory to the folder that contains `Turnover_Victoria_Total_Industry.csv`, and run the script. It reads the CSV with a relative path.

**R Markdown report.** `VIC_Retail_Turnover_Final_Report.Rmd` currently reads the data from an absolute path on the original author's machine:

```r
read_csv("~/Desktop/Time Series Ana/Asm 3/Turnover_Victoria_Total_Industry.csv")
```

Change this line to `read_csv("Turnover_Victoria_Total_Industry.csv")`, then render the report from the project folder:

```r
rmarkdown::render("VIC_Retail_Turnover_Final_Report.Rmd")
```

## Project Structure

```text
.
├── README.md
├── LICENSE
├── .gitignore
├── Turnover_Victoria_Total_Industry.csv                      # monthly data, Jan-2015 to Dec-2024
├── TS_A3_code-2.R                                            # analysis script
├── VIC_Retail_Turnover_Final_Report.Rmd                      # R Markdown source of the report
├── VIC_Retail_Turnover_Final_Report.html                     # rendered HTML report
├── MATH1318_VIC_TurnoverRetail_final report.docx             # final report (Word)
└── Forecasting Victoria Retail Turnover Using SARIMA Models.pdf  # PDF report (dated 26 May 2026)
```

## Authors

Group members listed on the final report:

- Cao Tho Truong Dat
- Nguyen Viet Long
- Kieu Hoang Anh

Each member's contribution is listed as one third in the report.

**Kieu Hoang Anh** (repository owner) was mainly responsible for Method steps 7, 8 and 9: estimating and comparing the candidate SARIMA models, the overfitting exploration with coefficient tests and residual diagnostics, and the 10-month forecast.

## License

This project is released under the [MIT License](LICENSE). The data file comes from the Australian Bureau of Statistics; check the source's own terms before reusing it.
