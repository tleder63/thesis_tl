# Monetary Policy Shocks and U.S. Housing Sector Equity Prices

Replication code and data for the bachelor thesis analyzing the effect of
monetary policy surprises on market-based expectations of U.S. housing
sector value, using a high-frequency event study around FOMC announcements.

## Overview

The analysis estimates the response of housing sector ETF abnormal returns
to monetary policy surprises (Bauer & Swanson, 2023) across 141 FOMC
announcements from May 2006 to December 2023. ETFs analyzed: ITB
(homebuilders), XHB (housing supply chain), and VNQ (REITs), with the
S&P 500 as the market benchmark and VIX as a control.

`thesis_analysis.R` is the full analysis pipeline. It:

- loads and cleans the Bauer-Swanson monetary policy surprise series
- downloads ETF and index price data from Yahoo Finance
- computes daily log returns and market-adjusted abnormal returns
- merges shocks with returns on FOMC announcement dates
- runs all regression specifications with HC1 robust standard errors
- produces the scatter and time-series figures
- saves the full workspace for reproducibility

## Requirements

- R (version 4.3 or later)
- R packages: `quantmod`, `readxl`, `dplyr`, `lubridate`, `ggplot2`,
  `sandwich`, `lmtest`, `broom`, `stargazer`, `tidyr`, `scales`

Install with:

```r
install.packages(c("quantmod", "readxl", "dplyr", "lubridate", "ggplot2",
                    "sandwich", "lmtest", "broom", "stargazer", "tidyr",
                    "scales"))
```

## How to reproduce

1. Clone or download this repository.
2. Open R with the working directory set to the repository root (all file
   paths in the script are relative to this folder).
3. Run the analysis:

```r
source("thesis_analysis.R")
```

The script downloads price data live from Yahoo Finance via
`quantmod::getSymbols`, so an internet connection is required on first run.
The monetary policy surprise data is included in `data/`.

A saved workspace (`data/thesis_workspace.RData`) is included so the exact
dataset and results behind the thesis can be loaded directly without
re-downloading price data, which may change over time:

```r
load("data/thesis_workspace.RData")
```

## Files

- `thesis_analysis.R` — full analysis pipeline
- `data/monetary-policy-surprises-data.xlsx` — Bauer-Swanson surprise series
- `data/thesis_workspace.RData` — saved workspace with all results
- `output/` — generated figures

## Data source

Monetary policy surprises: Bauer, M. D., & Swanson, E. T. (2023). "An
Alternative Explanation for the 'Fed Information Effect'." *American
Economic Review*. Surprise series from the "FOMC (update 2023)" sheet.

ETF and index prices: Yahoo Finance (retrieved via `quantmod`).
