# eAlpha101

[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)

**eAlpha101** is an R package for computing the 101 quantitative Alpha factors introduced by WorldQuant. It leverages high‑performance backends (`eTTR`, `xts`, `data.table`) to support multi‑asset factor generation (stocks, futures, etc.). The outputs are fully compatible with **eFactor** for downstream tasks like IC analysis, quantile grouping, and long‑short portfolio backtesting.

## Key Features

- **101 Formulaic Alphas** – Direct translation of the original paper.
- **Fast computation** – Accelerated by `data.table`, `eTTR`, and `xts`.
- **Multi‑asset support** – Works with stocks, futures, and other instruments.
- **Seamless integration** – Outputs ready for IC calculation, quantile portfolios, and long‑short analysis via `eFactor`.

## Installation

```r
# Install from GitHub (if not yet on CRAN)
remotes::install_github("dengyishuo/eAlpha101")
```

## Quick Example

```r
library(eAlpha101)

# Load sample data (OHLCV + VWAP)
data(alpha_sim_data)

# Add adv_20 (20-day average dollar volume)
data <- adv(alpha_sim_data, n = 20)

# Compute Alpha #001
result <- add_alpha001(data, close_col = "adjusted", returns_col = "returns")

head(result$alpha001)
```

## Requirements

* R >= 3.5.0
* Packages: data.table, xts, eTTR, zoo (automatically installed)

## License

MIT © [Your Name/Org]
