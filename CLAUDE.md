# CLAUDE.md — AI Assistant Guide for Black-Scholes

## Project Overview

This repository implements the **Black-Scholes option pricing model** in R. It is an educational/financial engineering project that:

- Fetches live and historical stock data (Apple/AAPL) via the `quantmod` package
- Calculates annualized stock volatility from log returns
- Prices European-style **call and put options** using the Black-Scholes closed-form formula
- Generates financial charts (bar, candlestick, MACD, Bollinger Bands)

**Language:** R
**License:** GNU GPL v3
**Domain:** Financial Engineering / Quantitative Finance

---

## Repository Structure

```
Black-Scholes/
├── Black-Scholes.R   # Single source file — all logic lives here
├── README.md         # Minimal description (Spanish: "Option Pricing - Call and Put")
├── LICENSE           # GNU General Public License v3
└── CLAUDE.md         # This file
```

There are no subdirectories, no package config files, no build system, and no test suite.

---

## Source File: `Black-Scholes.R`

The entire implementation is a single 55-line R script. It runs sequentially (not as a package or module). Sections:

| Lines | Purpose |
|-------|---------|
| 1–6   | Install and load `quantmod` |
| 8–20  | Fetch AAPL quote and OHLCV data via `getSymbols()` |
| 22–28 | Compute daily/weekly/monthly/log returns |
| 30–34 | Generate financial charts (`barChart`, `candleChart`, MACD, Bollinger Bands) |
| 36–42 | Calculate annualized volatility (two equivalent methods) |
| 44–55 | Define and call `blackscholes()` function |

### The `blackscholes()` Function

```r
blackscholes <- function(S, X, r, T, sigma) {
  price <- c(2)
  d1 <- (log(S/X) + (r + sigma^2/2)*T) / (sigma*sqrt(T))
  d2 <- d1 - sigma*sqrt(T)
  price[1] <- S*pnorm(d1) - X*exp(-r*T)*pnorm(d2)       # Call price
  price[2] <- X*exp(-r*T)*pnorm(-d2) - S*pnorm(-d1)     # Put price
  price
}
```

**Parameters:**

| Parameter | Meaning | Example |
|-----------|---------|---------|
| `S` | Current stock price | `150` |
| `X` | Strike price | `160` |
| `r` | Risk-free interest rate (annualized) | `0.05` (5%) |
| `T` | Time to expiration in years | `1` |
| `sigma` | Volatility (annualized) | `vol` (computed from returns) |

**Returns:** A numeric vector of length 2 — `price[1]` = call value, `price[2]` = put value.

---

## Dependencies

| Package | Source | Usage |
|---------|--------|-------|
| `quantmod` | CRAN | Data download, return calculations, charting |

Base R functions used: `pnorm()`, `log()`, `exp()`, `sd()`, `sqrt()`, `lag()`.

**No `renv.lock`, `DESCRIPTION`, or `requirements` file exists.** Run `install.packages('quantmod')` before sourcing the script.

---

## Running the Code

This is a script, not a package. Run it interactively in R or RStudio:

```r
source("Black-Scholes.R")
```

Or step through sections manually in the R console. The script requires an internet connection to fetch live AAPL data from Yahoo Finance via `quantmod::getSymbols()`.

**Note:** The `install.packages('quantmod')` call on line 5 will prompt for a CRAN mirror on first run. Comment it out after initial installation.

---

## Key Conventions

- **Style:** No strict style guide enforced. The code uses both camelCase (`dAAPL`, `dailyReturn`) and lowercase single-word names (`vol`, `ret`).
- **Comments:** Section headers use `#` repeated on a full line for visual separation. Inline comments are sparse.
- **Commented-out code:** Line 18 shows an alternate `getSymbols()` call with date filtering left as a reference — this pattern is intentional.
- **Vector initialization:** `price <- c(2)` creates a numeric vector of length 1 with value `2`; it is then overwritten by index assignment. This is idiomatic but non-obvious — do not "fix" it.
- **Language:** The README and code comments mix English and Spanish. Maintain existing language in the file you are editing.

---

## What Does Not Exist (Do Not Assume)

- No test suite — there are no `testthat`, `RUnit`, or other test files.
- No CI/CD pipeline — no `.github/`, `.travis.yml`, or similar.
- No R package structure — no `DESCRIPTION`, `NAMESPACE`, or `R/` directory.
- No `renv` or `packrat` lockfile — dependency versions are not pinned.
- No configuration or environment files.

---

## Development Workflow

Since there is no build system, the workflow is straightforward:

1. Edit `Black-Scholes.R` directly.
2. Test changes by sourcing the file in an R session: `source("Black-Scholes.R")`.
3. Verify `blackscholes()` returns plausible option prices (call > 0, put > 0 for reasonable inputs).
4. Commit changes with descriptive messages.

### Adding New Features

When extending the script:
- Keep new functions self-contained and documented with inline comments.
- If adding more ticker symbols, follow the existing `getSymbols()` / `dailyReturn()` pattern.
- If extracting into a package, create a standard R package structure (`R/`, `DESCRIPTION`, `NAMESPACE`) in a new directory rather than modifying this script.

---

## Mathematical Background

The Black-Scholes formulas implemented here assume:
- European-style options (exercisable only at expiry)
- Constant volatility and risk-free rate
- No dividends
- Log-normal distribution of stock returns

**d1** and **d2** are intermediate values derived from the standard Black-Scholes PDE solution. `pnorm()` is the standard normal CDF (Φ), not a custom function.

---

## Git History

```
75b7194  Create Black-Scholes.R
a7b04e2  Initial commit
```

Active branch for AI development: `claude/claude-md-mm16o7h5c8r7ujmw-QYqsW`
