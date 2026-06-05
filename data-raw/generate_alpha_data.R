# data_raw/generate_alpha_data.R
# Generate synthetic dataset for Alpha 101 with OHLCV, VWAP, industry, market cap, and adjusted close.

if (!requireNamespace("data.table", quietly = TRUE)) install.packages("data.table")
if (!requireNamespace("zoo", quietly = TRUE)) install.packages("zoo")
library(data.table)
library(zoo)

set.seed(123)
n_stocks <- 50
n_days <- 500
start_date <- "2010-01-01"

# Date sequence (weekdays only)
all_dates <- seq.Date(as.Date(start_date), by = "day", length.out = n_days * 2)
all_dates <- all_dates[!weekdays(all_dates) %in% c("Saturday", "Sunday")]
all_dates <- all_dates[seq_len(n_days)]
n_days <- length(all_dates)

# Stock codes
codes <- paste0("STK", sprintf("%04d", 1:n_stocks))

# Expand grid
dt <- CJ(code = codes, date = all_dates)
setorder(dt, code, date)

# 1. Generate unadjusted close prices (random walk)
dt[, close := {
  ret <- rnorm(n_days, mean = 0.0002, sd = 0.02)
  ret <- ret + 0.1 * c(0, ret[-n_days]) # small autocorrelation
  100 * cumprod(1 + ret)
}, by = code]

# 2. Daily volatility (from close returns)
dt[, daily_vol := {
  lret <- c(NA, diff(log(close)))
  vol <- rollapply(lret, 20, sd, fill = NA, align = "right")
  vol[is.na(vol)] <- 0.02
  vol
}, by = code]

# 3. Generate open, high, low based on close
dt[, open := close * exp(rnorm(.N, mean = 0, sd = daily_vol / 2))]
dt[, high := pmax(open, close) * (1 + abs(rnorm(.N, mean = 0, sd = daily_vol / 3)))]
dt[, low := pmin(open, close) * (1 - abs(rnorm(.N, mean = 0, sd = daily_vol / 3)))]

# Clean up inconsistencies
dt[, `:=`(
  high = ifelse(high < low, low * 1.001, high),
  low  = ifelse(low > high, high * 0.999, low),
  open = ifelse(is.na(open), close, open)
)]

# 4. Volume and VWAP
dt[, volume := rlnorm(.N, meanlog = log(1e6), sdlog = 1.2)]
dt[, vwap := (open + high + low + close) / 4 + rnorm(.N, sd = 0.3)]

# 5. Generate adjusted column (close * random cumulative adjustment factor)
# Simulate splits/dividends every ~100 days
dt[, adj_factor := 1.0]
set.seed(123) # ensure reproducibility of adjustment events
for (stk in unique(dt$code)) {
  idx <- which(dt$code == stk)
  n <- length(idx)
  # Random adjustment events (approx every 100 days)
  event_days <- sort(sample(1:n, size = max(1, floor(n / 100)), replace = FALSE))
  # Random adjustment factors between 0.9 and 1.1
  factors <- runif(length(event_days), 0.9, 1.1)
  cum_factor <- rep(1.0, n)
  last <- 1
  for (i in seq_along(event_days)) {
    cum_factor[event_days[i]:n] <- last * factors[i]
    last <- last * factors[i]
  }
  dt$adj_factor[idx] <- cum_factor
}
dt[, adjusted := close * adj_factor]

# 6. Industry classification and market cap
dt[, IndClass := sample(paste0("Sector", LETTERS[1:5]), .N, replace = TRUE)]
dt[, cap := rlnorm(.N, meanlog = log(5e9), sdlog = 1.0)]

# 7. Final dataset (exclude returns, adv20, and intermediate columns)
alpha_sim_data <- dt[, .(code, date, open, high, low, close, volume, vwap, adjusted, IndClass, cap)]
alpha_sim_data <- as.data.frame(alpha_sim_data)

# 8. Save to data/
if (!dir.exists("data")) dir.create("data", showWarnings = FALSE)
save(alpha_sim_data, file = "data/alpha_sim_data.rda", compress = "xz", version = 2)

message(paste(
  "Dataset saved to data/alpha_sim_data.rda with",
  nrow(alpha_sim_data), "rows and",
  ncol(alpha_sim_data), "columns."
))
