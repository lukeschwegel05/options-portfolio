# 02_transform.R ----------------------------------------------------------
# TRANSFORM + LOAD: turn raw prices into a monthly option-writing trade log.
#
# Strategy rules (applied to every ticker, every month, every OTM level):
#   * Entry  = first trading day of the month, Exit = first trading day of next month
#   * Covered call: own 100 shares at S0, sell a call with strike K = S0 * (1 + otm)
#       return = (min(S1, K) - S0 + premium) / S0
#   * Cash-secured put: hold cash K, sell a put with strike K = S0 * (1 - otm)
#       return = (premium - max(K - S1, 0) + interest on K) / K
#   * Premium = Black-Scholes price using
#       sigma = trailing 63-trading-day realized volatility (known at entry, no lookahead)
#       r     = 3-month T-bill rate on the entry date
#   * Benchmark = buying and holding the stock for the same month
# Output (loaded into the Shiny app): app/data/trades.rds, app/data/companies.csv,
#                                     app/data/vix_monthly.csv
# Run from the project root:  Rscript data-raw/02_transform.R

library(dplyr)
library(readr)
library(tidyr)
library(lubridate)

companies <- read_csv("data-raw/raw/companies.csv", show_col_types = FALSE)
prices    <- read_csv("data-raw/raw/prices.csv",    show_col_types = FALSE)
vix       <- read_csv("data-raw/raw/vix.csv",       show_col_types = FALSE) |> rename(vix = value)
tbill     <- read_csv("data-raw/raw/tbill.csv",     show_col_types = FALSE) |> rename(tbill = value)

# Black-Scholes option prices (no dividends; adjusted prices already include them)
bs_price <- function(S, K, T, r, sigma, type) {
  d1 <- (log(S / K) + (r + sigma^2 / 2) * T) / (sigma * sqrt(T))
  d2 <- d1 - sigma * sqrt(T)
  ifelse(type == "call",
         S * pnorm(d1) - K * exp(-r * T) * pnorm(d2),
         K * exp(-r * T) * pnorm(-d2) - S * pnorm(-d1))
}

# Daily log returns and trailing 63-day annualized volatility
daily <- prices |>
  arrange(ticker, date) |>
  group_by(ticker) |>
  mutate(
    log_ret = log(adjclose / lag(adjclose)),
    vol63   = sqrt(252) * sapply(seq_along(log_ret), function(i)
      if (i < 64) NA_real_ else sd(log_ret[(i - 62):i]))
  ) |>
  ungroup()

# One row per ticker-month: entry on first trading day, exit on next month's first day
monthly <- daily |>
  mutate(month = floor_date(date, "month")) |>
  group_by(ticker, month) |>
  slice_min(date, n = 1) |>
  ungroup() |>
  arrange(ticker, month) |>
  group_by(ticker) |>
  mutate(exit_date = lead(date), S1 = lead(adjclose)) |>
  ungroup() |>
  rename(entry_date = date, S0 = adjclose, sigma = vol63) |>
  filter(!is.na(S1), !is.na(sigma), month >= as.Date("2015-01-01")) |>
  select(ticker, month, entry_date, exit_date, S0, S1, sigma)

# Attach the most recent VIX and T-bill values known on the entry date
fill_last <- function(df, key) {
  df |> filter(!is.na(.data[[key]])) |> arrange(date)
}
vix_f   <- fill_last(vix, "vix")
tbill_f <- fill_last(tbill, "tbill")
monthly <- monthly |>
  mutate(
    vix   = vix_f$vix[findInterval(entry_date, vix_f$date)],
    r     = tbill_f$tbill[findInterval(entry_date, tbill_f$date)] / 100,
    T     = as.numeric(exit_date - entry_date) / 365
  )

# Expand to every strategy x OTM level (0% to 10% in 1% steps)
trades <- monthly |>
  crossing(strategy = c("Covered Call", "Cash-Secured Put"), otm_pct = 0:10) |>
  mutate(
    type    = ifelse(strategy == "Covered Call", "call", "put"),
    K       = ifelse(type == "call", S0 * (1 + otm_pct / 100), S0 * (1 - otm_pct / 100)),
    premium = bs_price(S0, K, T, r, sigma, type),
    capital = ifelse(type == "call", S0, K),
    premium_yield = premium / capital,
    assigned = ifelse(type == "call", S1 > K, S1 < K),
    strat_ret = ifelse(
      type == "call",
      (pmin(S1, K) - S0 + premium) / S0,
      (premium - pmax(K - S1, 0) + K * (exp(r * T) - 1)) / K
    ),
    hold_ret = S1 / S0 - 1
  ) |>
  left_join(companies |> select(ticker, company, sector), by = "ticker") |>
  select(ticker, company, sector, strategy, otm_pct, month, entry_date, exit_date,
         S0, S1, K, sigma, vix, r, premium, premium_yield, assigned, strat_ret, hold_ret) |>
  arrange(ticker, strategy, otm_pct, month)

# LOAD: save compact files the dashboard reads at startup
saveRDS(trades, "app/data/trades.rds", compress = "xz")
write_csv(companies, "app/data/companies.csv")
vix |>
  filter(!is.na(vix), date >= as.Date("2015-01-01")) |>
  mutate(month = floor_date(date, "month")) |>
  group_by(month) |>
  summarise(vix = mean(vix), .groups = "drop") |>
  write_csv("app/data/vix_monthly.csv")

message("Trades: ", nrow(trades), " rows | months: ", n_distinct(trades$month),
        " (", min(trades$month), " to ", max(trades$month), ")")
