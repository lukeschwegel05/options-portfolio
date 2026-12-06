# 01_extract.R ------------------------------------------------------------
# EXTRACT: download raw data from public sources.
#   * Daily adjusted stock prices for 25 large US companies (Yahoo Finance)
#   * CBOE Volatility Index, VIXCLS (FRED, St. Louis Fed)
#   * 3-month Treasury bill rate, DTB3 (FRED) -> risk-free rate
# Run from the project root:  Rscript data-raw/01_extract.R

library(jsonlite)
library(readr)
library(dplyr)

dir.create("data-raw/raw", showWarnings = FALSE)

# Company list: ticker, name, sector, headquarters city + approximate coordinates
companies <- tribble(
  ~ticker, ~company,                ~sector,                  ~hq_city,              ~lat,    ~lng,
  "AAPL",  "Apple",                 "Technology",             "Cupertino, CA",       37.3349, -122.0090,
  "MSFT",  "Microsoft",             "Technology",             "Redmond, WA",         47.6396, -122.1284,
  "NVDA",  "NVIDIA",                "Technology",             "Santa Clara, CA",     37.3707, -121.9638,
  "INTC",  "Intel",                 "Technology",             "Santa Clara, CA",     37.3875, -121.9637,
  "GOOGL", "Alphabet",              "Communication",          "Mountain View, CA",   37.4220, -122.0841,
  "META",  "Meta Platforms",        "Communication",          "Menlo Park, CA",      37.4848, -122.1484,
  "DIS",   "Walt Disney",           "Communication",          "Burbank, CA",         34.1561, -118.3260,
  "AMZN",  "Amazon",                "Consumer Discretionary", "Seattle, WA",         47.6223, -122.3366,
  "TSLA",  "Tesla",                 "Consumer Discretionary", "Austin, TX",          30.2218,  -97.6189,
  "HD",    "Home Depot",            "Consumer Discretionary", "Atlanta, GA",         33.8653,  -84.4797,
  "MCD",   "McDonald's",            "Consumer Discretionary", "Chicago, IL",         41.8836,  -87.6526,
  "NKE",   "Nike",                  "Consumer Discretionary", "Beaverton, OR",       45.5085, -122.8282,
  "KO",    "Coca-Cola",             "Consumer Staples",       "Atlanta, GA",         33.7713,  -84.3966,
  "PG",    "Procter & Gamble",      "Consumer Staples",       "Cincinnati, OH",      39.1006,  -84.5072,
  "WMT",   "Walmart",               "Consumer Staples",       "Bentonville, AR",     36.3644,  -94.2129,
  "JPM",   "JPMorgan Chase",        "Financials",             "New York, NY",        40.7557,  -73.9753,
  "BAC",   "Bank of America",       "Financials",             "Charlotte, NC",       35.2271,  -80.8431,
  "WFC",   "Wells Fargo",           "Financials",             "San Francisco, CA",   37.7929, -122.4010,
  "JNJ",   "Johnson & Johnson",     "Health Care",            "New Brunswick, NJ",   40.4985,  -74.4420,
  "PFE",   "Pfizer",                "Health Care",            "New York, NY",        40.7505,  -73.9934,
  "UNH",   "UnitedHealth Group",    "Health Care",            "Minnetonka, MN",      44.9077,  -93.4469,
  "XOM",   "ExxonMobil",            "Energy",                 "Spring, TX",          30.0980,  -95.4170,
  "CVX",   "Chevron",               "Energy",                 "Houston, TX",         29.7604,  -95.3698,
  "BA",    "Boeing",                "Industrials",            "Arlington, VA",       38.8583,  -77.0510,
  "CAT",   "Caterpillar",           "Industrials",            "Irving, TX",          32.8998,  -96.9800
)
write_csv(companies, "data-raw/raw/companies.csv")

# Yahoo Finance chart API (daily bars, split- and dividend-adjusted close)
start <- as.numeric(as.POSIXct("2014-09-01", tz = "UTC"))
end   <- as.numeric(as.POSIXct("2026-11-01", tz = "UTC"))

fetch_yahoo <- function(ticker) {
  url <- sprintf(
    "https://query1.finance.yahoo.com/v8/finance/chart/%s?period1=%d&period2=%d&interval=1d&events=div,split",
    ticker, start, end
  )
  dest <- file.path("data-raw/raw", paste0(ticker, ".json"))
  download.file(url, dest, quiet = TRUE, headers = c("User-Agent" = "Mozilla/5.0"))
  res <- fromJSON(dest)$chart$result
  q <- res$indicators$quote[[1]]
  tibble(
    ticker   = ticker,
    date     = as.Date(as.POSIXct(res$timestamp[[1]], origin = "1970-01-01", tz = "America/New_York")),
    close    = q$close[[1]],
    adjclose = res$indicators$adjclose[[1]]$adjclose[[1]]
  )
}

prices <- bind_rows(lapply(companies$ticker, function(tk) {
  message("Downloading ", tk)
  Sys.sleep(1)  # be polite to the API
  fetch_yahoo(tk)
})) |>
  filter(!is.na(adjclose))
write_csv(prices, "data-raw/raw/prices.csv")

# FRED series (no API key needed for the CSV endpoint)
fetch_fred <- function(id) {
  dest <- tempfile(fileext = ".csv")
  download.file(sprintf("https://fred.stlouisfed.org/graph/fredgraph.csv?id=%s", id),
                dest, quiet = TRUE, method = "curl")
  read_csv(dest, na = c("", "."), show_col_types = FALSE) |>
    rename(date = observation_date, value = all_of(id))
}
write_csv(fetch_fred("VIXCLS"), "data-raw/raw/vix.csv")
write_csv(fetch_fred("DTB3"),   "data-raw/raw/tbill.csv")

message("Done: ", nrow(prices), " price rows for ", n_distinct(prices$ticker), " tickers")
