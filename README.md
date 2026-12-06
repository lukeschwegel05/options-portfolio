# Selling Options: Income or Illusion?

STAT 440 Final Portfolio (undergraduate: Shiny dashboard + Quarto slides), Luke Schwegel.

Backtests two option-writing strategies, **covered calls** and **cash-secured puts**, on 25 large US
stocks from Jan 2015 to Sep 2026, and compares them with simply buying and holding the stock.

## Reproduce

The slides and app read `trades.rds` and `companies.csv` straight from this public repo
(`raw.githubusercontent.com/.../app/data/`), so they run on any computer with no local files.
To rebuild the data from scratch:

```r
# from this folder
source("data-raw/01_extract.R")    # Extract: Yahoo Finance prices, FRED VIX + T-bill
source("data-raw/02_transform.R")  # Transform + Load: builds app/data/trades.rds
shiny::runApp("app")               # Dashboard
quarto::quarto_render("slides/slides.qmd")  # Slides
```

## Publish

Everything is done from RStudio, following the course video.

1. **Connect RStudio to shinyapps.io (one time):** Tools → Global Options → Publishing →
   Connect → ShinyApps.io, then paste the token and secret from the shinyapps.io Tokens page.
   If it fails, reinstall rlang with `install.packages("rlang")`, restart R, and try again.
2. **Dashboard → shinyapps.io:** open `app/app.R`, click **Run App**, then click the blue
   **Publish** button. Live at: <https://clickd-stat440.shinyapps.io/options-dashboard/>
3. **Slides → RPubs:** open `slides/slides.qmd`, click **Render**, then **Publish** → **RPubs**.
   Give it a title and description, then click Continue. Live at: <https://rpubs.com/lukes123/1481072>
   Also on Posit Connect Cloud (the host the written instructions name):
   <https://01a24d8b-f172-a96a-7fcd-514d88e65a34.share.connect.posit.cloud/>
4. **Check** each URL in an incognito window, so you know it works without being logged in.
5. **Canvas:** submit each URL on the "Website URL" tab with a comment saying which product it is,
   and upload `app/app.R` and `slides/slides.qmd`.

## Data sources
- Yahoo Finance chart API: daily adjusted prices
- Federal Reserve Bank of St. Louis (FRED): `VIXCLS`, `DTB3`
- Company headquarters: company filings / websites
