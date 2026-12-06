# Selling Options: Income or Illusion? ------------------------------------
# Interactive Shiny dashboard: backtests two option-WRITING strategies
# (covered calls and cash-secured puts) on 25 large US stocks, Jan 2015 - Sep 2026.
# Data are built by data-raw/01_extract.R and data-raw/02_transform.R.
# Author: Luke Schwegel

library(shiny)
library(bslib)
library(dplyr)
library(DT)
library(plotly)
library(leaflet)

# ---- Data ----------------------------------------------------------------
# Read from the public GitHub repo (reproducible anywhere); fall back to the local copy
data_url <- "https://raw.githubusercontent.com/lukeschwegel05/options-portfolio/main/app/data/"
load_data <- function(read, file) {
  tryCatch(read(paste0(data_url, file)), error = function(e) read(file.path("data", file)))
}
read_rds <- function(f) {
  if (startsWith(f, "http")) {
    tmp <- tempfile(fileext = ".rds")
    download.file(f, tmp, mode = "wb", quiet = TRUE)
    f <- tmp
  }
  readRDS(f)
}
trades    <- load_data(read_rds, "trades.rds")
companies <- load_data(read.csv, "companies.csv")

sectors   <- sort(unique(companies$sector))
min_month <- min(trades$month)
max_month <- max(trades$month)

# ---- Helpers -------------------------------------------------------------
pct <- function(x, digits = 1) sprintf(paste0("%.", digits, "f%%"), 100 * x)

cagr <- function(r) if (length(r) == 0) NA_real_ else prod(1 + r)^(12 / length(r)) - 1

max_drawdown <- function(r) {
  wealth <- cumprod(1 + r)
  min(wealth / cummax(wealth) - 1)
}

# Equal-weight portfolio: average the selected stocks' returns each month
portfolio <- function(df) {
  df |>
    group_by(month) |>
    summarise(strat = mean(strat_ret), hold = mean(hold_ret),
              premium = mean(premium_yield), assigned = mean(assigned),
              vix = first(vix), .groups = "drop") |>
    arrange(month) |>
    mutate(strat_wealth = 10000 * cumprod(1 + strat),
           hold_wealth  = 10000 * cumprod(1 + hold))
}

col_strat <- "#2a6fdb"
col_hold  <- "#9aa5b1"

# ---- UI ------------------------------------------------------------------
ui <- page_navbar(
  title = "Selling Options: Income or Illusion?",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = col_strat,
                   base_font = font_google("Inter")),
  fillable = FALSE,

  sidebar = sidebar(
    width = 300,
    radioButtons("strategy", "Strategy",
                 choices = c("Covered Call", "Cash-Secured Put")),
    sliderInput("otm", "Strike distance from price (% out of the money)",
                min = 0, max = 10, value = 5, step = 1, post = "%"),
    checkboxGroupInput("sectors", "Sectors", choices = sectors, selected = sectors),
    selectizeInput("tickers", "Stocks (type to search)", choices = NULL,
                   multiple = TRUE,
                   options = list(placeholder = "All stocks in selected sectors")),
    dateRangeInput("dates", "Date range", start = min_month, end = max_month,
                   min = min_month, max = max_month, format = "M yyyy",
                   startview = "year"),
    helpText("Each month, sell one 1-month option per stock. ",
             "Portfolio = equal-weight average of the selected stocks.")
  ),

  # -- Overview --
  nav_panel(
    "Overview",
    p(class = "lead mt-2",
      "Option sellers collect a premium up front, and most months the option expires ",
      "worthless and they keep it. This dashboard asks whether that steady income ",
      "actually beats simply owning the stock, and what it costs in a crash."),
    layout_column_wrap(
      width = 1 / 5, fill = FALSE,
      value_box("Strategy growth / yr", textOutput("vb_strat_cagr"), theme = "primary"),
      value_box("Buy & hold growth / yr", textOutput("vb_hold_cagr"), theme = "secondary"),
      value_box("Months with a profit", textOutput("vb_win")),
      value_box("Avg premium per month", textOutput("vb_prem")),
      value_box("Worst month", textOutput("vb_worst"), theme = "danger")
    ),
    card(
      card_header("Growth of $10,000: selling options vs. holding the stock"),
      plotlyOutput("equity_plot", height = "420px"),
      card_footer(uiOutput("equity_summary"))
    )
  ),

  # -- Data Explorer --
  nav_panel(
    "Data Explorer",
    card(
      card_header("Stock leaderboard (click a column to sort)"),
      DTOutput("leaderboard", fill = FALSE),
      card_footer(uiOutput("leaderboard_summary"))
    ),
    card(
      card_header("Trade log: every simulated option sale (use the search box or the column filters)"),
      DTOutput("trade_table", fill = FALSE)
    )
  ),

  # -- Results / Findings --
  nav_panel(
    "Results/Findings",
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Fear pays: monthly premium collected vs. the VIX"),
        plotlyOutput("vix_plot", height = "380px"),
        card_footer(uiOutput("vix_summary"))
      ),
      card(
        card_header("The trade-off: strike distance vs. growth and win rate"),
        plotlyOutput("otm_plot", height = "380px"),
        card_footer(uiOutput("otm_summary"))
      )
    ),
    card(
      card_header("Where the companies are: strategy minus buy-and-hold growth per year"),
      leafletOutput("map", height = "460px"),
      card_footer("Blue = selling options beat holding the stock; red = it lagged. ",
                  "Circle size = average monthly premium. Click a circle for details.")
    )
  ),

  # -- About --
  nav_panel(
    "About the Project",
    card(
      card_body(
        h4("Question"),
        p("Writing (selling) options is often marketed as a way to earn steady income from stocks. ",
          "Is that income real, who wins, and what are the risks?"),
        h4("Data sources"),
        tags$ul(
          tags$li("Daily split- and dividend-adjusted prices for 25 large US companies: Yahoo Finance chart API."),
          tags$li("CBOE Volatility Index (VIXCLS): Federal Reserve Bank of St. Louis, FRED."),
          tags$li("3-Month Treasury Bill rate (DTB3), used as the risk-free rate: FRED."),
          tags$li("Company headquarters locations: company filings and websites (approximate coordinates).")
        ),
        h4("Method"),
        tags$ul(
          tags$li("On the first trading day of each month (Jan 2015 to Sep 2026), sell one 1-month option per stock, held until the first trading day of the next month."),
          tags$li(strong("Covered call:"), " own the stock and sell a call with strike = price x (1 + distance). Upside above the strike is given away."),
          tags$li(strong("Cash-secured put:"), " hold cash equal to the strike and sell a put with strike = price x (1 - distance). The cash earns the T-bill rate."),
          tags$li("Option premiums come from the Black-Scholes formula using each stock's trailing 63-day realized volatility, which is known on the entry date, so there is no lookahead."),
          tags$li("Benchmark: buying and holding the same stock for the same month. Portfolios are equal-weight averages of the selected stocks.")
        ),
        h4("Limitations"),
        tags$ul(
          tags$li("Premiums are modeled, not quoted market prices. Real implied volatility is usually above realized volatility, so actual premiums would often be somewhat higher."),
          tags$li("No commissions, bid-ask spreads, taxes, or early assignment."),
          tags$li("All 25 companies are large and still exist today (survivorship bias), so buy-and-hold looks better than it would have in real time.")
        ),
        h4("Author"),
        p("Luke Schwegel. Built with R: shiny, bslib, dplyr, DT, plotly, leaflet.")
      )
    )
  )
)

# ---- Server --------------------------------------------------------------
server <- function(input, output, session) {

  # Stocks available given the sector checkboxes
  observeEvent(input$sectors, {
    avail <- companies |> filter(sector %in% input$sectors) |> arrange(ticker)
    choices <- setNames(avail$ticker, paste0(avail$ticker, " - ", avail$company))
    keep <- intersect(isolate(input$tickers), avail$ticker)
    updateSelectizeInput(session, "tickers", choices = choices, selected = keep, server = TRUE)
  }, ignoreNULL = FALSE)

  selected_tickers <- reactive({
    avail <- companies$ticker[companies$sector %in% input$sectors]
    if (length(input$tickers)) intersect(input$tickers, avail) else avail
  })

  # All OTM levels for the selection (used by the trade-off plot)
  base_data <- reactive({
    req(input$dates)
    trades |>
      filter(strategy == input$strategy,
             ticker %in% selected_tickers(),
             month >= input$dates[1], month <= input$dates[2])
  })

  filtered <- reactive({
    d <- base_data() |> filter(otm_pct == input$otm)
    validate(need(nrow(d) > 0, "No data for this selection. Pick at least one sector or stock."))
    d
  })

  port <- reactive(portfolio(filtered()))

  # -- Value boxes --
  output$vb_strat_cagr <- renderText(pct(cagr(port()$strat)))
  output$vb_hold_cagr  <- renderText(pct(cagr(port()$hold)))
  output$vb_win        <- renderText(pct(mean(port()$strat > 0), 0))
  output$vb_prem       <- renderText(pct(mean(port()$premium), 2))
  output$vb_worst      <- renderText(pct(min(port()$strat)))

  # -- Plot 1: equity curve --
  output$equity_plot <- renderPlotly({
    p <- port()
    plot_ly(p, x = ~month) |>
      add_lines(y = ~strat_wealth, name = input$strategy,
                line = list(color = col_strat, width = 2.5),
                hovertemplate = "%{x|%b %Y}<br>$%{y:,.0f}<extra>Strategy</extra>") |>
      add_lines(y = ~hold_wealth, name = "Buy & hold",
                line = list(color = col_hold, width = 2),
                hovertemplate = "%{x|%b %Y}<br>$%{y:,.0f}<extra>Buy & hold</extra>") |>
      layout(yaxis = list(title = "Portfolio value", tickprefix = "$", separatethousands = TRUE),
             xaxis = list(title = ""), hovermode = "x unified",
             legend = list(orientation = "h", y = 1.08))
  })

  output$equity_summary <- renderUI({
    p <- port()
    s <- cagr(p$strat); h <- cagr(p$hold)
    dd_s <- max_drawdown(p$strat); dd_h <- max_drawdown(p$hold)
    vol_s <- sd(p$strat) * sqrt(12); vol_h <- sd(p$hold) * sqrt(12)
    verdict <- if (s > h) "beat" else "trailed"
    HTML(sprintf(
      "Over %d months across %d stock(s), selling %d%% out-of-the-money %ss <b>%s</b> buy-and-hold:
       <b>%s</b> vs. <b>%s</b> per year, ending at <b>$%s</b> vs. <b>$%s</b>.
       Volatility was %s vs. %s, and the worst peak-to-trough drop was %s vs. %s.",
      nrow(p), length(unique(filtered()$ticker)), input$otm,
      tolower(input$strategy),
      verdict, pct(s), pct(h),
      format(round(tail(p$strat_wealth, 1)), big.mark = ","),
      format(round(tail(p$hold_wealth, 1)), big.mark = ","),
      pct(vol_s), pct(vol_h), pct(dd_s), pct(dd_h)))
  })

  # -- Table 1: leaderboard --
  leaderboard <- reactive({
    filtered() |>
      group_by(Ticker = ticker, Company = company, Sector = sector) |>
      summarise(
        `Strategy / yr`   = cagr(strat_ret),
        `Buy & hold / yr` = cagr(hold_ret),
        `Win rate`        = mean(strat_ret > 0),
        `Assigned`        = mean(assigned),
        `Avg premium`     = mean(premium_yield),
        `Worst month`     = min(strat_ret),
        .groups = "drop") |>
      mutate(`Edge / yr` = `Strategy / yr` - `Buy & hold / yr`) |>
      arrange(desc(`Edge / yr`))
  })

  output$leaderboard <- renderDT({
    datatable(leaderboard(), rownames = FALSE, filter = "top", fillContainer = FALSE,
              options = list(pageLength = 10, scrollX = TRUE)) |>
      formatPercentage(4:10, 1) |>
      formatStyle("Edge / yr", color = styleInterval(0, c("#c0392b", "#1e7e34")),
                  fontWeight = "bold")
  })

  output$leaderboard_summary <- renderUI({
    lb <- leaderboard()
    HTML(sprintf(
      "Selling options beat holding the stock for <b>%d of %d</b> stocks. Biggest winner: <b>%s</b> (%s/yr edge). Biggest loser: <b>%s</b> (%s/yr), usually a fast-rising stock whose gains were capped or a stock that crashed.",
      sum(lb$`Edge / yr` > 0), nrow(lb),
      lb$Ticker[1], pct(lb$`Edge / yr`[1]),
      lb$Ticker[nrow(lb)], pct(lb$`Edge / yr`[nrow(lb)])))
  })

  # -- Table 2: trade log --
  output$trade_table <- renderDT({
    filtered() |>
      transmute(Month = format(month, "%Y-%m"), Ticker = ticker, Sector = sector,
                `Entry price` = S0, Strike = K, `Exit price` = S1,
                Premium = premium, `Premium %` = premium_yield,
                Assigned = ifelse(assigned, "Yes", "No"),
                `Strategy return` = strat_ret, `Stock return` = hold_ret) |>
      arrange(desc(Month), Ticker) |>
      datatable(rownames = FALSE, filter = "top", fillContainer = FALSE,
                options = list(pageLength = 15, scrollX = TRUE)) |>
      formatCurrency(c("Entry price", "Strike", "Exit price", "Premium")) |>
      formatPercentage(c("Premium %", "Strategy return", "Stock return"), 2) |>
      formatStyle("Strategy return", color = styleInterval(0, c("#c0392b", "#1e7e34")))
  })

  # -- Plot 2: premium vs VIX --
  output$vix_plot <- renderPlotly({
    p <- port()
    plot_ly(p, x = ~vix, y = ~premium * 100, type = "scatter", mode = "markers",
            color = ~factor(ifelse(strat > 0, "Profit", "Loss"), levels = c("Loss", "Profit")),
            colors = c("#c0392b", col_strat),
            text = ~paste0(format(month, "%b %Y"), "<br>VIX: ", round(vix, 1),
                           "<br>Premium: ", round(premium * 100, 2), "%",
                           "<br>Strategy return: ", round(strat * 100, 1), "%"),
            hoverinfo = "text", marker = list(size = 8, opacity = 0.75)) |>
      layout(xaxis = list(title = "VIX at entry (market fear)"),
             yaxis = list(title = "Premium collected (% of capital)"),
             legend = list(title = list(text = "Strategy that month: "),
                           orientation = "h", y = 1.1))
  })

  output$vix_summary <- renderUI({
    p <- port()
    hi <- p$vix >= 25
    HTML(sprintf(
      "Correlation between the VIX and premium: <b>%.2f</b>. When the VIX was 25 or higher (%d months), the average premium was <b>%s</b> vs. <b>%s</b> in calmer months. The strategy lost money in <b>%s</b> of those fearful months vs. %s otherwise.",
      cor(p$vix, p$premium), sum(hi),
      pct(mean(p$premium[hi]), 2), pct(mean(p$premium[!hi]), 2),
      pct(mean(p$strat[hi] <= 0), 0), pct(mean(p$strat[!hi] <= 0), 0)))
  })

  # -- Trade-off across strike distances --
  tradeoff <- reactive({
    base_data() |>
      group_by(otm_pct, month) |>
      summarise(strat = mean(strat_ret), .groups = "drop") |>
      group_by(otm_pct) |>
      summarise(cagr = cagr(strat), win = mean(strat > 0), .groups = "drop")
  })

  output$otm_plot <- renderPlotly({
    t <- tradeoff()
    hold <- cagr(port()$hold)
    plot_ly(t, x = ~otm_pct) |>
      add_lines(y = ~cagr * 100, name = "Growth / yr", line = list(color = col_strat, width = 2.5),
                hovertemplate = "%{x}%% OTM<br>Growth: %{y:.1f}%%<extra></extra>") |>
      add_lines(y = ~win * 100, name = "Win rate", yaxis = "y2",
                line = list(color = "#e67e22", width = 2.5, dash = "dot"),
                hovertemplate = "%{x}%% OTM<br>Win rate: %{y:.0f}%%<extra></extra>") |>
      add_lines(x = c(0, 10), y = rep(hold * 100, 2), name = "Buy & hold growth",
                line = list(color = col_hold, dash = "dash"), hoverinfo = "skip") |>
      layout(xaxis = list(title = "Strike distance (% out of the money)", ticksuffix = "%"),
             yaxis = list(title = "Growth per year (%)"),
             yaxis2 = list(title = "Win rate (%)", overlaying = "y", side = "right",
                           range = c(0, 100), showgrid = FALSE),
             legend = list(orientation = "h", y = 1.12), margin = list(r = 60))
  })

  output$otm_summary <- renderUI({
    t <- tradeoff()
    best <- t[which.max(t$cagr), ]
    HTML(sprintf(
      "For this selection, the best growth came from selling <b>%d%%</b> out of the money (%s/yr). Moving the strike from 0%% to 10%% changes the win rate from %s to %s. Farther strikes collect a smaller premium but are assigned less often, so you give away less of the stock's move.",
      best$otm_pct, pct(best$cagr), pct(t$win[t$otm_pct == 0], 0), pct(t$win[t$otm_pct == 10], 0)))
  })

  # -- Map --
  output$map <- renderLeaflet({
    m <- filtered() |>
      group_by(ticker) |>
      summarise(edge = cagr(strat_ret) - cagr(hold_ret),
                strat = cagr(strat_ret), hold = cagr(hold_ret),
                prem = mean(premium_yield), win = mean(strat_ret > 0), .groups = "drop") |>
      left_join(companies, by = "ticker")
    lim <- max(abs(m$edge), 0.01)
    pal <- colorNumeric(c("#c0392b", "#f4f4f4", col_strat), domain = c(-lim, lim))
    leaflet(m) |>
      addTiles() |>
      setView(lng = -96, lat = 38.5, zoom = 4) |>
      addCircleMarkers(
        lng = ~lng, lat = ~lat, radius = ~6 + 300 * prem,
        color = "#333", weight = 1, fillColor = ~pal(edge), fillOpacity = 0.85,
        label = ~paste0(ticker, ": ", sprintf("%+.1f%%", 100 * edge), " / yr"),
        popup = ~paste0("<b>", company, " (", ticker, ")</b><br>", hq_city, "<br>",
                        sector, "<hr style='margin:4px 0'>",
                        "Strategy: ", pct(strat), " / yr<br>",
                        "Buy & hold: ", pct(hold), " / yr<br>",
                        "Win rate: ", pct(win, 0), "<br>",
                        "Avg premium: ", pct(prem, 2), " / month")) |>
      addLegend("bottomright", pal = pal, values = c(-lim, lim),
                title = "Edge vs. hold / yr",
                labFormat = labelFormat(suffix = "%", transform = function(x) 100 * x))
  })
}

shinyApp(ui, server)
