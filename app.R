# Investor dashboard - Tapash Sarkar (TM2524270), Financial Analytics, SBUP 2026-27
# All figures are computed here from dashboard_data.rds (NAV, prices, weights, tables).
library(shiny); library(shinydashboard); library(plotly); library(DT)
d <- readRDS("dashboard_data.rds")
S <- d$settings; nav <- d$nav; nav$Date <- as.Date(nav$Date)
lab <- function(x) gsub("_", " ", x)
pct <- function(x, k = 2) sprintf(paste0("%.", k, "f%%"), 100 * x)
inr <- function(x) paste0("INR ", formatC(x, format = "f", digits = 0, big.mark = ","))
stats <- function(v, b) {
  r <- diff(v) / head(v, -1); rb <- diff(b) / head(b, -1); n <- length(r); rf <- (1 + S$rf)^(1 / S$days) - 1
  R <- prod(1 + r)^(S$days / n) - 1; Rb <- prod(1 + rb)^(S$days / n) - 1; vol <- sd(r) * sqrt(S$days)
  beta <- cov(r - rf, rb - rf) / var(rb - rf); dd <- sqrt(mean(pmin(r - rf, 0)^2)) * sqrt(S$days)
  te <- sd(r - rb) * sqrt(S$days); sh <- (R - S$rf) / vol; a <- (mean(r - rf) - beta * mean(rb - rf)) * S$days
  q <- quantile(r, 1 - S$conf)
  list(total = tail(v, 1) / v[1] - 1, ann = R, vol = vol, beta = beta, sharpe = sh, sortino = (R - S$rf) / dd,
       treynor = (R - S$rf) / beta, ir = (R - Rb) / te, te = te, m2 = S$rf + sh * sd(rb) * sqrt(S$days), alpha = a,
       mdd = min(v / cummax(v) - 1), var = -q, es = -mean(r[r <= q]), active = (tail(v, 1) / v[1]) - (tail(b, 1) / b[1]), r = r, rb = rb)
}
ui <- dashboardPage(skin = "blue",
  dashboardHeader(title = "Capex Cycle Portfolio | TM2524270", titleWidth = 300),
  dashboardSidebar(width = 300,
    selectInput("strat", "Portfolio", setNames(d$strategies, lab(d$strategies)), selected = d$chosen),
    dateRangeInput("dr", "Date range", start = min(nav$Date), end = max(nav$Date), min = min(nav$Date), max = max(nav$Date)),
    checkboxGroupInput("stk", "Stocks", choices = setNames(d$stocks$Short, d$stocks$Name), selected = d$stocks$Short),
    sidebarMenu(
      menuItem("Overview", tabName = "ov", icon = icon("house")), menuItem("Holdings & rationale", tabName = "ho", icon = icon("list")),
      menuItem("Performance", tabName = "pf", icon = icon("chart-line")), menuItem("Risk & diversification", tabName = "rk", icon = icon("shield")),
      menuItem("Risk-adjusted metrics", tabName = "ra", icon = icon("scale-balanced")), menuItem("Tail risk", tabName = "tr", icon = icon("triangle-exclamation")),
      menuItem("Attribution", tabName = "at", icon = icon("chart-bar")), menuItem("Optimisation", tabName = "op", icon = icon("sliders")),
      menuItem("Investor commentary", tabName = "cm", icon = icon("comment")))),
  dashboardBody(tabItems(
    tabItem("ov", h3(textOutput("hdr")), p(textOutput("mandate")),
      fluidRow(valueBoxOutput("b1", 3), valueBoxOutput("b2", 3), valueBoxOutput("b3", 3), valueBoxOutput("b4", 3)),
      box(width = 12, plotlyOutput("g_ov", height = 330)), p(em("Historical simulation (backtest) prepared after the window; dividends included through adjusted prices. Educational use only, not investment advice."))),
    tabItem("ho", box(width = 12, title = "Holdings at formation", DTOutput("t_hold")),
      box(width = 6, title = "Scorecard (1-5) and margin of safety", DTOutput("t_card")), box(width = 6, title = "Technical entry signal", DTOutput("t_sig"))),
    tabItem("pf", box(width = 12, plotlyOutput("g_pf", height = 330)), box(width = 6, title = "Monthly returns", DTOutput("t_mon")), box(width = 6, plotlyOutput("g_act", height = 300))),
    tabItem("rk", fluidRow(valueBoxOutput("k1", 4), valueBoxOutput("k2", 4), valueBoxOutput("k3", 4)),
      box(width = 6, title = "Drawdown", plotlyOutput("g_dd", height = 300)), box(width = 6, title = "Correlation (24-month estimation window)", plotlyOutput("g_cor", height = 300)),
      box(width = 12, title = "Concentration and risk share", DTOutput("t_risk"))),
    tabItem("ra", box(width = 12, title = "Risk-adjusted measures for the selected date range (annualised; Rf = 91-day T-bill)", DTOutput("t_ra")),
      box(width = 12, title = "Definitions", DTOutput("t_def"))),
    tabItem("tr", box(width = 12, DTOutput("t_tail")), box(width = 12, plotlyOutput("g_hist", height = 300)),
      p("VaR/ES: historical method, 95% confidence, 1-day horizon. The 3-month window has about 60 observations, so the 24-month pre-formation estimate is shown as the more stable figure.")),
    tabItem("at", box(width = 6, title = "Stock contribution to return", plotlyOutput("g_con", height = 320)),
      box(width = 6, title = "Brinson-Fachler vs NIFTY 50 (sector-index proxies)", plotlyOutput("g_bf", height = 320)),
      box(width = 12, DTOutput("t_bf"))),
    tabItem("op", box(width = 6, title = "Weights by strategy", plotlyOutput("g_w", height = 320)), box(width = 6, title = "Efficient frontier", plotlyOutput("g_fr", height = 320)),
      box(width = 12, title = "Hold-out selection (fit Aug-24 to Jan-26, test Feb-26 to Jul-26)", DTOutput("t_hoo")),
      p("Objective: minimum variance / maximum Sharpe / equal risk; long-only; 5%-35% per stock; one stock per sector; 0.15% one-way cost. Weights are estimates, not unique answers.")),
    tabItem("cm", box(width = 12, uiOutput("comment"))))))
server <- function(input, output, session) {
  sub <- reactive({ x <- nav[nav$Date >= input$dr[1] & nav$Date <= input$dr[2], ]; validate(need(nrow(x) > 5, "Pick a longer range")); x })
  st <- reactive({ x <- sub(); stats(x[[input$strat]], x$NIFTY50) })
  output$hdr <- renderText(sprintf("%s (%s) - %s", d$student$name, d$student$roll, lab(input$strat)))
  output$mandate <- renderText(sprintf("Mandate: INR 20 lakh, long-only, five NIFTY 50 capex-cycle value candidates, horizon 3+ years. Formation %s; window %s to %s; benchmark NIFTY 50. Strategy chosen by pre-formation hold-out: %s.",
    format(S$formation, "%d-%b-%Y"), format(S$first_eval, "%d-%b-%Y"), format(S$end_obs, "%d-%b-%Y"), lab(d$chosen)))
  output$b1 <- renderValueBox(valueBox(inr(tail(sub()[[input$strat]], 1)), "Ending value", icon = icon("wallet"), color = "blue"))
  output$b2 <- renderValueBox(valueBox(pct(st()$total), "Portfolio return", icon = icon("percent"), color = if (st()$total >= 0) "green" else "red"))
  output$b3 <- renderValueBox(valueBox(pct(tail(sub()$NIFTY50, 1) / sub()$NIFTY50[1] - 1), "NIFTY 50 return", icon = icon("flag"), color = "purple"))
  output$b4 <- renderValueBox(valueBox(pct(st()$active), "Active return", icon = icon("arrow-up"), color = if (st()$active >= 0) "green" else "red"))
  growth <- function() { x <- sub(); p <- plot_ly(x, x = ~Date)
    for (k in c(d$strategies, "NIFTY50")) p <- add_lines(p, y = x[[k]] / x[[k]][1] * S$capital, name = lab(k), line = list(width = if (k == input$strat) 3.5 else 1.3, dash = if (k == "NIFTY50") "dash" else "solid"))
    layout(p, yaxis = list(title = "Value (INR)"), legend = list(orientation = "h")) }
  output$g_ov <- renderPlotly(growth()); output$g_pf <- renderPlotly(growth())
  output$g_act <- renderPlotly({ x <- sub(); a <- x[[input$strat]] / x[[input$strat]][1] - x$NIFTY50 / x$NIFTY50[1]
    plot_ly(x = x$Date, y = 100 * a, type = "scatter", mode = "lines", fill = "tozeroy", name = "Active") %>% layout(title = "Cumulative active return (% points)", yaxis = list(title = "%")) })
  output$t_hold <- renderDT({ h <- d$holdings[d$holdings$Strategy == input$strat & d$holdings$Stock %in% input$stk, ]
    h <- merge(h, d$stocks[, c("Short", "Sector")], by.x = "Stock", by.y = "Short"); w <- d$weights[, c("Stock", input$strat)]; names(w)[2] <- "Weight"
    h <- merge(h, w); datatable(h[, c("Stock", "Sector", "Weight", "Entry_Date", "Entry_Price", "Shares", "Invested", "Final_Value")], rownames = FALSE, options = list(dom = "t")) %>%
      formatPercentage("Weight", 1) %>% formatRound(c("Entry_Price", "Invested", "Final_Value"), 0) })
  output$t_card <- renderDT(datatable(d$scorecard[d$scorecard$Stock %in% input$stk, ], rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) %>% formatRound("Weighted_Score", 2) %>% formatPercentage("Margin_of_Safety", 1))
  output$t_sig <- renderDT(datatable(d$signals[d$signals$Stock %in% input$stk, c("Stock", "RSI14", "Score_at_Formation", "Entry_Date", "Entry_Reason")], rownames = FALSE, options = list(dom = "t")) %>% formatRound("RSI14", 1))
  output$t_mon <- renderDT({ m <- d$monthly[d$monthly$Series %in% c(input$strat, "NIFTY50"), ]; datatable(m, rownames = FALSE, options = list(dom = "t")) %>% formatPercentage("Return", 2) })
  output$k1 <- renderValueBox(valueBox(pct(st()$vol), "Annualised volatility", color = "yellow"))
  output$k2 <- renderValueBox(valueBox(sprintf("%.2f", st()$beta), "Beta vs NIFTY 50", color = "yellow"))
  output$k3 <- renderValueBox(valueBox(pct(st()$mdd), "Maximum drawdown", color = "red"))
  output$g_dd <- renderPlotly({ x <- sub(); v <- x[[input$strat]]; plot_ly(x = x$Date, y = 100 * (v / cummax(v) - 1), type = "scatter", mode = "lines", fill = "tozeroy") %>% layout(yaxis = list(title = "%")) })
  output$g_cor <- renderPlotly({ r <- d$est_returns[, input$stk, drop = FALSE]; plot_ly(z = round(cor(r), 2), x = input$stk, y = input$stk, type = "heatmap", colors = "Blues", text = round(cor(r), 2), texttemplate = "%{text}") })
  output$t_risk <- renderDT({ r <- d$risk[d$risk$Strategy == input$strat, c("Stock", "Weight", "Risk_Share_ExAnte", "Risk_Share_Realised", "Contribution")]
    w <- r$Weight; datatable(r, rownames = FALSE, caption = sprintf("Effective number of holdings = %.2f (5 names)", 1 / sum(w^2)), options = list(dom = "t")) %>% formatPercentage(2:5, 2) })
  output$t_ra <- renderDT({ x <- sub(); tab <- sapply(c(d$strategies, "NIFTY50"), function(k) { s <- stats(x[[k]], x$NIFTY50); unlist(s[c("sharpe", "sortino", "treynor", "ir", "m2", "alpha", "te")]) })
    rownames(tab) <- c("Sharpe", "Sortino (MAR = Rf)", "Treynor", "Information ratio", "M-squared (return)", "Jensen's alpha (annual)", "Tracking error")
    datatable(round(tab, 4), options = list(dom = "t")) })
  output$t_def <- renderDT(datatable(d$definitions, rownames = FALSE, options = list(pageLength = 8)))
  output$t_tail <- renderDT({ m <- d$master; m <- m[grepl("VaR|ES95|Drawdown", m$Metric), c("Metric", d$strategies, "NIFTY50")]
    s <- st(); m <- rbind(m, setNames(data.frame("VaR95 1d (selected range, live)", t(rep(NA, 4)), NA), names(m)))
    m[nrow(m), input$strat] <- s$var; datatable(m, rownames = FALSE, options = list(dom = "t")) %>% formatRound(2:6, 4) })
  output$g_hist <- renderPlotly({ s <- st(); plot_ly(x = 100 * s$r, type = "histogram", nbinsx = 30, name = "Daily return") %>%
    layout(title = "Daily returns with 95% VaR", xaxis = list(title = "%"), shapes = list(list(type = "line", x0 = -100 * s$var, x1 = -100 * s$var, y0 = 0, y1 = 1, yref = "paper", line = list(color = "red")))) })
  output$g_con <- renderPlotly({ c <- d$contribution[d$contribution$Strategy == input$strat & d$contribution$Stock %in% input$stk, ]
    plot_ly(c, x = ~Stock, y = ~100 * Contribution, type = "bar", marker = list(color = ifelse(c$Contribution >= 0, "#2a9d58", "#c0392b"))) %>% layout(yaxis = list(title = "% points")) })
  output$g_bf <- renderPlotly({ b <- d$brinson_sum[d$brinson_sum$Strategy == input$strat, ]
    plot_ly(x = c("Allocation", "Selection", "Interaction", "Total"), y = 100 * unlist(b[c("Allocation", "Selection", "Interaction", "Total_Active_Brinson")]), type = "bar") %>% layout(yaxis = list(title = "% points")) })
  output$t_bf <- renderDT(datatable(d$brinson[d$brinson$Strategy == input$strat, -1], rownames = FALSE, options = list(dom = "t")) %>% formatPercentage(2:9, 2))
  output$g_w <- renderPlotly({ w <- d$weights; p <- plot_ly(); for (k in d$strategies) p <- add_bars(p, x = w$Stock, y = w[[k]], name = lab(k)); layout(p, barmode = "group", yaxis = list(tickformat = ".0%")) })
  output$g_fr <- renderPlotly({ e <- d$exante; plot_ly(d$frontier, x = ~Vol, y = ~Ret, type = "scatter", mode = "lines", name = "Frontier") %>%
    add_markers(data = e, x = ~ExAnte_Vol, y = ~ExAnte_Return, text = ~lab(Strategy), name = "Strategies") %>% layout(xaxis = list(tickformat = ".0%"), yaxis = list(tickformat = ".0%")) })
  output$t_hoo <- renderDT(datatable(d$holdout, rownames = FALSE, options = list(dom = "t")) %>% formatRound(2:4, 4))
  output$comment <- renderUI({ s <- st(); c <- d$contribution[d$contribution$Strategy == input$strat, ]; v <- d$valuation
    best <- c$Stock[which.max(c$Contribution)]; worst <- c$Stock[which.min(c$Contribution)]
    tagList(h4("What drove the result"),
      p(sprintf("%s returned %s against %s for NIFTY 50, an active return of %s. %s added the most (%s points) and %s cost the most (%s points).",
        lab(input$strat), pct(s$total), pct(s$total - s$active), pct(s$active), best, pct(max(c$Contribution)), worst, pct(min(c$Contribution)))),
      p(sprintf("Beta of %.2f meant the portfolio fell less than the market in a weak quarter. Volatility was %s and the worst peak-to-trough fall was %s.", s$beta, pct(s$vol), pct(s$mdd))),
      h4("Valuation honesty"),
      p(sprintf("At formation, %d of 5 stocks had a positive margin of safety under the stated models. The selection rests on quality scores and relative value; the models say the market price already reflected most of the value.", sum(v$Margin_of_Safety > 0))),
      h4("Main risks and limits"),
      p("Three months is too short to judge skill. Ratios from 62 daily returns are noisy, and VaR/ES from this window are weak. Brinson uses sector indices as proxies, and construction and metals have no cached sector index, so NIFTY 50 is used for them; the residual reflects entry timing, cash and costs."))
  })
}
shinyApp(ui, server)
