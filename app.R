library(shiny)
library(bs4Dash)
library(quantmod)
library(xts)
library(TTR)
library(forecast)
library(PerformanceAnalytics)
library(plotly)
library(DT)
library(tidyverse)

has_prophet <- requireNamespace("prophet", quietly = TRUE)
has_xgb     <- requireNamespace("xgboost", quietly = TRUE)
has_rmd     <- requireNamespace("rmarkdown", quietly = TRUE)
has_sw      <- requireNamespace("shinyWidgets", quietly = TRUE)

`%||%` <- function(a,b) if (is.null(a)) b else a

# ---------------- Symbol catalog: NASDAQ / S&P 500 + Indexes only ----------------
symbols_meta <- tibble::tribble(
  ~ticker,   ~name,                  ~group,        ~logo,
  # Indexes
  "SPY",     "SPDR S&P 500 ETF",    "Indexes",     "https://logo.clearbit.com/ssga.com",
  "QQQ",     "Invesco QQQ",         "Indexes",     "https://logo.clearbit.com/invesco.com",
  # NASDAQ 100 / S&P 500 mega-caps
  "AAPL",    "Apple Inc.",          "NASDAQ 100",  "https://logo.clearbit.com/apple.com",
  "MSFT",    "Microsoft",           "NASDAQ 100",  "https://logo.clearbit.com/microsoft.com",
  "NVDA",    "NVIDIA",              "NASDAQ 100",  "https://logo.clearbit.com/nvidia.com",
  "AMZN",    "Amazon",              "NASDAQ 100",  "https://logo.clearbit.com/amazon.com",
  "GOOGL",   "Alphabet (Class A)",  "NASDAQ 100",  "https://logo.clearbit.com/abc.xyz",
  "META",    "Meta Platforms",      "NASDAQ 100",  "https://logo.clearbit.com/meta.com",
  "TSLA",    "Tesla",               "NASDAQ 100",  "https://logo.clearbit.com/tesla.com",
  "AVGO",    "Broadcom",            "S&P 500",     "https://logo.clearbit.com/broadcom.com",
  "AMD",     "Advanced Micro Dev.", "NASDAQ 100",  "https://logo.clearbit.com/amd.com",
  "NFLX",    "Netflix",             "NASDAQ 100",  "https://logo.clearbit.com/netflix.com",
  "INTC",    "Intel",               "S&P 500",     "https://logo.clearbit.com/intel.com"
)

choice_content <- function(df) {
  paste0(
    "<div style='display:flex;align-items:center;gap:8px'>",
    "<img src='", df$logo, "' height='18' onerror=\"this.style.visibility='hidden'\">",
    "<span><b>", df$ticker, "</b> — ", df$name, "</span></div>"
  )
}

# ---------------- UI ----------------
ui <- bs4DashPage(
  title = "finApp",
  fullscreen = TRUE,
  header = bs4DashNavbar(),
  sidebar = bs4DashSidebar(
    skin = "light",
    fixed = TRUE,
    bs4Dash::sidebarMenu(
      id = "tabs",
      menuItem("Overview", tabName = "overview", icon = icon("chart-line"))
    ),
    
    radioButtons("view_mode", "View mode", choices = c("Single", "Compare"), inline = TRUE, selected = "Single"),
    uiOutput("asset_picker_ui"),
    
    div(style="display:flex; gap:6px; flex-wrap:wrap; margin-top:6px",
        actionButton("add_more", "Add more", class = "btn btn-sm btn-dark"),
        actionButton("pick_nas", "NASDAQ 100", class = "btn btn-sm btn-primary"),
        actionButton("pick_spx", "S&P 500",   class = "btn btn-sm btn-secondary"),
        actionButton("pick_idx", "Indexes",   class = "btn btn-sm btn-info"),
        actionButton("pick_all", "All",       class = "btn btn-sm btn-success"),
        actionButton("pick_none","Clear",     class = "btn btn-sm btn-outline-dark")
    ),
    
    uiOutput("selected_logos")
  ),
  controlbar = NULL,
  footer = bs4DashFooter(),
  body = bs4DashBody(
    tags$head(tags$style(HTML("
      .small-box { min-height: 110px; }
      .box .box-body { min-height: 420px; }
      #price_plot, #compare_plot, #model_plot { height: 420px !important; }
      .inspector-box .box-body { min-height: 280px; }
      .bootstrap-select > .dropdown-menu { will-change: auto; }
      .main-sidebar { overflow: visible; }
    "))),
    tabItems(
      tabItem("overview",
              fluidRow(
                box(width = 12, title = "How to use (30 seconds)", solidHeader = TRUE,
                    p("1) Pick Single or Compare. 2) Choose asset(s). 3) Keep Simple mode on for a lightweight view."),
                    checkboxInput("simple_mode", "Simple mode (hide advanced tabs)", value = TRUE),
                    downloadButton("dl_report", "Export report (HTML)")
                )
              ),
              
              # Compare üst slotlar
              fluidRow(
                conditionalPanel("input.view_mode == 'Compare'",
                                 box(width = 6, title = "Compare Slot A", solidHeader = TRUE, uiOutput("cmp_picker_a")),
                                 box(width = 6, title = "Compare Slot B", solidHeader = TRUE, uiOutput("cmp_picker_b"))
                )
              ),
              
              fluidRow(
                valueBoxOutput("vb_ret30", width = 4),
                valueBoxOutput("vb_vol30", width = 4),
                valueBoxOutput("vb_sharpe", width = 4)
              ),
              
              fluidRow(
                box(width = 12, title = "Price & Forecast", solidHeader = TRUE, collapsible = TRUE,
                    conditionalPanel("input.view_mode == 'Single'", plotlyOutput("price_plot", height = 420)),
                    conditionalPanel("input.view_mode == 'Compare'", plotlyOutput("compare_plot", height = 420))
                )
              ),
              
              fluidRow(
                conditionalPanel("input.view_mode == 'Compare'",
                                 box(width = 12, title = "Performance Heatmap (1D / 1W / 1M)", solidHeader = TRUE,
                                     plotlyOutput("perf_heatmap", height = 360))
                )
              ),
              
              fluidRow(
                conditionalPanel("input.view_mode == 'Single'",
                                 box(width = 12, title = "Inspector — Key Stats (Single)", solidHeader = TRUE, class = "inspector-box",
                                     DTOutput("inspector_tbl"))
                ),
                conditionalPanel("input.view_mode == 'Compare'",
                                 box(width = 12, title = "Compare Watchlist — Mini Metrics", solidHeader = TRUE,
                                     DTOutput("watchlist_tbl"))
                )
              ),
              
              fluidRow(
                box(width = 12, title = "Metrics", solidHeader = TRUE, collapsible = TRUE,
                    DTOutput("metrics_tbl"))
              )
      )
    )
  )
)

# ---------------- Server ----------------
server <- function(input, output, session) {
  # unified picker
  output$asset_picker_ui <- renderUI({
    df <- symbols_meta
    multiple <- identical(input$view_mode, "Compare")
    label <- if (multiple) "Symbols (with logos)" else "Symbol (with logo)"
    selected <- if (multiple) character(0) else symbols_meta$ticker[1]
    if (has_sw) {
      shinyWidgets::pickerInput(
        inputId = "assets", label = label,
        choices = split(df$ticker, df$group),
        multiple = multiple, selected = selected,
        width = "100%",
        options = list(
          container = "body",
          `dropup-auto` = FALSE,
          `live-search` = TRUE,
          `actions-box` = TRUE,
          size = 8
        ),
        choicesOpt = list(content = choice_content(df))
      )
    } else {
      selectizeInput("assets", label, choices = split(df$ticker, df$group), multiple = multiple, selected = selected)
    }
  })
  
  # Compare slot pickers
  make_cmp_picker <- function(id, label, default) {
    df <- symbols_meta
    if (has_sw) {
      shinyWidgets::pickerInput(
        inputId = id, label = label,
        choices = split(df$ticker, df$group),
        multiple = FALSE, selected = default,
        width = "100%",
        options = list(container="body", `dropup-auto`=FALSE, `live-search`=TRUE, size=8),
        choicesOpt = list(content = choice_content(df))
      )
    } else {
      selectizeInput(id, label, choices = split(df$ticker, df$group), selected = default)
    }
  }
  output$cmp_picker_a <- renderUI({ make_cmp_picker("cmp_a", "Select first symbol", symbols_meta$ticker[1]) })
  output$cmp_picker_b <- renderUI({ make_cmp_picker("cmp_b", "Select second symbol", symbols_meta$ticker[2]) })
  
  # updaters
  update_assets <- function(sel) {
    if (has_sw) shinyWidgets::updatePickerInput(session, "assets", selected = sel)
    else updateSelectizeInput(session, "assets", selected = sel)
  }
  update_cmp <- function(id, sel) {
    if (has_sw) shinyWidgets::updatePickerInput(session, id, selected = sel)
    else updateSelectizeInput(session, id, selected = sel)
  }
  
  # quick buttons
  observeEvent(input$pick_nas, { update_assets(symbols_meta$ticker[symbols_meta$group=="NASDAQ 100"]) })
  observeEvent(input$pick_spx, { update_assets(symbols_meta$ticker[symbols_meta$group=="S&P 500"]) })
  observeEvent(input$pick_idx, { update_assets(symbols_meta$ticker[symbols_meta$group=="Indexes"]) })
  observeEvent(input$pick_all, { update_assets(symbols_meta$ticker) })
  observeEvent(input$pick_none,{ update_assets(character(0)) })
  
  # Add more => Compare
  observeEvent(input$add_more, {
    if (identical(input$view_mode, "Single")) updateRadioButtons(session, "view_mode", selected = "Compare")
  })
  
  # Compare'a geçince en az iki seçim
  observeEvent(input$view_mode, {
    if (identical(input$view_mode, "Compare")) {
      isolate({
        sel <- input$assets %||% character(0)
        if (length(sel) < 2) {
          defaults <- c(symbols_meta$ticker[1], symbols_meta$ticker[2])
          update_assets(defaults); update_cmp("cmp_a", defaults[1]); update_cmp("cmp_b", defaults[2])
        } else {
          update_cmp("cmp_a", sel[1]); update_cmp("cmp_b", sel[2])
        }
      })
    }
  }, ignoreInit = TRUE)
  
  # Slot A/B -> assets senkron
  observeEvent(list(input$cmp_a, input$cmp_b), {
    if (!identical(input$view_mode, "Compare")) return()
    a <- input$cmp_a %||% character(0)
    b <- input$cmp_b %||% character(0)
    others <- setdiff(input$assets %||% character(0), c(a,b))
    update_assets(unique(c(a,b, others)))
  }, ignoreInit = FALSE)
  
  # Debounce
  assets_raw <- reactive(input$assets)
  assets_debounced <- shiny::debounce(assets_raw, 250)
  
  # -------- Data helpers (son 2 yıl) --------
  fetch_from <- reactive(Sys.Date() - 365*2)
  fetch_to   <- reactive(Sys.Date())
  
  get_data <- reactive({
    req(length(assets_debounced())>0)
    from <- fetch_from(); to <- fetch_to()
    syms <- assets_debounced()
    lst <- lapply(syms, function(sym){
      tryCatch({
        x <- suppressWarnings(getSymbols(sym, auto.assign = FALSE, from = from, to = to))
        colnames(x) <- c("Open","High","Low","Close","Volume","Adjusted")
        x
      }, error = function(e){ NULL })
    })
    names(lst) <- syms
    Filter(Negate(is.null), lst)
  })
  
  # Close ve Return'ların kolon adlarını TICKER yap (kritik!)
  close_xts <- reactive({
    d <- get_data(); if (length(d)==0) return(list())
    lapply(names(d), function(sym) {
      z <- Cl(d[[sym]])
      colnames(z) <- sym
      z
    }) |> `names<-`(names(d))
  })
  ret_xts <- reactive({
    cls <- close_xts(); if (length(cls)==0) return(list())
    lapply(names(cls), function(sym) {
      r <- dailyReturn(cls[[sym]], type="log")
      colnames(r) <- sym
      r
    }) |> `names<-`(names(cls))
  })
  
  selected_symbols <- reactive({
    if (identical(input$view_mode, "Single")) {
      a <- assets_debounced()
      if (is.null(a) || is.na(a)) character(0) else a[1]
    } else assets_debounced() %||% character(0)
  })
  main_symbol <- reactive({ if (identical(input$view_mode, "Single")) selected_symbols()[1] else (selected_symbols()[1] %||% NA) })
  
  # Logos
  output$selected_logos <- renderUI({
    sel <- selected_symbols(); if (length(sel)==0) return(NULL)
    df <- dplyr::filter(symbols_meta, ticker %in% sel)
    htmltools::tags$div(style="display:flex;gap:8px;flex-wrap:wrap;margin-top:8px",
                        lapply(seq_len(nrow(df)), function(i){
                          htmltools::HTML(paste0(
                            "<div style='display:flex;align-items:center;gap:6px;border:1px solid #eee;padding:4px 6px;border-radius:8px'>",
                            "<img src='", df$logo[i], "' height='18' onerror=\"this.style.visibility='hidden'\">",
                            "<span><b>", df$ticker[i], "</b></span></div>"
                          ))
                        })
    )
  })
  
  # -------- Features & Forecasts (Single) --------
  get_main_series <- reactive({ d <- get_data(); req(!is.na(main_symbol()), main_symbol() %in% names(d)); d[[main_symbol()]] })
  arima_fit <- reactive({ cl <- Cl(get_main_series()); s <- na.omit(as.numeric(cl)); auto.arima(ts(s, frequency = 252)) })
  arima_fc  <- reactive({ forecast(arima_fit(), h = 20) })
  ets_fit   <- reactive({ cl <- Cl(get_main_series()); s <- na.omit(as.numeric(cl)); ets(ts(s, frequency = 252)) })
  ets_fc    <- reactive({ forecast(ets_fit(), h = 20) })
  
  xgb_fc <- reactive({
    if (!has_xgb || identical(input$view_mode, "Compare")) return(NULL)
    library(xgboost)
    cl <- Cl(get_main_series()); px <- as.numeric(cl)
    r  <- diff(log(px))
    rsi <- as.numeric(RSI(px)); macd <- as.numeric(TTR::MACD(px)[,1]); ma5 <- as.numeric(SMA(px,5)); ma20 <- as.numeric(SMA(px,20))
    df <- data.frame(r = c(NA, r), rsi = rsi, macd = macd, ma5 = ma5, ma20 = ma20)
    df$target <- dplyr::lead(df$r, 1); df <- na.omit(df); n <- nrow(df); if (n < 60) return(NULL)
    train_idx <- 1:(n-20); X <- as.matrix(df[,c("r","rsi","macd","ma5","ma20")]); y <- df$target
    dtrain <- xgb.DMatrix(data = X[train_idx,], label = y[train_idx])
    model <- xgb.train(list(objective="reg:squarederror", eta=0.1, max_depth=4, subsample=0.8, colsample_bytree=0.8), dtrain, nrounds = 300, verbose = 0)
    rep(as.numeric(predict(model, xgb.DMatrix(matrix(X[nrow(X),], nrow=1)))), 20)
  })
  
  prophet_fc <- reactive({
    if (!has_prophet || identical(input$view_mode, "Compare")) return(NULL)
    cl <- Cl(get_main_series())
    df <- tibble(ds = as.Date(index(cl)), y = as.numeric(cl))
    m <- prophet::prophet(df, weekly.seasonality = TRUE, yearly.seasonality = TRUE, verbose = FALSE)
    future <- prophet::make_future_dataframe(m, periods = 20)
    pr <- predict(m, future)
    as.numeric(tail(pr[["yhat"]], 20))
  })
  
  metrics_tbl <- reactive({
    cl <- Cl(get_main_series()); r <- dailyReturn(cl, type = "arithmetic") |> na.omit()
    ret30 <- prod(1+tail(r,30)) - 1
    vol30 <- sd(tail(r,30))*sqrt(252)
    sharpe <- ifelse(sd(r)==0, NA, mean(r)/sd(r)*sqrt(252))
    data.frame(metric = c("Return 30d","Vol 30d (ann)","Sharpe (ann)"), value = c(round(ret30,4), round(vol30,4), round(sharpe,3)))
  })
  
  output$vb_ret30 <- renderValueBox({ v <- metrics_tbl()$value[1]; valueBox(value = scales::percent(v), subtitle = tags$span("Return 30d"), icon = icon("arrow-trend-up")) })
  output$vb_vol30 <- renderValueBox({ v <- metrics_tbl()$value[2]; valueBox(value = round(v,3), subtitle = tags$span("Vol 30d (ann)"), icon = icon("wave-square")) })
  output$vb_sharpe <- renderValueBox({ v <- metrics_tbl()$value[3]; valueBox(value = v, subtitle = tags$span("Sharpe (ann)"), icon = icon("gauge")) })
  
  # ------- Single plots -------
  output$price_plot <- renderPlotly({
    req(identical(input$view_mode, "Single"))
    d <- get_main_series(); cl <- Cl(d)
    fc <- arima_fc(); efc <- ets_fc(); xfc <- xgb_fc(); pfc <- prophet_fc()
    h  <- length(fc[["mean"]])
    fd <- seq(from = as.Date(tail(index(cl),1)) + 1, by = "day", length.out = h * 3)
    fd <- fd[!(weekdays(fd) %in% c("Saturday","Sunday"))][1:h]
    p <- tibble(date = index(cl), close = as.numeric(cl))
    g <- plot_ly() %>% add_lines(data = p, x = ~date, y = ~close, name = "Close", hoverinfo = "x+y+name")
    g <- g %>% add_lines(x=fd, y=as.numeric(fc[["mean"]]), name="ARIMA")
    g <- g %>% add_lines(x=fd, y=as.numeric(efc[["mean"]]), name="ETS")
    if(!is.null(xfc)) g <- g %>% add_lines(x=fd, y=as.numeric(tail(Cl(d),1))*exp(cumsum(xfc)), name="XGB proj")
    if(!is.null(pfc)) g <- g %>% add_lines(x=fd, y=as.numeric(pfc), name="Prophet")
    g %>% layout(xaxis = list(rangeslider = list(visible = FALSE)), yaxis = list(fixedrange = TRUE, automargin = TRUE))
  })
  
  output$model_plot <- renderPlotly({
    req(identical(input$view_mode, "Single"))
    cl <- Cl(get_main_series()); p <- tibble(date = index(cl), close = as.numeric(cl))
    fc1 <- arima_fc(); fc2 <- ets_fc(); xfc <- xgb_fc(); pfc <- prophet_fc()
    h  <- length(fc1[["mean"]])
    fd <- seq(from = as.Date(tail(index(cl),1)) + 1, by = "day", length.out = h * 3)
    fd <- fd[!(weekdays(fd) %in% c("Saturday","Sunday"))][1:h]
    g <- plot_ly() %>% add_lines(data = p, x = ~date, y = ~close, name = "Close")
    g <- g %>% add_lines(x=fd, y=as.numeric(fc1[["mean"]]), name="ARIMA")
    g <- g %>% add_lines(x=fd, y=as.numeric(fc2[["mean"]]), name="ETS")
    if(!is.null(xfc)) g <- g %>% add_lines(x=fd, y=as.numeric(tail(Cl(get_main_series()),1))*exp(cumsum(xfc)), name="XGBoost")
    if(!is.null(pfc)) g <- g %>% add_lines(x=fd, y=as.numeric(pfc), name="Prophet")
    g %>% layout(xaxis = list(rangeslider = list(visible = FALSE)), yaxis = list(fixedrange = TRUE, automargin = TRUE))
  })
  
  output$model_metrics <- renderDT({
    req(identical(input$view_mode, "Single"))
    s <- as.numeric(Cl(get_main_series()))
    if (length(s) < 60) return(datatable(data.frame()))
    train <- head(s, length(s)-20); test <- tail(s, 20)
    rows <- list()
    f <- forecast(auto.arima(ts(train, frequency = 252)), h = length(test))$mean
    rows[[length(rows)+1]] <- c(model="ARIMA", RMSE = sqrt(mean((test - as.numeric(f))^2)), MAPE = mean(abs((test - as.numeric(f))/test))*100)
    f <- forecast(ets(ts(train, frequency = 252)), h = length(test))$mean
    rows[[length(rows)+1]] <- c(model="ETS", RMSE = sqrt(mean((test - as.numeric(f))^2)), MAPE = mean(abs((test - as.numeric(f))/test))*100)
    df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
    if (is.null(colnames(df))) colnames(df) <- c("model","RMSE","MAPE")
    df$RMSE <- round(as.numeric(df$RMSE),4); df$MAPE <- round(as.numeric(df$MAPE),2)
    datatable(df, options = list(dom='t', paging=FALSE))
  })
  
  # ------- Compare plot (tam güvenli) -------
  output$compare_plot <- renderPlotly({
    req(identical(input$view_mode, "Compare"))
    rets <- ret_xts(); validate(need(length(rets) >= 1, "Select at least one symbol"))
    m <- do.call(merge, rets); m <- na.omit(m)
    validate(need(NCOL(m) >= 1, "No data"))
    
    # normalize to 100 at start (drop-free)
    cp <- cumprod(1 + m)
    denom <- cp[1, ]                      # ilk satır (kolon vektörü)
    px <- 100 * sweep(cp, 2, as.numeric(denom), "/")
    
    syms <- colnames(px)
    idx  <- zoo::index(px)
    
    g <- plot_ly()
    for (sym in syms) {
      g <- g %>% add_lines(x = idx, y = as.numeric(px[, sym]), name = sym)
    }
    g %>% layout(yaxis = list(title = "Normalized (100=Start)", fixedrange = TRUE),
                 xaxis = list(rangeslider = list(visible = FALSE)))
  })
  
  # ------- Performance Heatmap (tek/multi güvenli) -------
  output$perf_heatmap <- renderPlotly({
    req(identical(input$view_mode, "Compare"))
    closes <- close_xts(); validate(need(length(closes) >= 1, "Select at least one symbol"))
    cls <- do.call(merge, closes); cls <- na.omit(cls)
    validate(need(NROW(cls) > 1, "Not enough data"))
    syms <- colnames(cls)
    periods <- c("1D"=1, "1W"=5, "1M"=21)
    
    pc_vec <- function(v, n){
      v <- as.numeric(v)
      if (length(v) <= n) return(NA_real_)
      v[length(v)]/v[length(v)-n] - 1
    }
    
    mat <- sapply(periods, function(n) sapply(seq_along(syms), function(i) pc_vec(cls[, i], n)))
    if (is.null(dim(mat))) mat <- matrix(mat, nrow = length(syms), ncol = length(periods))
    rownames(mat) <- syms; colnames(mat) <- names(periods)
    
    zmin <- suppressWarnings(min(mat, na.rm = TRUE)); if (!is.finite(zmin)) zmin <- 0
    zmax <- suppressWarnings(max(mat, na.rm = TRUE)); if (!is.finite(zmax)) zmax <- 0
    text_mat <- matrix(scales::percent(mat), nrow = nrow(mat), ncol = ncol(mat), dimnames = dimnames(mat))
    
    plot_ly(
      x = colnames(mat), y = rownames(mat), z = mat, type = "heatmap",
      colorscale = "RdYlGn", zmin = zmin, zmax = zmax,
      text = text_mat,
      hovertemplate = "Symbol: %{y}<br>Period: %{x}<br>Return: %{text}<extra></extra>"
    ) %>% layout(yaxis = list(autorange = "reversed"))
  })
  
  # ------- Watchlist (Compare) -------
  output$watchlist_tbl <- renderDT({
    req(identical(input$view_mode, "Compare"))
    rets <- ret_xts(); validate(need(length(rets) >= 1, "Select at least one symbol"))
    mret <- do.call(merge, rets); mret <- na.omit(mret)
    closes <- close_xts(); cls <- do.call(merge, closes); cls <- na.omit(cls)
    validate(need(NCOL(cls) >= 1, "No data"))
    
    pc <- function(x,n){ x <- as.numeric(x); if (length(x)<=n) NA_real_ else x[length(x)]/x[length(x)-n]-1 }
    vol30 <- function(x){ x <- as.numeric(x); sd(tail(x,30), na.rm = TRUE)*sqrt(252) }
    shp   <- function(x){ x <- as.numeric(x); s <- sd(x, na.rm=TRUE); if (s==0) NA_real_ else mean(x, na.rm=TRUE)/s*sqrt(252) }
    
    syms <- colnames(cls)
    res <- lapply(seq_along(syms), function(i){
      sym <- syms[i]
      px  <- cls[,i]
      rr  <- mret[,i]
      tibble::tibble(
        symbol = sym,
        last   = as.numeric(tail(px,1)),
        ch_1d  = pc(px,1),
        ch_1w  = pc(px,5),
        ch_1m  = pc(px,21),
        vol30a = vol30(rr),
        sharpe = shp(rr)
      )
    })
    df <- dplyr::bind_rows(res)
    meta <- dplyr::select(symbols_meta, ticker, name, logo)
    df <- df %>% left_join(meta, by = c("symbol" = "ticker"))
    df <- df %>% mutate(
      company = paste0(
        "<div style='display:flex;align-items:center;gap:8px'>",
        "<img src='", logo, "' height='16' onerror=\"this.style.visibility='hidden'\">",
        "<span><b>", symbol, "</b> — ", name, "</span></div>"
      ),
      last   = scales::number(last, accuracy = 0.01),
      ch_1d  = scales::percent(ch_1d, accuracy = 0.01),
      ch_1w  = scales::percent(ch_1w, accuracy = 0.01),
      ch_1m  = scales::percent(ch_1m, accuracy = 0.01),
      vol30a = round(vol30a,3),
      sharpe = round(sharpe,2)
    ) %>% select(company, last, ch_1d, ch_1w, ch_1m, vol30a, sharpe)
    
    datatable(
      df,
      escape = FALSE, rownames = FALSE,
      filter = 'top',
      extensions = c('Buttons','FixedHeader'),
      options = list(
        pageLength = 10,
        dom = 'Bfrtip',
        buttons = c('copy','csv'),
        fixedHeader = TRUE,
        order = list(list(6, 'desc'))
      )
    )
  })
  
  # ------- Metrics (Single vs Compare) -------
  output$metrics_tbl <- renderDT({
    if (identical(input$view_mode, "Single")) {
      datatable(metrics_tbl(), rownames = FALSE, options = list(dom = 't', paging = FALSE))
    } else {
      rets <- ret_xts(); validate(need(length(rets) >= 1, "Select at least one symbol"))
      m <- do.call(merge, rets); m <- na.omit(m)
      mm <- as.matrix(m)
      recent <- function(x) prod(1+tail(x,30)) - 1
      vol    <- function(x) sd(tail(x,30))*sqrt(252)
      shp    <- function(x) ifelse(sd(x)==0, NA, mean(x)/sd(x)*sqrt(252))
      tbl <- data.frame(
        symbol = colnames(mm),
        ret30  = apply(mm, 2, recent),
        vol30  = apply(mm, 2, vol),
        sharpe = apply(mm, 2, shp)
      )
      tbl$ret30 <- scales::percent(round(tbl$ret30,4))
      tbl$vol30 <- round(tbl$vol30,3)
      tbl$sharpe <- round(tbl$sharpe,2)
      datatable(tbl, options = list(pageLength = 10, dom='tip', order = list(list(3,'desc'))))
    }
  })
  
  # -------- Export Report (Single) --------
  output$dl_report <- downloadHandler(
    filename = function(){ paste0("finApp_", format(Sys.time(), "%Y%m%d_%H%M"), ".html") },
    content = function(file){
      if (!has_rmd) {
        if (identical(input$view_mode, "Single")) {
          kpi <- metrics_tbl()
          html <- htmltools::tagList(
            htmltools::tags$h2("finApp Report"),
            htmltools::tags$p(paste("Symbol:", main_symbol())),
            htmltools::tags$h3("KPIs (30d)"),
            htmltools::HTML(knitr::kable(kpi, format = 'html'))
          )
          htmltools::save_html(html, file); return()
        } else {
          htmltools::save_html(htmltools::tags$p("Compare mode report coming soon."), file); return()
        }
      }
      if (!identical(input$view_mode, "Single")) {
        htmltools::save_html(htmltools::tags$p("Compare mode report coming soon."), file); return()
      }
      d <- get_main_series(); cl <- Cl(d)
      fc <- arima_fc(); efc <- ets_fc();
      f_dates <- seq(from = tail(index(cl),1)+1, by = 1, length.out = length(fc[["mean"]]))
      p_df <- tibble(date = as.Date(index(cl)), close = as.numeric(cl))
      f1   <- tibble(date = as.Date(f_dates), arima = as.numeric(fc[["mean"]]))
      f2   <- tibble(date = as.Date(f_dates), ets   = as.numeric(efc[["mean"]]))
      plt_path <- file.path(tempdir(), "forecast.png")
      g <- ggplot2::ggplot(p_df, ggplot2::aes(date, close)) + ggplot2::geom_line() +
        ggplot2::geom_line(data = f1, ggplot2::aes(date, arima)) +
        ggplot2::geom_line(data = f2, ggplot2::aes(date, ets)) +
        ggplot2::labs(title = paste("Forecast -", main_symbol()), x = NULL, y = NULL)
      ggplot2::ggsave(plt_path, g, width = 8, height = 4, dpi = 120)
      
      kpi <- metrics_tbl()
      mm  <- tryCatch({
        s2 <- as.numeric(Cl(get_main_series()))
        if (length(s2) < 60) data.frame() else {
          train <- head(s2, length(s2)-20); test <- tail(s2, 20)
          f1 <- forecast(auto.arima(ts(train, frequency = 252)), h = length(test))$mean
          f2 <- forecast(ets(ts(train, frequency = 252)), h = length(test))$mean
          dfmm <- data.frame(model=c("ARIMA","ETS"),
                             RMSE=c(sqrt(mean((test - as.numeric(f1))^2)), sqrt(mean((test - as.numeric(f2))^2))),
                             MAPE=c(mean(abs((test - as.numeric(f1))/test))*100, mean(abs((test - as.numeric(f2))/test))*100))
          dfmm$RMSE <- round(dfmm$RMSE,4); dfmm$MAPE <- round(dfmm$MAPE,2)
          dfmm
        }
      }, error=function(e){ data.frame() })
      
      rmd <- '---
      title: "finApp"
      output: html_document
      params:
        kpi: NULL
        plot_path: NULL
        mm: NULL
      ---

      ## Overview KPIs (30d)

      ```{r, echo=FALSE}
      knitr::kable(params$kpi)
      ```

      ## Forecast Comparison

      ![](`r params$plot_path`)

      ## Model Metrics (ARIMA vs ETS)

      ```{r, echo=FALSE}
      if (!is.null(params$mm) && nrow(params$mm) > 0) knitr::kable(params$mm)
      ```
      '
      rmd_file <- file.path(tempdir(), "report.Rmd")
      writeLines(rmd, rmd_file)
      rmarkdown::render(rmd_file, output_file = file,
                        params = list(kpi = kpi, plot_path = plt_path, mm = mm),
                        envir = new.env(parent = globalenv()))
    }
  )
}

shinyApp(ui, server)
