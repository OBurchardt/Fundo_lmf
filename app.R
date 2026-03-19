library(shiny)
library(scales)
library(tidyquant)
library(ggplot2)
library(googlesheets4)
library(later)
library(tidyverse)
library(lubridate)
library(plotly)
library(DT)
library(gargle)
library(dplyr)

#removed the start that refers to sheet and google cloud services due to credentials.

# site --------------------------------------------------------------------



# Define UI with a tabset panel for Trading and Portfolio
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      /* Overall page styling */
      body {
        background-color: #1B3F73; /* Deep navy blue */
        color: #f0f0f0;
        font-family: 'Helvetica Neue', Helvetica, Arial, sans-serif;
      }
      /* Modal styling */
      .modal-content {
        background-color: #254C87;
        color: #f0f0f0;
        border: none;
      }
      .modal-header, .modal-footer {
        border: none;
      }
      /* Sidebar styling */
      .well {
        background-color: #254C87 !important;
        color: #f0f0f0;
        border: none;
      }
      /* Custom button styles */
      .btn-custom {
        font-weight: bold;
        border-radius: 4px;
        margin-right: 5px;
        border: none;
      }
      .btn-buy {
        background-color: #32CD32; /* Green */
        color: #fff;
      }
      .btn-hold {
        background-color: #1C9EFF; /* Gray */
        color: #fff;
      }
      .btn-sell {
        background-color: #FF4136; /* Red */
        color: #fff;
      }
      .btn-finish {
        background-color: #FFBF00; /* Bright blue */
        color: #fff;
      }
      /* Table styling */
      table {
        width: 100%;
        border-collapse: collapse;
        background-color: #254C87;
        color: #f0f0f0;
      }
      th, td {
        padding: 8px;
        border: 1px solid #F5F5F5;
      }
      th {
        background-color: #1B3F73;
      }
      /* Numeric input and text output styling */
      .form-control, .shiny-output-error, .shiny-output-error:before {
        background-color: #001F3F;
        color: #f0f0f0;
        border: 1px solid #004080;
      }
      /* DataTable specific styling */
      .dataTables_wrapper {
        background-color: #011B3F;
        color: #f0f0f0;
      }
      table.dataTable thead {
        background-color: #001F3F;
        color: #f0f0f0;
      }
      table.dataTable tbody tr {
        background-color: #011B3F;
      }
      table.dataTable tbody tr:hover {
        background-color: #004080;
      }
    "))
  ),
  
  titlePanel("LMF PUC-Rio: Fundo de Macro"),
  
  tabsetPanel(
    id = "tabs",
    tabPanel("Trading",
             sidebarLayout(
               sidebarPanel(
                 uiOutput("sidebarContent")
               ),
               mainPanel(
                 uiOutput("mainContent")
               )
             )
    ),
       tabPanel("Portfolio", value = "portfolio",
                        fluidRow(
                            column(12,
                                   h3("Retorno acumulado por carteira"),
                                   plotlyOutput("portfolio_plot"),
                                   br(),
                                   h3("Risco x Retorno Semanal"),
                                   plotlyOutput("risk_plot")
                                   )
                            )
                )
    )
)

server <- function(input, output, session) {
  
  etfs <- c("EEM", "EWZ","EWG","EWJ","SPY", "XLK", "XLP", "XLU", "XLY","XLE","XLB","XLF","XTN","XLI","XLV","FXE","TLT", "GLD")
  initial_budget <- 100000000
  
  rv <- reactiveValues(
    current = 1,
    trades = data.frame(
      Stock = character(),
      Last_Price = numeric(),
      Decision = character(),
      Shares = numeric(),
      Group = character(),
      Date = as.Date(character()),
      stringsAsFactors = FALSE
    ),
    group = NULL,
    finished = FALSE
  )
  
  # Show modal with instructions and group selection
  showModal(modalDialog(
    title = "Seja bem-vindo!",
    "Instruções: Este app mostra o preço semanal de algumas ETFs até o último fechamento semanal.
    Você pode comprar, segurar ou vender uma quantidade desejada, desde que respeite seu orçamento.
    Após sua decisão, que será guardada, aparecerá a próxima ETF.
    Após negociar todas ETFs, aperte 'Terminar'. Caso não tenha certeza das suas decisões, pode fechar o aplicativo e começar novamente.
    As negociações do seu grupo serão guardadas em um Google Sheet.",
    br(), br(),
    selectInput("group_select", "Selecione seu grupo", choices = paste0("LMF Capital ", 1:8)),
    footer = tagList(
      actionButton("proceed", "Começar", class = "btn-custom btn-finish")
    )
  ))
  
  observeEvent(input$proceed, {
    rv$group <- input$group_select
    removeModal()
  })
  
  # Reactive: fetch current ETF data
  current_stock_data <- reactive({
    if (rv$current <= length(etfs)) {
      tq_get(etfs[rv$current],
             get  = "stock.prices",
             from = Sys.Date() - 365*2,
             to   = as.Date(ifelse(wday(today()) == 6,
                                   today(),
                                   floor_date(today(), unit = "week") %m-% days(2)))) %>%
        mutate(last_day_week = ceiling_date(date, unit = "week") %m-% days(2)) %>%
        group_by(last_day_week) %>%
        slice_max(date) %>%
        ungroup() %>%
        select(-last_day_week)
    } else {
      NULL
    }
  })
  
  # Reactive: latest closing price
  latest_price <- reactive({
    data <- current_stock_data()
    if (!is.null(data) && nrow(data) > 0) tail(data$close, 1) else NA
  })
  
  # Render trading buttons or Finish button
  output$tradingButtons <- renderUI({
    if (rv$current <= length(etfs)) {
      tagList(
        actionButton("buy", "Buy", class = "btn-custom btn-buy"),
        actionButton("hold", "Hold", class = "btn-custom btn-hold"),
        actionButton("sell", "Sell", class = "btn-custom btn-sell")
      )
    } else {
      actionButton("finish", "Terminar", class = "btn-custom btn-finish")
    }
  })
  
  # Sidebar content with trading controls and budget summary
  output$sidebarContent <- renderUI({
    tagList(
      uiOutput("tradingButtons"),
      br(),
      numericInput("num_shares", "Número de cotas:", value = 1, min = 1),
      textOutput("trade_value"),
      br(),
      h3("Resumo de Investimentos"),
      DT::dataTableOutput("budget_summary")
    )
  })
  
  # Main content: if not finished, show plot and table; if finished, hide plot so table shifts up
  output$mainContent <- renderUI({
    if (!rv$finished) {
      tagList(
        textOutput("etf_info"),
        br(),
        plotlyOutput("etf_plot"),
        br(),
        h3("Resumo de transações"),
        DT::dataTableOutput("trade_table")
      )
    } else {
      tagList(
        h3("Resumo de transações"),
        DT::dataTableOutput("trade_table")
      )
    }
  })
  
  # Display current ETF info
  output$etf_info <- renderText({
    if (rv$current <= length(etfs)) {
      paste("ETF:", etfs[rv$current], "- Último preço: $", round(latest_price(), 2))
    } else {
      "Todas ETFs negociadas. Aperte 'Terminar' para ver o resumo."
    }
  })
  
  # Plot the current ETF with Plotly
  output$etf_plot <- renderPlotly({
    data <- current_stock_data()
    if (!is.null(data)) {
      p <- ggplot(data, aes(x = date, y = close)) +
        geom_line(color = "#FFBF00", linewidth = 1) +
        labs(title = paste("Fechamento para", etfs[rv$current]),
             x = NULL, y = NULL) +
        scale_x_date(date_labels = "%b/%y", breaks = scales::pretty_breaks(8)) +
        scale_y_continuous(labels = scales::dollar_format(), breaks = scales::pretty_breaks(8)) +
        theme_dark(base_size = 14) +
        theme(plot.background = element_rect(fill = "#1B3F73", color = NA),
              panel.background = element_rect(fill = "#1B3F73"),
              panel.grid.major = element_line(color = "#254C87"),
              panel.grid.minor = element_line(color = "#254C87"),
              text = element_text(color = "#F5F5F5"),
              axis.text = element_text(color = "#F5F5F5"),
              axis.line = element_line(color = "#F5F5F5"))
      
      ggplotly(p) %>%
        layout(
          xaxis = list(
            rangeslider = list(visible = TRUE),
            rangeselector = list(
              buttons = list(
                list(count = 1, label = "1m", step = "month", stepmode = "backward"),
                list(count = 3, label = "3m", step = "month", stepmode = "backward"),
                list(count = 6, label = "6m", step = "month", stepmode = "backward"),
                list(count = 1, label = "YTD", step = "year", stepmode = "todate"),
                list(step = "all")
              )
            )
          )
        )
    }
  })
  
  # Display trade total value
  output$trade_value <- renderText({
    req(input$num_shares)
    price <- latest_price()
    total <- as.numeric(input$num_shares) * price
    paste("Valor total: ", scales::dollar(total))
  })
  
  # Function to record a trade
  record_trade <- function(decision) {
    if (rv$current <= length(etfs)) {
      shares_value <- if (decision == "Hold") 0 else as.numeric(input$num_shares)
      new_trade <- data.frame(
        Stock = etfs[rv$current],
        Last_Price = round(latest_price(), 2),
        Decision = decision,
        Shares = shares_value,
        Group = rv$group,
        Date = Sys.Date(),
        stringsAsFactors = FALSE
      )
      rv$trades <- rbind(rv$trades, new_trade)
      rv$current <- rv$current + 1
    }
  }
  
  observeEvent(input$buy, { record_trade("Buy") })
  observeEvent(input$hold, { record_trade("Hold") })
  observeEvent(input$sell, { record_trade("Sell") })
  
  # On Finish, save trades, mark finished, and switch to Portfolio tab
  observeEvent(input$finish, {
    rv$finished <- TRUE
    
    final_trades <- rv$trades
    final_trades$Total_amount <- round(final_trades$Last_Price * final_trades$Shares, 2)
    final_trades$Date <- format(as.Date(final_trades$Date), "%Y-%m-%d")
    final_trades <- final_trades[, c("Stock", "Last_Price", "Shares", "Total_amount", "Decision", "Group", "Date")]
    
    googlesheets4::sheet_append(final_trades, ss = sheet_id, sheet = "TradeSummary")
    
    later::later(function() {
      updateTabsetPanel(session, "tabs", selected = "portfolio")
    }, delay = 1)
  })
  
  # Render trade table using DT
  output$trade_table <- DT::renderDataTable({
    if (nrow(rv$trades) > 0) {
      trades <- rv$trades
      trades$Total_amount <- round(trades$Last_Price * trades$Shares, 2)
      trades$Date <- format(as.Date(trades$Date), "%Y-%m-%d")
      trades <- trades[, c("Stock", "Last_Price", "Shares", "Total_amount", "Decision", "Group", "Date")]
      DT::datatable(trades, options = list(pageLength = 10, autoWidth = TRUE, dom = 't'), rownames = FALSE)
    }
  })
  
  # Build budget summary table for the selected group
  budget_summary <- reactive({
    df <- googlesheets4::read_sheet(sheet_id) %>%
      dplyr::filter(!is.na(Group))
    
    trades_sum <- df %>%
      dplyr::rename(ETF = Stock) %>%
      dplyr::group_by(Group, ETF) %>%
      dplyr::mutate(Invested = ifelse(Decision == "Buy", Total_amount, -Total_amount)) %>%
      dplyr::summarise(Invested = sum(Invested, na.rm = TRUE), .groups = "drop")
    
    df_sel <- trades_sum %>% dplyr::filter(Group == rv$group)
    all_etfs <- data.frame(ETF = etfs, Invested = 0, stringsAsFactors = FALSE)
    merged <- dplyr::left_join(all_etfs, df_sel, by = "ETF")
    merged <- merged %>% mutate(Invested = ifelse(is.na(Invested.y), 0, Invested.y)) %>% select(ETF, Invested)
    
    total_invested <- sum(merged$Invested, na.rm = TRUE)
    remainder <- initial_budget - total_invested
    merged <- rbind(merged, data.frame(ETF = "Cash", Invested = remainder, stringsAsFactors = FALSE))
    merged %>% mutate(Percent = Invested/initial_budget,
                      Invested = scales::dollar(Invested),
                      Percent = scales::percent(Percent))
  })
  
  output$budget_summary <- DT::renderDataTable({
    DT::datatable(budget_summary(), options = list(pageLength = 10, autoWidth = TRUE, dom = 't'), rownames = FALSE)
  })
  
  # Build portfolio data for all groups
  portfolio_data <- reactive({
    sheet_data <- googlesheets4::read_sheet(sheet_id) %>%
      mutate(Date = as.Date(Date),
             Net = ifelse(Decision == "Buy", Total_amount, -Total_amount)) %>%
      group_by(Group, Date) %>%
      summarise(Net_daily = sum(Net), .groups = "drop") %>%
      arrange(Group, Date) %>%
      group_by(Group) %>%
      mutate(Cumulative = cumsum(Net_daily)) %>%
      ungroup() %>%
      mutate(PortfolioValue = initial_budget - Cumulative,
             CumulativeReturn = (PortfolioValue / initial_budget) - 1)
    sheet_data
  })
  
  # Reactive for S&P 500 data, scaled to start at 1
  sp500_data <- reactive({
    data <- portfolio_data()
    if (is.null(data) || nrow(data) == 0) return(NULL)
    min_date <- min(data$Date, na.rm = TRUE)
    max_date <- max(data$Date, na.rm = TRUE)
    sp_raw <- tq_get("^GSPC", get = "stock.prices", from = min_date, to = max_date)
    if (nrow(sp_raw) == 0) return(NULL)
    sp_raw <- sp_raw %>%
      arrange(date) %>%
      mutate(SP500_return = (adjusted / first(adjusted))-1)
    sp_raw
  })
  
  # 1) Build risk-return data
  risk_return_data <- reactive({
    df <- portfolio_data() %>%
      group_by(Group) %>%
      arrange(Date) %>%
      mutate(weekly_ret = PortfolioValue / lag(PortfolioValue) - 1) %>%
      filter(!is.na(weekly_ret)) %>%
      summarise(
        mean_return = mean(weekly_ret),
        sd_return   = sd(weekly_ret)
      ) %>%
      ungroup()
    
    sp <- sp500_data() %>%
      arrange(date) %>%
      mutate(weekly_ret = adjusted / lag(adjusted) - 1) %>%
      filter(!is.na(weekly_ret)) %>%
      summarise(
        mean_return = mean(weekly_ret),
        sd_return   = sd(weekly_ret)
      ) %>%
      mutate(Group = "S&P 500") %>%
      select(Group, everything())
    
    bind_rows(df, sp)
  })
  
  # Render portfolio plot with cumulative return for groups and S&P500 line, with transparent legend background
  output$portfolio_plot <- renderPlotly({
    data <- portfolio_data() %>%
      dplyr::filter(Group == unique(rv$group))
    sp500 <- sp500_data()
    if (is.null(data) || nrow(data) == 0) return(NULL)
    
    p <- ggplot() +
      geom_hline(yintercept = 0, color = "#f0f0f0") +
      geom_line(data = data, aes(x = Date, y = CumulativeReturn, color = Group), linewidth = 1) +
      labs(title = "Retorno acumulado das carteiras", x = "Data", y = "Retorno %", color = "Grupo") +
      scale_x_date(date_labels = "%b/%y", breaks = scales::pretty_breaks(8)) +
      scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                         breaks = scales::pretty_breaks(8)) +      
      theme_dark(base_size = 14) +
      theme(plot.background = element_rect(fill = "#1B3F73", color = NA),
            panel.background = element_rect(fill = "#1B3F73"),
            panel.grid.major = element_line(color = "#254C87"),
            panel.grid.minor = element_line(color = "#254C87"),
            text = element_text(color = "#f0f0f0"),
            axis.text = element_text(color = "#f0f0f0"),
            axis.line = element_line(color = "#f0f0f0"))
    
    # Add S&P 500 line if available
    if (!is.null(sp500) && nrow(sp500) > 0) {
      p <- p + geom_line(data = sp500, aes(x = date, y = SP500_return, color = "S&P 500"), linewidth = 1)
    }
    
    ggplotly(p) %>% layout(
      legend = list(
        bgcolor = 'rgba(0,0,0,0)',
        font = list(color = '#f0f0f0')
      ),
      xaxis = list(
        rangeslider = list(visible = TRUE),
        rangeselector = list(
          buttons = list(
            list(count = 1, label = "1m", step = "month", stepmode = "backward"),
            list(count = 3, label = "3m", step = "month", stepmode = "backward"),
            list(count = 6, label = "6m", step = "month", stepmode = "backward"),
            list(count = 1, label = "YTD", step = "year", stepmode = "todate"),
            list(step = "all")
          )
        )
      )
    )
  })
  
  # 2) Render the risk-return scatter
  output$risk_plot <- renderPlotly({
    rr <- risk_return_data()
    req(nrow(rr) > 0)
    
    p <- ggplot(rr, aes(x = sd_return, y = mean_return, color = Group, text = Group)) +
      geom_point(size = 4) +
      scale_x_continuous(labels = scales::percent_format(accuracy = 1),
                         breaks = scales::pretty_breaks(4)) +     
      scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                         breaks = scales::pretty_breaks(4)) +     
      labs(x = "Risco (sd)",
           y = "Retorno médio",
           title = "Risco-retorno semanal") +
      theme_dark(base_size = 14) +
      theme(
        plot.background  = element_rect(fill = "#1B3F73", color = NA),
        panel.background = element_rect(fill = "#1B3F73"),
        panel.grid.major = element_line(color = "#254C87"),
        panel.grid.minor = element_line(color = "#254C87"),
        text             = element_text(color = "#f0f0f0"),
        axis.text        = element_text(color = "#f0f0f0"),
        legend.background= element_rect(fill = "transparent"),
        legend.key       = element_rect(fill = "transparent")
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        legend = list(bgcolor = 'rgba(0,0,0,0)', font = list(color = '#f0f0f0'))
      )
  })
}

shinyApp(ui, server)
