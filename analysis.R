library(shiny)
library(shinythemes)
library(bslib)
library(readr)
library(tidyverse)
library(lubridate)
library(forecast)
library(tseries)
library(ggplot2)
my_theme <- bs_theme(
  version = 5,
  bootswatch = "lux",
  primary = "#1abc9c",
  secondary = "#3498db",
  success = "#2ecc71",
  info = "#3498db",
  warning = "#f1c40f",
  danger = "#e74c3c",
  base_font = font_google("Poppins"),
  heading_font = font_google("Poppins"),
  code_font = font_google("Fira Code")
)
ui <- fluidPage(
  theme = my_theme,
  tags$head(tags$style(HTML("
    body { background: #eef2f7; }
    .card {
      background: #ffffff;
      border-radius: 16px;
      padding: 22px;
      margin-bottom: 28px;
      box-shadow: 0 6px 18px rgba(0,0,0,0.12);
      transition: 0.3s;
    }
    .card:hover {
      transform: translateY(-4px);
      box-shadow: 0 12px 25px rgba(0,0,0,0.18);
    }
    .title-header {
      font-size: 40px; font-weight: bold; text-align: center;
      padding: 20px; color: white;
      background: linear-gradient(90deg,#1abc9c,#3498db);
      border-radius: 12px; margin-bottom: 35px;
      letter-spacing: 1px;
    }
  "))),
  div(class = "title-header", "✨ Gold Price Forecasting System ✨"),
  sidebarLayout(
    sidebarPanel(
      class = "card",
      width = 3,
      
      h3("📁 Upload File"),
      fileInput("file", "Upload Gold Price CSV", accept = ".csv"),
      
      hr(),
      h3("🔍 Search Tools"),
      textInput("search_country", "Search Country:", ""),
      textInput("search_month_year", "Search Month-Year (MM-YYYY):", ""),
      
      hr(),
      h3("📌 Yearly Average"),
      textInput("avg_country", "Enter Country:", ""),
      numericInput("avg_year", "Enter Year (1979–2031):", value = 2020, min = 1979, max = 2031)
    ),
    mainPanel(
      width = 9,
      div(class = "card",
          
          tabsetPanel(
            type = "tabs",
            
            tabPanel("📘 Dataset",
                     br(),
                     h3("Uploaded Dataset"),
                     tableOutput("data_table")
            ),
            tabPanel("📊 Summary Statistics",
                     br(),
                     h3("Summary Table"),
                     tableOutput("summary_table")
            ),
            tabPanel("📈 Forecast",
                     br(),
                     h3("Forecast by Country"),
                     selectInput("forecast_country", "Select Country:", choices = NULL),
                     plotOutput("single_forecast_plot", height = "450px")
            ),
            
            tabPanel("📄 Forecast Table",
                     br(),
                     h3("Forecast Results"),
                     tableOutput("forecast_table")
            ),
            
            tabPanel("🔍 Search Result",
                     br(),
                     h3("Search Result"),
                     verbatimTextOutput("search_result")
            ),
            
            tabPanel("📅 Yearly Average",
                     br(),
                     h3("Yearly Average Result"),
                     verbatimTextOutput("avg_result")
            ),
            tabPanel("🏆 High & Low Forecast",
                     br(),
                     h3("Highest & Lowest Country Forecast (2031)"),
                     plotOutput("high_low_plot", height = "450px")
            )
          )
      )
    )
  )
)
server <- function(input, output, session) {
  
  dataset <- reactive({
    req(input$file)
    df <- read_csv(input$file$datapath, show_col_types = FALSE)
    
    if (!"Date" %in% names(df)) stop("CSV must contain a 'Date' column.")
    
    df <- df %>%
      mutate(Date_parsed = parse_date_time(Date,
                                           orders = c("dmy","ymd","mdy"),
                                           exact = FALSE)) %>%
      mutate(Date = as.Date(Date_parsed)) %>%
      select(-Date_parsed)
    df
  })
  output$data_table <- renderTable({ dataset() })
  long_dataset <- reactive({
    req(dataset())
    df <- dataset()
    df %>%
      pivot_longer(cols = -Date, names_to = "Country", values_to = "Gold_Price") %>%
      mutate(Gold_Price = as.numeric(gsub(",", "", Gold_Price))) %>%
      filter(!is.na(Date))
  })
  
  output$summary_table <- renderTable({
    long_dataset() %>%
      group_by(Country) %>%
      summarise(
        Avg = mean(Gold_Price, na.rm = TRUE),
        Min = min(Gold_Price, na.rm = TRUE),
        Max = max(Gold_Price, na.rm = TRUE),
        .groups = "drop"
      )
  })
  observe({
    req(long_dataset())
    updateSelectInput(session, "forecast_country",
                      choices = unique(long_dataset()$Country))
  })
  output$search_result <- renderPrint({
    req(long_dataset())
    country <- input$search_country
    my <- input$search_month_year
    
    if (my == "") return("Enter a Month-Year (MM-YYYY)")
    
    input_date <- tryCatch(as.Date(paste0("01-", my), "%d-%m-%Y"),
                           error = function(e) NA)
    if (is.na(input_date)) return("Invalid Month-Year format. Use MM-YYYY.")
    
    result <- long_dataset() %>%
      filter(Country == country,
             month(Date) == month(input_date),
             year(Date) == year(input_date))
    
    if (nrow(result) == 0)
      return("No data found.")
    return(result)
  })
  output$avg_result <- renderPrint({
    req(long_dataset())
    country <- input$avg_country
    year_sel <- input$avg_year
    c_data <- long_dataset() %>% filter(Country == country)
    if (nrow(c_data) == 0) return("No data for this country.")
    yearly <- c_data %>%
      mutate(Year = year(Date)) %>%
      group_by(Year) %>%
      summarise(Avg_Price = mean(Gold_Price), .groups = "drop")
    
    real_row <- yearly %>% filter(Year == year_sel)
    if (nrow(real_row) > 0)
      return(paste("Average price =", round(real_row$Avg_Price, 2)))
    ts_data <- ts(yearly$Avg_Price, start = min(yearly$Year), frequency = 1)
    model <- auto.arima(ts_data)
    h <- year_sel - max(yearly$Year)
    fc <- forecast(model, h = h)
    value <- fc$mean[h]
    paste("Forecasted average price =", round(value, 2))
  })
  forecast_data <- reactive({
    req(long_dataset())
    country_name <- input$forecast_country
    c_data <- long_dataset() %>%
      filter(Country == country_name) %>%
      arrange(Date)
    yearly <- c_data %>%
      mutate(Year = year(Date)) %>%
      group_by(Year) %>%
      summarise(Avg_Price = mean(Gold_Price), .groups = "drop")
    ts_data <- ts(yearly$Avg_Price, start = min(yearly$Year), frequency = 1)
    model <- auto.arima(ts_data)
    h <- 2031 - max(yearly$Year)
    fc <- forecast(model, h = h)
    data.frame(
      Year = seq(max(yearly$Year) + 1, 2031),
      Forecast = as.numeric(fc$mean),
      Lower_95 = as.numeric(fc$lower[, 2]),
      Upper_95 = as.numeric(fc$upper[, 2])
    )
  })
  output$single_forecast_plot <- renderPlot({
    fdata <- forecast_data()
    req(fdata)
    
    c_data <- long_dataset() %>%
      filter(Country == input$forecast_country) %>%
      arrange(Date)
    yearly <- c_data %>%
      mutate(Year = year(Date)) %>%
      group_by(Year) %>%
      summarise(Avg_Price = mean(Gold_Price), .groups = "drop")
    ggplot() +
      geom_line(data = yearly, aes(Year, Avg_Price, color = "Actual"), size = 1.2) +
      geom_line(data = fdata, aes(Year, Forecast, color = "Forecast"),
                size = 1.2, linetype = "dashed") +
      geom_ribbon(data = fdata,
                  aes(Year, ymin = Lower_95, ymax = Upper_95),
                  alpha = 0.25) +
      scale_color_manual(values = c("Actual" = "blue", "Forecast" = "red")) +
      labs(title = paste("Gold Price Forecast -", input$forecast_country),
           x = "Year", y = "Gold Price") +
      theme_minimal()
  })
  output$forecast_table <- renderTable({ forecast_data() })
  high_low_data <- reactive({
    req(long_dataset())
    countries <- unique(long_dataset()$Country)
    result_list <- list()
    for (c in countries) {
      c_data <- long_dataset() %>%
        filter(Country == c) %>%
        arrange(Date)
      yearly <- c_data %>%
        mutate(Year = year(Date)) %>%
        group_by(Year) %>%
        summarise(Avg_Price = mean(Gold_Price), .groups = "drop")
      if (nrow(yearly) == 0) next
      ts_data <- ts(yearly$Avg_Price, start = min(yearly$Year), frequency = 1)
      model <- tryCatch(auto.arima(ts_data), error = function(e) NULL)
      if (is.null(model)) next
      h <- 2031 - max(yearly$Year)
      fc <- forecast(model, h = h)
      
      pred <- as.numeric(fc$mean[h])
      result_list[[c]] <- data.frame(Country = c, Forecast_2031 = pred)
    }
    bind_rows(result_list)
  })
  output$high_low_plot <- renderPlot({
    df <- high_low_data()
    req(df)
    highest <- df %>% arrange(desc(Forecast_2031)) %>% slice(1)
    lowest  <- df %>% arrange(Forecast_2031) %>% slice(1)
    final_df <- rbind(highest, lowest)
    final_df$Type <- c("Highest", "Lowest")
    
    ggplot(final_df, aes(x = Country, y = Forecast_2031, fill = Type)) +
      geom_bar(stat = "identity", width = 0.6) +
      scale_fill_manual(values = c("Highest" = "red", "Lowest" = "blue")) +
      theme_minimal() +
      labs(title = "Highest & Lowest Gold Price Forecast for 2031",
           x = "Country", y = "Forecast (2031)") +
      theme(plot.title = element_text(size = 18, face = "bold"),
            axis.text.x = element_text(size = 14, face = "bold"))
  })
}
shinyApp(ui, server)