library(shiny)
library(quantmod)
library(forecast)
library(plotly)
library(bs4Dash)

ui <- bs4DashPage(
  title = "Stock Dashboard",

  header = bs4DashNavbar(
    title = "📈 AI Stock Prediction Dashboard"
  ),

  sidebar = bs4DashSidebar(
    skin = "dark",
    status = "primary",
    elevation = 3,
    bs4SidebarMenu(
      bs4SidebarMenuItem("Dashboard", tabName = "dashboard", icon = icon("chart-line")),
      bs4SidebarMenuItem("Trends", tabName = "trends", icon = icon("chart-area")),
      bs4SidebarMenuItem("Prediction", tabName = "prediction", icon = icon("brain"))
    )
  ),

  body = bs4DashBody(

    tags$head(
      tags$style(HTML("
        .content-wrapper, .main-sidebar {
          background-color: #0f172a !important;
        }

        .content-wrapper {
          color: white;
        }

        .card, .box {
          background-color: #1e293b !important;
          color: white !important;
          border-radius: 12px !important;
          border: 1px solid #64748b !important;
        }

        .small-box {
          background: #1e293b !important;
          color: white !important;
          border-radius: 15px !important;
          border: 1px solid #64748b !important;
        }

        .js-plotly-plot, .plotly {
          background-color: #1e293b !important;
          border-radius: 12px !important;
        }

        input, .form-control {
          border: 1px solid #64748b !important;
          border-radius: 8px !important;
        }

        #predictionText {
          color: white !important;
          background-color: #1e293b !important;
          padding: 15px;
          border-radius: 10px;
          border: 1px solid #64748b !important;
        }
      "))
    ),

    bs4TabItems(

      # DASHBOARD
      bs4TabItem(
        tabName = "dashboard",
        fluidRow(

          box(
            title = "Enter Stock Symbol",
            width = 12,
            status = "primary",
            solidHeader = TRUE,

            tags$input(
              id = "stock",
              type = "text",
              value = "AAPL",
              style = "width:100%; padding:10px; background:#1e293b; color:white;"
            ),

            actionButton(
              "go",
              "Analyze",
              class = "btn",
              style = "background:#1e293b; color:white;"
            )
          ),

          valueBoxOutput("priceBox", width = 3),
          valueBoxOutput("changeBox", width = 3),
          valueBoxOutput("trendBox", width = 3),
          valueBoxOutput("recBox", width = 3),

          box(plotlyOutput("pricePlot"), width = 6, title = "Historical Price"),
          box(plotlyOutput("forecastPlot"), width = 6, title = "Prediction")
        )
      ),

      # TRENDS
      bs4TabItem(
        tabName = "trends",
        fluidRow(
          box(title = "Current vs Future Trend", width = 12,
              plotlyOutput("trendPlot"))
        )
      ),

      # PREDICTION
      bs4TabItem(
        tabName = "prediction",
        fluidRow(
          box(title = "Prediction Insights", width = 12,
              uiOutput("predictionText"))
        )
      )
    )
  )
)

server <- function(input, output) {

  data <- eventReactive(input$go, {

    stock <- input$stock

    df <- tryCatch({
      getSymbols(stock, src = "yahoo", auto.assign = FALSE)
    }, error = function(e) NULL)

    req(!is.null(df))

    stock_data <- na.omit(Cl(df))

    ts_data <- ts(as.numeric(stock_data))
    model <- auto.arima(ts_data)
    forecast_values <- forecast(model, h = 10)

    last_price <- tail(stock_data, 1)[[1]]
    predicted_price <- forecast_values$mean[1]

    change_percent <- ((predicted_price - last_price) / last_price) * 100

    trend <- ifelse(predicted_price > last_price, "Uptrend 📈", "Downtrend 📉")

    recommendation <- ifelse(
      change_percent > 2, "BUY ✅",
      ifelse(change_percent < -2, "SELL ❌", "HOLD ⚖")
    )

    list(
      stock_data = stock_data,
      forecast = forecast_values,
      last_price = last_price,
      predicted_price = predicted_price,
      change = change_percent,
      trend = trend,
      recommendation = recommendation
    )
  })

  output$priceBox <- renderValueBox({
    d <- req(data())
    valueBox(paste0("$", round(d$predicted_price, 2)), "Predicted Price", icon = icon("dollar"))
  })

  output$changeBox <- renderValueBox({
    d <- req(data())
    valueBox(paste0(round(d$change, 2), "%"), "Change", icon = icon("chart-line"))
  })

  output$trendBox <- renderValueBox({
    d <- req(data())
    valueBox(d$trend, "Trend", icon = icon("chart-area"))
  })

  output$recBox <- renderValueBox({
    d <- req(data())
    valueBox(d$recommendation, "Recommendation", icon = icon("lightbulb"))
  })

  output$pricePlot <- renderPlotly({
    d <- req(data())

    plot_ly(x = index(d$stock_data),
            y = as.numeric(d$stock_data),
            type = "scatter", mode = "lines") %>%
      layout(title = "Stock Price",
             paper_bgcolor = "#1e293b",
             plot_bgcolor = "#1e293b",
             font = list(color = "white"))
  })

  output$forecastPlot <- renderPlotly({
    d <- req(data())

    future_x <- seq(length(d$stock_data)+1, length(d$stock_data)+10)

    plot_ly() %>%
      add_lines(x = 1:length(d$stock_data),
                y = as.numeric(d$stock_data),
                name = "Past") %>%
      add_lines(x = future_x,
                y = as.numeric(d$forecast$mean),
                name = "Forecast") %>%
      layout(title = "Forecast",
             paper_bgcolor = "#1e293b",
             plot_bgcolor = "#1e293b",
             font = list(color = "white"))
  })

  output$trendPlot <- renderPlotly({
    d <- req(data())

    plot_ly() %>%
      add_bars(x = c("Current", "Future"),
               y = c(d$last_price, d$predicted_price)) %>%
      layout(title = "Current vs Future",
             paper_bgcolor = "#1e293b",
             plot_bgcolor = "#1e293b",
             font = list(color = "white"))
  })

  output$predictionText <- renderUI({
    d <- req(data())

    HTML(paste0(
      "<div>",
      "<b>Trend:</b> ", d$trend, "<br>",
      "<b>Recommendation:</b> ", d$recommendation, "<br>",
      "<b>Change:</b> ", round(d$change,2), "%</div>"
    ))
  })
}

shinyApp(ui, server)