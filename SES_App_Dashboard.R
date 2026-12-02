library(shiny)
library(shinydashboard)
library(forecast)
library(ggplot2)

# 1. UI (User Interface)
ui <- dashboardPage(
  skin = "green", # Pilihan warna: blue, black, purple, green, red, yellow
  
  dashboardHeader(titleWidth = 300, title = "SES Dashboard"),
  
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      # Menu Navigasi
      menuItem("Visualisasi & Forecast", tabName = "tab_forecast", 
               icon = icon("chart-line")),
      menuItem("Akurasi & Data", tabName = "tab_data", icon = icon("table")),
      
      tags$hr(),
      # Parameter Input diletakkan di Sidebar
      fileInput("file1", "Unggah Data (CSV)", accept = ".csv"),
      helpText("Note: Pastikan data memuat kolom Value."),
      
      sliderInput("alpha", "Nilai Alpha (α):", 
                  min = 0.01, max = 1, value = 0.5, step = 0.01),
      
      numericInput("h_period", "Periode Peramalan:", 
                   value = 10, min = 1),
      
      tags$hr(),
      downloadButton("downloadData", "Unduh Hasil", class = "btn-block")
    )
  ),
  
  dashboardBody(
    tabItems(
      # Tab 1: Hasil Peramalan
      tabItem(tabName = "tab_forecast",
              fluidRow(
                box(title = "Grafik Exponential Smoothing", status = "primary", 
                    solidHeader = TRUE, width = 12,
                    plotOutput("forecastPlot", height = "400px"))
              ),
              fluidRow(
                valueBoxOutput("mean_forecast", width = 4),
                valueBoxOutput("rmse_box", width = 4),
                valueBoxOutput("mape_box", width = 4)
              )
      ),
      
      # Tab 2: Akurasi & Tabel
      tabItem(tabName = "tab_data",
              fluidRow(
                box(title = "Metrik Akurasi Model", status = "warning", 
                    width = 12, verbatimTextOutput("accuracyMetrics")),
                box(title = "Tabel Hasil Peramalan", status = "success", 
                    width = 12, tableOutput("forecastTable"))
              )
      )
    )
  )
)

# 2. Server Logic
server <- function(input, output) {
  
  # Reactive Data
  data_ts <- reactive({
    req(input$file1)
    df <- read.csv(input$file1$datapath)
    ts(df$Value, frequency = 1) 
  })
  
  # Model SES
  model_ses <- reactive({
    ses(data_ts(), alpha = input$alpha, h = input$h_period)
  })
  
  # Render Plot
  output$forecastPlot <- renderPlot({
    autoplot(model_ses()) +
      autolayer(fitted(model_ses()), series = "Fitted") +
      theme_minimal() +
      theme(legend.position = "bottom")
  })
  
  # ValueBox: Rata-rata Prediksi
  output$mean_forecast <- renderValueBox({
    val <- mean(model_ses()$mean)
    valueBox(
      round(val, 2), "Rata-rata Prediksi", 
      icon = icon("arrow-up"), color = "purple"
    )
  })
  
  # ValueBox: RMSE
  output$rmse_box <- renderValueBox({
    acc <- accuracy(model_ses())
    valueBox(
      round(acc[1, "RMSE"], 4), "RMSE (Root Mean Square Error)", 
      icon = icon("triangle-exclamation"), color = "red"
      )
  })
  
  output$mape_box <- renderValueBox({
    acc <- accuracy(model_ses())
    valueBox(paste0(round(acc[1,"MAPE"],4), "%"), "MAPE", 
                     icon = icon("percent"), color = "green"
             )
  })
  
  output$accuracyMetrics <- renderPrint({ accuracy(model_ses()) })
  
  output$forecastTable <- renderTable({
    as.data.frame(model_ses())
  }, rownames = TRUE)
  
  output$downloadData <- downloadHandler(
    filename = function() { "forecast_results.csv" },
    content = function(file) { write.csv(as.data.frame(model_ses()), file) }
  )
}

shinyApp(ui, server)