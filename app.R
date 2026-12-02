# ============================================================
# APLIKASI R SHINY: ANALISIS REGRESI LINEAR BERGANDA
# Metode: OLS, Ridge, WLS
# ============================================================

library(shiny)
library(shinydashboard)
library(ggplot2)
library(DT)
library(readr)
library(dplyr)
library(corrplot)
library(lmtest)
library(nortest)
library(car)
library(glmnet)
library(MASS)

# ============================================================
# UI
# ============================================================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(
    title = "RegStudy Analytics",
    titleWidth = 250
  ),
  
  dashboardSidebar(
    width = 250,
    sidebarMenu(
      id = "menu",
      menuItem("Beranda",                     tabName = "home",      icon = icon("home")),
      menuItem("Deskripsi & Eksplorasi Data", tabName = "deskripsi", icon = icon("table")),
      menuItem("Estimasi Parameter Model",    tabName = "estimasi",  icon = icon("calculator")),
      menuItem("Pengujian Hipotesis",         tabName = "hipotesis", icon = icon("check-circle")),
      menuItem("Pengujian Asumsi",            tabName = "asumsi",    icon = icon("tasks"))
    ),
    hr(),
    div(style = "padding: 0 15px;",
        h5(icon("upload"), " Input Data", style = "color: #b8c7ce; font-weight: bold;"),
        fileInput("file_input", label = NULL,
                  accept = c(".csv", ".xlsx"),
                  buttonLabel = "Pilih File",
                  placeholder = "Upload dataset Anda"),
        hr(),
        h5(icon("sliders-h"), " Pengaturan Model", style = "color: #b8c7ce; font-weight: bold;"),
        uiOutput("ui_variabel_y"),
        uiOutput("ui_variabel_x"),
        hr(),
        h5(icon("cogs"), " Metode Estimasi", style = "color: #b8c7ce; font-weight: bold;"),
        selectInput("metode", label = NULL,
                    choices = c(
                      "OLS (Ordinary Least Squares)" = "ols",
                      "Ridge Regression"             = "ridge",
                      "WLS (Weighted Least Squares)" = "wls"
                    ),
                    selected = "ols"),
        
        # Opsi tambahan untuk WLS
        conditionalPanel(
          condition = "input.metode == 'wls'",
          div(style = "margin-top:8px;",
              selectInput("wls_bobot", "Bobot WLS:",
                          choices = c(
                            "1 / |residual OLS|"         = "resid",
                            "1 / fitted²"                = "fitted2",
                            "1 / var(residual) per grup" = "var_grup"
                          ), selected = "resid")
          )
        ),
        
        actionButton("run_model", "Jalankan Model",
                     icon = icon("play"),
                     class = "btn-success btn-block",
                     style = "margin-top: 10px;")
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side { background-color: #f4f6f9; }
        .box { border-top: 3px solid #3c8dbc; }
        .highlight-box { background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
                         color: white; border-radius: 8px; padding: 15px; margin: 5px; }
        .highlight-box h3 { margin: 0; font-size: 28px; font-weight: bold; }
        .highlight-box p  { margin: 0; font-size: 13px; opacity: 0.9; }
        .stat-label { font-size: 12px; text-transform: uppercase; letter-spacing: 1px; }
        .skin-blue .main-header .logo { background-color: #1a237e; }
        .skin-blue .main-header .navbar { background-color: #283593; }
        .skin-blue .main-sidebar { background-color: #263238; }
        .info-ridge { background:#fff8e1; border-left:4px solid #f39c12;
                      padding:12px; border-radius:4px; margin-bottom:8px; }
        .prompt-box { background: #f0f4ff; border: 2px dashed #3c8dbc;
                      border-radius: 10px; padding: 40px 30px; text-align: center;
                      color: #555; margin: 20px 0; }
        .prompt-box-green { background: #f0fff4; border: 2px dashed #27ae60;
                            border-radius: 10px; padding: 40px 30px; text-align: center;
                            color: #555; margin: 20px 0; }
      "))
    ),
    
    tabItems(
      
      # ===== BERANDA =====
      tabItem(tabName = "home",
              fluidRow(
                column(12,
                       div(style = "background: linear-gradient(135deg, #1a237e 0%, #283593 50%, #3949ab 100%);
        color: white; border-radius: 12px; padding: 40px; margin-bottom: 20px; text-align: center;",
                           h1(icon("chart-line"), " RegStudy Analytics",
                              style = "font-size: 36px; font-weight: bold; margin-bottom: 10px;"),
                           h4("Aplikasi Dashboard Analisis Regresi Linear Berganda",
                              style = "font-weight: normal; opacity: 0.9;"),
                           p("Fleksibel untuk berbagai studi kasus — upload dataset Anda untuk memulai",
                             style = "opacity: 0.7; font-size: 14px;")
                       )
                )
              ),
              
              fluidRow(
                box(title = "Tentang Aplikasi", width = 8, status = "primary", solidHeader = TRUE,
                    icon = icon("info-circle"),
                    p(strong("RegStudy Analytics"), "adalah aplikasi berbasis R Shiny yang dirancang untuk
          melakukan analisis regresi linear berganda secara komprehensif dan interaktif."),
                    p("Aplikasi ini dapat digunakan untuk ", strong("berbagai studi kasus"), " dengan cara
          mengupload dataset CSV atau Excel Anda sendiri, lalu memilih variabel dependen dan
          independen secara bebas."),
                    hr(),
                    h4(icon("bullseye"), " Manfaat Aplikasi"),
                    tags$ul(
                      tags$li("Melakukan eksplorasi dan visualisasi data secara interaktif"),
                      tags$li("Mengestimasi parameter model regresi dengan metode OLS, Ridge, dan WLS"),
                      tags$li("Melakukan pengujian hipotesis yang disesuaikan per metode estimasi"),
                      tags$li("Menguji asumsi klasik regresi (normalitas, homoskedastisitas, multikolinearitas, autokorelasi)"),
                      tags$li("Mendukung upload data CSV/Excel untuk studi kasus apapun")
                    ),
                    hr(),
                    h4(icon("list-ol"), " Cara Penggunaan"),
                    tags$ol(
                      tags$li("Upload dataset Anda (CSV/Excel) melalui panel kiri"),
                      tags$li("Pilih variabel Y (dependen) dan variabel X (independen)"),
                      tags$li("Pilih metode estimasi yang diinginkan"),
                      tags$li("Klik tombol ", strong(icon("play"), " Jalankan Model")),
                      tags$li("Jelajahi hasil di tab Estimasi, Hipotesis, dan Asumsi")
                    )
                ),
                
                box(title = "Informasi Dataset", width = 4, status = "info", solidHeader = TRUE,
                    uiOutput("ui_info_dataset")
                )
              ),
              
              fluidRow(
                box(title = "Penyusun Aplikasi", width = 12, status = "success", solidHeader = TRUE,
                    p(strong("Mata Kuliah:"), " Komputasi Statistika Lanjut C  |  ",
                      strong("Program Studi:"), " Statistika"),
                    br(),
                    tags$table(
                      class = "table table-bordered table-striped table-hover",
                      style = "width:100%; font-size:14px;",
                      tags$thead(
                        tags$tr(
                          tags$th("No.", style = "width:5%; text-align:center;"),
                          tags$th("Nama"),
                          tags$th("NIM")
                        )
                      ),
                      tags$tbody(
                        tags$tr(tags$td("1", style="text-align:center;"),
                                tags$td("Refa Syahrania Ayu Safa"),
                                tags$td("24050123120017")),
                        tags$tr(tags$td("2", style="text-align:center;"),
                                tags$td("Putri Elza Kusuma Wardani"),
                                tags$td("24050123130070")),
                        tags$tr(tags$td("3", style="text-align:center;"),
                                tags$td("Chairunnisa Aqnesia Megumi"),
                                tags$td("24050123130098")),
                        tags$tr(tags$td("4", style="text-align:center;"),
                                tags$td("Akmal Ahmad Attallah"),
                                tags$td("24050123140207"))
                      )
                    )
                )
              )
            ),
      
      # ===== Tab lain =====
      tabItem(tabName = "deskripsi", uiOutput("ui_deskripsi_content")),
      tabItem(tabName = "estimasi",  uiOutput("ui_estimasi_content")),
      tabItem(tabName = "hipotesis", uiOutput("ui_hipotesis_content")),
      tabItem(tabName = "asumsi",    uiOutput("ui_asumsi_content"))
    )
  )
)

# ============================================================
# SERVER
# ============================================================
server <- function(input, output, session) {
  
  # ----------------------------------------------------------
  # STATUS
  # ----------------------------------------------------------
  data_tersedia <- reactive({ !is.null(input$file_input) })
  
  model_sudah_dijalankan <- reactiveVal(FALSE)
  
  observeEvent(input$run_model, {
    if (data_tersedia() && !is.null(input$var_y) && length(input$var_x) > 0) {
      model_sudah_dijalankan(TRUE)
    }
  })
  
  observeEvent(list(input$file_input, input$var_y, input$var_x,
                    input$metode, input$wls_bobot), {
    model_sudah_dijalankan(FALSE)
  }, ignoreInit = TRUE)
  
  # ----------------------------------------------------------
  # HELPER PANELS
  # ----------------------------------------------------------
  panel_belum_upload <- function() {
    fluidRow(column(12,
      div(class = "prompt-box",
          icon("cloud-upload-alt", style = "font-size:52px; color:#3c8dbc; margin-bottom:16px; display:block;"),
          h4("Belum Ada Dataset", style = "color:#3c8dbc; margin-bottom:8px;"),
          p("Upload file CSV atau Excel melalui panel kiri untuk menggunakan fitur ini."),
          p(em("Aplikasi mendukung berbagai studi kasus regresi linear berganda."),
            style = "color:#999; font-size:13px;")
      )
    ))
  }
  
  panel_belum_model <- function() {
    fluidRow(column(12,
      div(class = "prompt-box-green",
          icon("play-circle", style = "font-size:52px; color:#27ae60; margin-bottom:16px; display:block;"),
          h4("Model Belum Dijalankan", style = "color:#27ae60; margin-bottom:8px;"),
          p("Data sudah tersedia. Klik tombol ",
            tags$b(icon("play"), " Jalankan Model"), " di panel kiri untuk memulai analisis."),
          p(em("Pastikan variabel Y dan X sudah dipilih dengan benar."),
            style = "color:#999; font-size:13px;")
      )
    ))
  }
  
  # ----------------------------------------------------------
  # LOAD DATA
  # ----------------------------------------------------------
  data_aktif <- reactive({
    req(data_tersedia())
    ext <- tools::file_ext(input$file_input$name)
    df  <- if (ext == "csv") {
      read_csv(input$file_input$datapath, show_col_types = FALSE)
    } else {
      readxl::read_excel(input$file_input$datapath)
    }
    df <- as.data.frame(df)
    for (col in names(df)) {
      if (is.character(df[[col]])) df[[col]] <- as.numeric(as.factor(df[[col]]))
    }
    df
  })
  
  # ----------------------------------------------------------
  # UI VARIABEL
  # ----------------------------------------------------------
  output$ui_variabel_y <- renderUI({
    req(data_tersedia())
    df       <- data_aktif()
    num_cols <- names(df)[sapply(df, is.numeric)]
    selectInput("var_y", "Variabel Y (Dependen):",
                choices  = num_cols,
                selected = num_cols[length(num_cols)])
  })
  
  output$ui_variabel_x <- renderUI({
    req(data_tersedia(), input$var_y)
    df       <- data_aktif()
    num_cols <- names(df)[sapply(df, is.numeric)]
    def_x    <- num_cols[num_cols != input$var_y]
    checkboxGroupInput("var_x", "Variabel X (Independen):",
                       choices = def_x, selected = def_x)
  })
  
  # ----------------------------------------------------------
  # MODEL REACTIVES
  # ----------------------------------------------------------
  model_ols <- eventReactive(input$run_model, {
    req(data_tersedia(), input$var_y, input$var_x)
    df          <- data_aktif()
    formula_str <- paste(paste0("`", input$var_y, "`"), "~",
                         paste(paste0("`", input$var_x, "`"), collapse = " + "))
    lm(as.formula(formula_str), data = df)
  })
  
  model_ridge <- eventReactive(input$run_model, {
    req(data_tersedia(), input$var_y, input$var_x, input$metode == "ridge")
    df    <- data_aktif()
    X     <- as.matrix(df[, input$var_x, drop = FALSE])
    Y     <- df[[input$var_y]]
    cv    <- cv.glmnet(X, Y, alpha = 0, nfolds = 10)
    list(cv = cv, lambda_opt = cv$lambda.min)
  })
  
  model_wls <- eventReactive(input$run_model, {
    req(data_tersedia(), input$var_y, input$var_x, input$metode == "wls")
    df          <- data_aktif()
    formula_str <- paste(paste0("`", input$var_y, "`"), "~",
                         paste(paste0("`", input$var_x, "`"), collapse = " + "))
    ols_fit     <- lm(as.formula(formula_str), data = df)
    bm          <- if (!is.null(input$wls_bobot)) input$wls_bobot else "resid"
    w <- switch(bm,
                "resid"    = 1 / (abs(residuals(ols_fit)) + 1e-6),
                "fitted2"  = 1 / (fitted(ols_fit)^2 + 1e-6),
                "var_grup" = {
                  n   <- nrow(df)
                  grp <- cut(fitted(ols_fit), breaks = min(10, floor(n/20)), labels = FALSE)
                  grp[is.na(grp)] <- 1
                  vg  <- tapply(residuals(ols_fit), grp, var)
                  1 / (vg[grp] + 1e-6)
                }
    )
    lm(as.formula(formula_str), data = df, weights = w)
  })
  
  model_regresi <- eventReactive(input$run_model, {
    req(data_tersedia(), input$var_y, input$var_x)
    switch(input$metode,
           "ols"   = model_ols(),
           "wls"   = model_wls(),
           "ridge" = model_ols()
    )
  })
  
  # ===========================================================
  # BERANDA: Informasi Dataset
  # ===========================================================
  output$ui_info_dataset <- renderUI({
    if (!data_tersedia()) {
      div(style = "text-align:center; padding:20px 10px; color:#777;",
          icon("database", style = "font-size:44px; color:#b8c7ce; margin-bottom:14px; display:block;"),
          h5("Belum Ada Dataset", style = "color:#aaa;"),
          p("Upload file CSV atau Excel melalui panel kiri.", style = "font-size:13px;"),
          hr(),
          p(icon("file-csv"), " CSV (.csv)", style = "font-size:12px; margin:4px 0;"),
          p(icon("file-excel"), " Excel (.xlsx)", style = "font-size:12px; margin:4px 0;")
      )
    } else {
      df    <- data_aktif()
      var_y <- if (!is.null(input$var_y)) input$var_y else names(df)[ncol(df)]
      var_x <- if (!is.null(input$var_x) && length(input$var_x) > 0)
                 input$var_x else names(df)[-ncol(df)]
      tagList(
        h5(icon("database"), " ", input$file_input$name),
        tags$table(class = "table table-condensed",
                   tags$tr(tags$td("Jumlah Observasi"), tags$td(strong(format(nrow(df), big.mark=".")))),
                   tags$tr(tags$td("Jumlah Variabel"),  tags$td(strong(ncol(df)))),
                   tags$tr(tags$td("Variabel Y"),       tags$td(strong(var_y))),
                   tags$tr(tags$td("Jumlah Prediktor"), tags$td(strong(paste(length(var_x), "variabel"))))
        ),
        hr(),
        h5(icon("list"), " Variabel Prediktor:"),
        tags$ol(lapply(var_x, tags$li))
      )
    }
  })
  
  # ===========================================================
  # DESKRIPSI & EKSPLORASI
  # ===========================================================
  output$ui_deskripsi_content <- renderUI({
    if (!data_tersedia()) return(panel_belum_upload())
    tagList(
      fluidRow(
        valueBoxOutput("vbox_n",      width = 3),
        valueBoxOutput("vbox_var",    width = 3),
        valueBoxOutput("vbox_mean_y", width = 3),
        valueBoxOutput("vbox_sd_y",   width = 3)
      ),
      fluidRow(
        box(title = "Tabel Data", width = 12, status = "primary", solidHeader = TRUE, collapsible = TRUE,
            DTOutput("tabel_data"))
      ),
      fluidRow(
        box(title = "Statistik Deskriptif", width = 6, status = "info",    solidHeader = TRUE,
            tableOutput("tabel_deskriptif")),
        box(title = "Matriks Korelasi",     width = 6, status = "warning", solidHeader = TRUE,
            plotOutput("plot_korelasi", height = "320px"))
      ),
      fluidRow(
        box(title = "Distribusi Variabel Y", width = 6, status = "primary", solidHeader = TRUE,
            plotOutput("plot_hist_y", height = "280px")),
        box(title = "Scatter Plot: X vs Y",  width = 6, status = "primary", solidHeader = TRUE,
            uiOutput("ui_pilih_x_scatter"),
            plotOutput("plot_scatter", height = "240px"))
      )
    )
  })
  
  output$vbox_n <- renderValueBox({
    req(data_tersedia())
    valueBox(nrow(data_aktif()), "Jumlah Observasi", icon = icon("database"), color = "blue")
  })
  output$vbox_var <- renderValueBox({
    req(data_tersedia())
    valueBox(ncol(data_aktif()), "Jumlah Variabel", icon = icon("columns"), color = "green")
  })
  output$vbox_mean_y <- renderValueBox({
    req(data_tersedia(), input$var_y)
    valueBox(round(mean(data_aktif()[[input$var_y]], na.rm=TRUE), 2),
             paste("Rata-rata", input$var_y), icon = icon("chart-bar"), color = "orange")
  })
  output$vbox_sd_y <- renderValueBox({
    req(data_tersedia(), input$var_y)
    valueBox(round(sd(data_aktif()[[input$var_y]], na.rm=TRUE), 2),
             paste("Std. Dev", input$var_y), icon = icon("ruler"), color = "purple")
  })
  
  output$tabel_data <- renderDT({
    req(data_tersedia())
    datatable(data_aktif(), options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$tabel_deskriptif <- renderTable({
    req(data_tersedia())
    df       <- data_aktif()
    num_cols <- names(df)[sapply(df, is.numeric)]
    t(sapply(df[, num_cols, drop=FALSE], function(x)
      c(N = length(x), Min = round(min(x),2), Maks = round(max(x),2),
        Mean = round(mean(x),2), Median = round(median(x),2), SD = round(sd(x),2))
    ))
  }, rownames = TRUE)
  
  output$plot_korelasi <- renderPlot({
    req(data_tersedia())
    df       <- data_aktif()
    num_cols <- names(df)[sapply(df, is.numeric)]
    cor_mat  <- cor(df[, num_cols], use = "complete.obs")
    corrplot(cor_mat, method = "color", type = "upper", tl.cex = 0.75,
             addCoef.col = "black", number.cex = 0.65, tl.col = "black")
  })
  
  output$plot_hist_y <- renderPlot({
    req(data_tersedia(), input$var_y)
    df <- data_aktif()
    ggplot(df, aes_string(x = paste0("`", input$var_y, "`"))) +
      geom_histogram(fill = "#3c8dbc", color = "white", bins = 30, alpha = 0.85) +
      geom_density(aes(y = after_stat(count) * (max(df[[input$var_y]]) - min(df[[input$var_y]])) / 30),
                   color = "#e74c3c", linewidth = 1, linetype = "dashed") +
      labs(title = paste("Distribusi", input$var_y), x = input$var_y, y = "Frekuensi") +
      theme_minimal(base_size = 13)
  })
  
  output$ui_pilih_x_scatter <- renderUI({
    req(data_tersedia(), input$var_x)
    selectInput("x_scatter", "Pilih Variabel X:", choices = input$var_x, selected = input$var_x[1])
  })
  
  output$plot_scatter <- renderPlot({
    req(data_tersedia(), input$x_scatter, input$var_y)
    df <- data_aktif()
    ggplot(df, aes_string(x = paste0("`", input$x_scatter, "`"),
                          y = paste0("`", input$var_y, "`"))) +
      geom_point(alpha = 0.3, color = "#3c8dbc", size = 1.5) +
      geom_smooth(method = "lm", color = "#e74c3c", se = TRUE) +
      labs(title = paste(input$x_scatter, "vs", input$var_y),
           x = input$x_scatter, y = input$var_y) +
      theme_minimal(base_size = 13)
  })
  
  # ===========================================================
  # ESTIMASI PARAMETER
  # ===========================================================
  output$ui_estimasi_content <- renderUI({
    if (!data_tersedia())          return(panel_belum_upload())
    if (!model_sudah_dijalankan()) return(panel_belum_model())
    tagList(
      fluidRow(
        valueBoxOutput("vbox_r2",    width = 3),
        valueBoxOutput("vbox_r2adj", width = 3),
        valueBoxOutput("vbox_fstat", width = 3),
        valueBoxOutput("vbox_sse",   width = 3)
      ),
      fluidRow(
        box(title = "Persamaan Model Regresi", width = 12, status = "primary", solidHeader = TRUE,
            verbatimTextOutput("persamaan_model"))
      ),
      fluidRow(uiOutput("ui_info_metode")),
      fluidRow(
        box(title = uiOutput("judul_tabel_koef"), width = 7, status = "primary", solidHeader = TRUE,
            tableOutput("tabel_koef")),
        box(title = "ANOVA Table", width = 5, status = "info", solidHeader = TRUE,
            DTOutput("tabel_anova"))
      ),
      fluidRow(
        box(title = "Plot Koefisien Regresi", width = 6, status = "warning", solidHeader = TRUE,
            plotOutput("plot_koef",   height = "280px")),
        box(title = "Fitted vs Actual",       width = 6, status = "success", solidHeader = TRUE,
            plotOutput("plot_fitted", height = "280px"))
      ),
      fluidRow(uiOutput("ui_plot_ekstra"))
    )
  })
  
  output$ui_info_metode <- renderUI({
    req(model_sudah_dijalankan())
    switch(input$metode,
           "ridge" = box(
             title = "Tentang Ridge Regression", width = 12, status = "warning", solidHeader = TRUE,
             p(strong("Ridge Regression"), "menambahkan penalti L2 (λ·Σβ²) pada fungsi loss OLS."),
             p("Berguna untuk mengatasi ", strong("multikolinearitas"), ". Tidak mengeliminasi variabel,
               namun mengecilkan koefisien mendekati nol."),
             p(strong("λ optimal"), " dipilih via Cross-Validation 10-fold.")
           ),
           "wls" = {
             bl <- switch(input$wls_bobot,
                          "resid"    = "1 / |residual OLS|",
                          "fitted2"  = "1 / fitted²",
                          "var_grup" = "1 / var(residual) per grup")
             box(title = "Tentang WLS (Weighted Least Squares)", width = 12, status = "primary", solidHeader = TRUE,
                 p(strong("WLS"), " memberikan bobot berbeda tiap observasi untuk mengatasi ",
                   strong("heteroskedastisitas"), "."),
                 p(strong("Formula:"), " β̂_WLS = (XᵀWX)⁻¹ XᵀWY, W = matriks bobot diagonal."),
                 p(strong("Skema bobot:"), em(bl)))
           },
           NULL
    )
  })
  
  output$judul_tabel_koef <- renderUI({
    paste("Hasil Estimasi Parameter (",
          switch(input$metode,
                 "ols"   = "OLS",
                 "ridge" = "Ridge (λ optimal)",
                 "wls"   = "WLS"),
          ")")
  })
  
  get_koef_df <- reactive({
    req(model_sudah_dijalankan())
    switch(input$metode,
           "ols" = , "wls" = {
             m  <- model_regresi()
             sm <- summary(m)$coefficients
             df_k <- as.data.frame(sm)
             df_k$Variabel <- rownames(df_k)
             df_k <- df_k[, c("Variabel","Estimate","Std. Error","t value","Pr(>|t|)")]
             names(df_k) <- c("Variabel","Estimasi (β)","Std. Error","t-hitung","p-value")
             df_k$`Signifikan?` <- ifelse(df_k$`p-value` < 0.05, "Ya ✓", "Tidak")
             df_k
           },
           "ridge" = {
             gl  <- model_ridge()
             cm  <- as.matrix(coef(gl$cv, s = gl$lambda_opt))
             data.frame(Variabel = rownames(cm), `Estimasi (β)` = round(cm[,1], 6), check.names = FALSE)
           }
    )
  })
  
  output$vbox_r2 <- renderValueBox({
    req(model_sudah_dijalankan())
    m   <- model_ols()
    lbl <- if (input$metode == "ridge") "R² (basis OLS)" else "R² (R-Squared)"
    valueBox(round(summary(m)$r.squared, 4), lbl, icon = icon("percentage"), color = "blue")
  })
  output$vbox_r2adj <- renderValueBox({
    req(model_sudah_dijalankan())
    m   <- model_ols()
    lbl <- if (input$metode == "ridge") "Adj. R² (basis OLS)" else "Adjusted R²"
    valueBox(round(summary(m)$adj.r.squared, 4), lbl, icon = icon("adjust"), color = "green")
  })
  output$vbox_fstat <- renderValueBox({
    req(model_sudah_dijalankan())
    if (input$metode == "ridge") {
      valueBox(round(model_ridge()$lambda_opt, 6), "λ optimal (Ridge)", icon = icon("sliders-h"), color = "orange")
    } else {
      f <- summary(model_regresi())$fstatistic
      valueBox(round(f[1], 2), "F-Statistik", icon = icon("calculator"), color = "orange")
    }
  })
  output$vbox_sse <- renderValueBox({
    req(model_sudah_dijalankan())
    valueBox(round(sum(residuals(model_regresi())^2), 2), "SSE", icon = icon("minus-circle"), color = "red")
  })
  
  output$persamaan_model <- renderText({
    req(model_sudah_dijalankan())
    switch(input$metode,
           "ols" = , "wls" = {
             m  <- model_regresi()
             cf <- round(coef(m), 4)
             terms <- paste(sapply(2:length(cf), function(i)
               paste0(ifelse(cf[i]>=0," + "," - "), abs(cf[i]), " * ", names(cf)[i])), collapse="")
             lbl <- if (input$metode=="wls") paste0("WLS\nSkema bobot: ", input$wls_bobot) else "OLS"
             paste0("[Metode: ", lbl, "]\n\nŶ = ", cf[1], terms,
                    "\n\nDimana Ŷ = ", input$var_y, " (nilai prediksi)")
           },
           "ridge" = {
             gl <- model_ridge()
             cm <- as.matrix(coef(gl$cv, s = gl$lambda_opt))
             cf <- round(cm[,1], 4)
             terms <- paste(sapply(2:length(cf), function(i)
               paste0(ifelse(cf[i]>=0," + "," - "), abs(cf[i]), " * ", rownames(cm)[i])), collapse="")
             paste0("[Metode: Ridge | λ optimal = ", round(gl$lambda_opt,6), "]\n\nŶ = ",
                    cf[1], terms, "\n\nDimana Ŷ = ", input$var_y, " (nilai prediksi)",
                    "\n\nCatatan: Koefisien Ridge bersifat biased — untuk prediksi, bukan inferensi.",
                    "\nUji-t / uji-F klasik tidak berlaku.")
           }
    )
  })
  
  output$tabel_koef  <- renderTable({ req(model_sudah_dijalankan()); get_koef_df() }, digits = 4)
  
  output$tabel_anova <- renderDT({
    m  <- model_ols()
    av <- anova(m)
    
    df_out <- data.frame(
      Sumber = rownames(av),
      SS     = round(av$`Sum Sq`, 2),
      df     = av$Df,
      MS     = round(av$`Mean Sq`, 2),
      `F-hitung` = if ("F value" %in% colnames(av)) round(av$`F value`, 2) else NA,
      `p-value`  = if ("Pr(>F)" %in% colnames(av)) round(av$`Pr(>F)`, 4) else NA,
      check.names = FALSE
    )
    
    datatable(
      df_out,
      options = list(
        scrollX = TRUE,
        pageLength = 6,
        autoWidth = TRUE,
        dom = 't'
      ),
      rownames = FALSE
    )
  })
  
  output$plot_koef <- renderPlot({
    req(model_sudah_dijalankan())
    switch(input$metode,
           "ols" = , "wls" = {
             m  <- model_regresi()
             cf <- as.data.frame(summary(m)$coefficients)[-1,]
             cf$Variabel <- rownames(cf)
             cf$Warna    <- ifelse(cf$Estimate > 0, "Positif", "Negatif")
             lbl <- if (input$metode=="wls") "WLS" else "OLS"
             ggplot(cf, aes(x=reorder(Variabel,Estimate), y=Estimate, fill=Warna)) +
               geom_col(alpha=0.85) +
               geom_errorbar(aes(ymin=Estimate-1.96*`Std. Error`, ymax=Estimate+1.96*`Std. Error`), width=0.3) +
               coord_flip() +
               scale_fill_manual(values=c("Positif"="#27ae60","Negatif"="#e74c3c")) +
               labs(title=paste("Koefisien ±95% CI (",lbl,")"), x="", y="Nilai Koefisien") +
               theme_minimal(base_size=12) + theme(legend.title=element_blank())
           },
           "ridge" = {
             gl <- model_ridge()
             cm <- as.matrix(coef(gl$cv, s=gl$lambda_opt))[-1,,drop=FALSE]
             df_cf <- data.frame(Variabel=rownames(cm), Koefisien=cm[,1],
                                 Warna=ifelse(cm[,1]>0,"Positif","Negatif"))
             ggplot(df_cf, aes(x=reorder(Variabel,Koefisien), y=Koefisien, fill=Warna)) +
               geom_col(alpha=0.85) + coord_flip() +
               scale_fill_manual(values=c("Positif"="#27ae60","Negatif"="#e74c3c")) +
               labs(title="Koefisien Ridge (λ optimal)\n[Shrinkage — bukan untuk inferensi]",
                    x="", y="Nilai Koefisien", fill="") +
               theme_minimal(base_size=12)
           }
    )
  })
  
  output$plot_fitted <- renderPlot({
    req(model_sudah_dijalankan())
    m       <- model_regresi()
    df_plot <- data.frame(Aktual=fitted(m)+residuals(m), Prediksi=fitted(m))
    ggplot(df_plot, aes(x=Aktual, y=Prediksi)) +
      geom_point(alpha=0.2, color="#3c8dbc", size=1) +
      geom_abline(slope=1, intercept=0, color="red", linetype="dashed", linewidth=1) +
      labs(title="Nilai Aktual vs Prediksi", x="Nilai Aktual", y="Nilai Prediksi") +
      theme_minimal(base_size=13)
  })
  
  output$ui_plot_ekstra <- renderUI({
    req(model_sudah_dijalankan())
    if (input$metode == "ridge") {
      fluidRow(box(title="Cross-Validation Plot — Ridge (Pemilihan λ Optimal)",
                   width=12, status="primary", solidHeader=TRUE,
                   plotOutput("plot_cv_lambda", height="320px")))
    } else if (input$metode == "wls") {
      fluidRow(
        box(title="Distribusi Bobot WLS", width=6, status="primary", solidHeader=TRUE,
            plotOutput("plot_wls_weights", height="300px")),
        box(title="Perbandingan Residual: OLS vs WLS", width=6, status="warning", solidHeader=TRUE,
            plotOutput("plot_wls_resid_compare", height="300px"))
      )
    }
  })
  
  output$plot_cv_lambda <- renderPlot({
    req(model_sudah_dijalankan(), input$metode=="ridge")
    gl    <- model_ridge()
    cv    <- gl$cv
    df_cv <- data.frame(log_lambda=log(cv$lambda), mse=cv$cvm, upper=cv$cvup, lower=cv$cvlo)
    ggplot(df_cv, aes(x=log_lambda, y=mse)) +
      geom_line(color="#3c8dbc", linewidth=1) +
      geom_ribbon(aes(ymin=lower, ymax=upper), alpha=0.2, fill="#3c8dbc") +
      geom_vline(xintercept=log(gl$lambda_opt), color="red", linetype="dashed", linewidth=1) +
      annotate("text", x=log(gl$lambda_opt), y=max(df_cv$upper),
               label=paste0("λ optimal\n= ",round(gl$lambda_opt,5)),
               color="red", hjust=-0.1, size=4) +
      labs(title="Ridge — MSE Cross-Validation vs log(λ)", x="log(λ)", y="MSE (CV)") +
      theme_minimal(base_size=13)
  })
  
  output$plot_wls_weights <- renderPlot({
    req(model_sudah_dijalankan(), input$metode=="wls")
    ggplot(data.frame(Bobot=model_wls()$weights), aes(x=Bobot)) +
      geom_histogram(fill="#3498db", color="white", bins=40, alpha=0.85) +
      labs(title="Distribusi Bobot WLS", x="Nilai Bobot", y="Frekuensi") +
      theme_minimal(base_size=13)
  })
  
  output$plot_wls_resid_compare <- renderPlot({
    req(model_sudah_dijalankan(), input$metode=="wls")
    df_cmp <- data.frame(Fitted=fitted(model_ols()),
                         Resid_OLS=residuals(model_ols()),
                         Resid_WLS=residuals(model_wls()))
    df_long <- reshape(df_cmp, varying=c("Resid_OLS","Resid_WLS"), v.names="Residual",
                       timevar="Metode", times=c("OLS","WLS"), direction="long")
    ggplot(df_long, aes(x=Fitted, y=Residual, color=Metode)) +
      geom_point(alpha=0.15, size=0.8) +
      geom_hline(yintercept=0, linetype="dashed") +
      scale_color_manual(values=c("OLS"="#e74c3c","WLS"="#27ae60")) +
      labs(title="Residual: OLS vs WLS", x="Fitted Values", y="Residual") +
      theme_minimal(base_size=13)
  })
  
  # ===========================================================
  # PENGUJIAN HIPOTESIS
  # ===========================================================
  output$ui_hipotesis_content <- renderUI({
    if (!data_tersedia())          return(panel_belum_upload())
    if (!model_sudah_dijalankan()) return(panel_belum_model())
    tagList(
      uiOutput("ui_hipotesis_header"),
      uiOutput("ui_panel_uji_f"),
      uiOutput("ui_panel_uji_t")
    )
  })
  
  output$ui_hipotesis_header <- renderUI({
    req(model_sudah_dijalankan())
    if (input$metode == "ridge") {
      fluidRow(box(title="Catatan Metodologis — Ridge Regression",
                   width=12, status="warning", solidHeader=TRUE,
        div(class="info-ridge",
            h4(icon("exclamation-triangle"), " Uji Hipotesis Klasik Tidak Berlaku untuk Ridge"),
            p("Ridge menghasilkan estimator ", strong("biased by design"), ". Penalti L2 mengecilkan
               koefisien sehingga tidak lagi unbiased. Uji-t dan uji-F standar tidak valid secara inferensial."),
            tags$ul(
              tags$li(strong("Uji-F simultan:"), " tidak tersedia untuk Ridge."),
              tags$li(strong("Uji-t parsial:"),  " tidak tersedia untuk Ridge."),
              tags$li(strong("Alternatif:"), " bootstrap confidence interval, atau gunakan OLS jika tujuan adalah inferensi.")
            ),
            p(em("Ridge paling tepat untuk ", strong("prediksi dengan multikolinearitas tinggi"), "."))
        )
      ))
    } else {
      fluidRow(box(
        title = paste0("Dasar Inferensi — ",
                       switch(input$metode,
                              "ols" = "OLS (Ordinary Least Squares)",
                              "wls" = "WLS (Weighted Least Squares)")),
        width=12, status="info", solidHeader=TRUE,
        p(switch(input$metode,
                 "ols" = "OLS memenuhi asumsi Gauss-Markov. Estimator BLUE. Uji-t dan uji-F berlaku penuh.",
                 "wls" = "WLS adalah perluasan OLS dengan bobot diagonal. Uji-t/uji-F berlaku valid setelah pembobotan."
        ))
      ))
    }
  })
  
  output$ui_panel_uji_f <- renderUI({
    req(model_sudah_dijalankan())
    if (input$metode == "ridge") return(NULL)
    fluidRow(box(
      title="Uji F (Simultan) — Apakah model signifikan secara keseluruhan?",
      width=12, status="primary", solidHeader=TRUE,
      fluidRow(
        column(4, div(style="background:#e3f2fd;border-radius:8px;padding:15px;text-align:center;",
                      h4("Hipotesis"),
                      p(strong("H₀:"), " β₁ = β₂ = ... = βk = 0"),
                      p(strong("H₁:"), " Minimal satu βi ≠ 0"))),
        column(4, tableOutput("tabel_uji_f")),
        column(4, uiOutput("kesimpulan_f"))
      )
    ))
  })
  
  output$ui_panel_uji_t <- renderUI({
    req(model_sudah_dijalankan())
    if (input$metode == "ridge") return(NULL)
    fluidRow(box(
      title="Uji t (Parsial) — Signifikansi masing-masing prediktor",
      width=12, status="info", solidHeader=TRUE,
      p("Hipotesis: H₀: βi = 0  vs  H₁: βi ≠ 0, untuk setiap prediktor i"),
      tableOutput("tabel_uji_t"),
      br(),
      plotOutput("plot_pvalue", height="260px")
    ))
  })
  
  output$tabel_uji_f <- renderTable({
    req(model_sudah_dijalankan(), input$metode != "ridge")
    m    <- model_regresi()
    f    <- summary(m)$fstatistic
    pval <- pf(f[1], f[2], f[3], lower.tail=FALSE)
    data.frame(Statistik=c("F-hitung","df1 (pembilang)","df2 (penyebut)","p-value"),
               Nilai=c(round(f[1],4), f[2], f[3], format.pval(pval,digits=4)))
  })
  
  output$kesimpulan_f <- renderUI({
    req(model_sudah_dijalankan(), input$metode != "ridge")
    m    <- model_regresi()
    f    <- summary(m)$fstatistic
    pval <- pf(f[1], f[2], f[3], lower.tail=FALSE)
    if (pval < 0.05)
      div(style="background:#d4edda;border-radius:8px;padding:15px;color:#155724;",
          h4(icon("check-circle"), " Tolak H₀"),
          p("p-value < 0.05. Model berpengaruh signifikan secara keseluruhan pada α = 5%."))
    else
      div(style="background:#f8d7da;border-radius:8px;padding:15px;color:#721c24;",
          h4(icon("times-circle"), " Gagal Tolak H₀"),
          p("p-value ≥ 0.05. Tidak cukup bukti model signifikan secara keseluruhan."))
  })
  
  output$tabel_uji_t <- renderTable({
    req(model_sudah_dijalankan(), input$metode != "ridge")
    m  <- model_regresi()
    cf <- as.data.frame(summary(m)$coefficients)
    cf$Variabel <- rownames(cf)
    df_out <- cf[-1, c("Variabel","Estimate","t value","Pr(>|t|)")]
    names(df_out) <- c("Variabel","Koefisien β","t-hitung","p-value")
    df_out$`Keputusan (α=5%)` <- ifelse(df_out$`p-value` < 0.05, "Tolak H₀ ✓", "Gagal Tolak H₀")
    df_out$Interpretasi <- ifelse(df_out$`p-value` < 0.05, "Berpengaruh signifikan", "Tidak signifikan")
    df_out
  }, digits=4)
  
  output$plot_pvalue <- renderPlot({
    req(model_sudah_dijalankan(), input$metode != "ridge")
    cf <- as.data.frame(summary(model_regresi())$coefficients)[-1,]
    cf$Variabel   <- rownames(cf)
    cf$pval       <- cf$`Pr(>|t|)`
    cf$Signifikan <- cf$pval < 0.05
    ggplot(cf, aes(x=reorder(Variabel,-pval), y=pval, fill=Signifikan)) +
      geom_col(alpha=0.85) +
      geom_hline(yintercept=0.05, color="red", linetype="dashed", linewidth=1) +
      coord_flip() +
      scale_fill_manual(values=c("TRUE"="#27ae60","FALSE"="#e74c3c"),
                        labels=c("Tidak Signifikan","Signifikan")) +
      annotate("text", x=0.6, y=0.06, label="α = 0.05", color="red", size=4) +
      labs(title="p-value Uji t per Variabel", x="", y="p-value", fill="") +
      theme_minimal(base_size=12)
  })
  
  # ===========================================================
  # PENGUJIAN ASUMSI
  # ===========================================================
  output$ui_asumsi_content <- renderUI({
    if (!data_tersedia())          return(panel_belum_upload())
    if (!model_sudah_dijalankan()) return(panel_belum_model())
    tagList(
      uiOutput("ui_asumsi_konteks"),
      fluidRow(
        box(title="0. Uji Linearitas (Ramsey RESET)",
            width=12, status="info", solidHeader=TRUE,
            tableOutput("tabel_reset"),
            uiOutput("ket_reset")
        )
      ),
      fluidRow(
        box(title="1. Uji Normalitas Residual (Lilliefors)",
            width=6, status="primary", solidHeader=TRUE,
            plotOutput("plot_qq",height="240px"), br(),
            tableOutput("tabel_normalitas"), uiOutput("ket_normalitas")),
        box(title="2. Uji Homoskedastisitas (Breusch-Pagan)",
            width=6, status="warning", solidHeader=TRUE,
            plotOutput("plot_resid",height="240px"), br(),
            tableOutput("tabel_bp"), uiOutput("ket_bp"))
      ),
      fluidRow(
        box(title="3. Uji Multikolinearitas (VIF)",
            width=6, status="info", solidHeader=TRUE,
            tableOutput("tabel_vif"), uiOutput("ket_vif"),
            plotOutput("plot_vif",height="220px")),
        box(title="4. Uji Autokorelasi (Durbin-Watson)",
            width=6, status="danger", solidHeader=TRUE,
            plotOutput("plot_acf",height="240px"), br(),
            tableOutput("tabel_dw"), uiOutput("ket_dw"))
      )
    )
  })
  
  output$ui_asumsi_konteks <- renderUI({
    req(model_sudah_dijalankan())
    msg <- switch(input$metode,
      "ols"   = list(warna="#d4edda", tw="#155724", ikon="check-circle",
                     judul="OLS — Semua asumsi klasik wajib terpenuhi",
                     isi="Seluruh asumsi Gauss-Markov (linearitas, normalitas, homoskedastisitas, non-autokorelasi,
     non-multikolinearitas) harus dipenuhi agar estimator BLUE dan uji hipotesis valid.
     Hubungan antara variabel independen dan dependen diasumsikan linear."),
      "ridge" = list(warna="#fff3cd", tw="#856404", ikon="exclamation-triangle",
                     judul="Ridge — Uji asumsi ditampilkan berbasis OLS (referensi diagnostik)",
                     isi="Ridge tahan terhadap multikolinearitas. Namun, karena merupakan pengembangan dari regresi linear,
     asumsi linearitas tetap berlaku. Hubungan antara variabel independen dan dependen tetap diasumsikan linear.
     Uji normalitas dan homoskedastisitas kurang kritis karena Ridge berfokus pada prediksi."),
      "wls"   = list(warna="#cce5ff", tw="#004085", ikon="info-circle",
                     judul="WLS — Heteroskedastisitas adalah asumsi yang dilonggarkan",
                     isi="WLS dirancang untuk data heteroskedastis. Normalitas residual (setelah pembobotan)
                          dan non-autokorelasi tetap perlu dicek.")
    )
    fluidRow(column(12,
      div(style=paste0("background:",msg$warna,";color:",msg$tw,
                       ";border-radius:8px;padding:14px;margin-bottom:16px;"),
          h4(icon(msg$ikon), " ", msg$judul), p(msg$isi))
    ))
  })
  
  output$tabel_reset <- renderTable({
    req(model_regresi())
    
    reset <- resettest(model_regresi(), power = 2:3)
    
    data.frame(
      Uji = "Ramsey RESET",
      Statistik = round(reset$statistic, 4),
      df = reset$parameter,
      `p-value` = format.pval(reset$p.value, digits = 4),
      Keputusan = ifelse(reset$p.value > 0.05,
                         "Model Linear ✓",
                         "Model Tidak Linear ✗")
    )
  })
  
  output$ket_reset <- renderUI({
    reset <- resettest(model_regresi(), power = 2:3)
    
    if (reset$p.value > 0.05) {
      div(style="background:#d4edda;padding:10px;border-radius:6px;color:#155724;",
          icon("check"),
          " Tidak ada bukti ketidaklinearan. Model linear sudah sesuai.")
    } else {
      div(style="background:#f8d7da;padding:10px;border-radius:6px;color:#721c24;",
          icon("times"),
          " Terdapat indikasi hubungan tidak linear. Pertimbangkan transformasi variabel atau model non-linear.")
    }
  })
  
  output$plot_qq <- renderPlot({
    req(model_sudah_dijalankan())
    ggplot(data.frame(resid=residuals(model_regresi())), aes(sample=resid)) +
      stat_qq(color="#3c8dbc", alpha=0.4, size=1) +
      stat_qq_line(color="red", linewidth=1) +
      labs(title="Q-Q Plot Residual", x="Kuantil Teoritis", y="Kuantil Sampel") +
      theme_minimal(base_size=13)
  })
  
  output$tabel_normalitas <- renderTable({
    req(model_sudah_dijalankan())
    rv <- residuals(model_regresi())
    rs <- if (length(rv) > 5000) sample(rv, 5000) else rv
    t  <- lillie.test(rs)
    data.frame(Uji="Lilliefors (Kolmogorov-Smirnov)",
               Statistik=round(t$statistic,4),
               `p-value`=format.pval(t$p.value,digits=4),
               Keputusan=ifelse(t$p.value>0.05,"Normal ✓","Tidak Normal ✗"),
               check.names=FALSE)
  })
  
  output$ket_normalitas <- renderUI({
    req(model_sudah_dijalankan())
    r <- residuals(model_regresi())
    if (length(r) > 5000) r <- sample(r, 5000)
    t <- lillie.test(r)
    if (t$p.value > 0.05)
      div(style="background:#d4edda;padding:10px;border-radius:6px;color:#155724;",
          icon("check"), " Residual berdistribusi normal (p-value > 0.05).")
    else
      div(style="background:#fff3cd;padding:10px;border-radius:6px;color:#856404;",
          icon("exclamation-triangle"),
          " Residual tidak normal. Dengan n besar, CLT memastikan estimasi tetap asimtotik valid.")
  })
  
  output$plot_resid <- renderPlot({
    req(model_sudah_dijalankan())
    m    <- model_regresi()
    df_r <- data.frame(Fitted=fitted(m), Residual=residuals(m))
    ggplot(df_r, aes(x=Fitted, y=Residual)) +
      geom_point(alpha=0.2, color="#e67e22", size=1) +
      geom_hline(yintercept=0, color="red", linetype="dashed", linewidth=1) +
      geom_smooth(se=FALSE, color="blue", linewidth=0.7) +
      labs(title="Residual vs Fitted (Homoskedastisitas)", x="Fitted Values", y="Residual") +
      theme_minimal(base_size=13)
  })
  
  output$tabel_bp <- renderTable({
    req(model_sudah_dijalankan())
    bp <- bptest(model_regresi())
    data.frame(Uji="Breusch-Pagan", Statistik=round(bp$statistic,4),
               df=bp$parameter, `p-value`=format.pval(bp$p.value,digits=4),
               Keputusan=ifelse(bp$p.value>0.05,"Homoskedastis ✓","Heteroskedastis ✗"),
               check.names=FALSE)
  })
  
  output$ket_bp <- renderUI({
    req(model_sudah_dijalankan())
    bp <- bptest(model_regresi())
    if (bp$p.value > 0.05)
      div(style="background:#d4edda;padding:10px;border-radius:6px;color:#155724;",
          icon("check"), " Varians residual homogen (Homoskedastisitas terpenuhi).")
    else {
      saran <- switch(input$metode,
                      "ols"   = "Pertimbangkan transformasi atau beralih ke WLS.",
                      "wls"   = "Coba ganti skema bobot WLS.",
                      "ridge" = "Ridge tidak memperbaiki heteroskedastisitas — pertimbangkan WLS.")
      div(style="background:#f8d7da;padding:10px;border-radius:6px;color:#721c24;",
          icon("times"), paste(" Terdapat heteroskedastisitas.", saran))
    }
  })
  
  output$tabel_vif <- renderTable({
    req(model_sudah_dijalankan())
    m <- model_regresi()
    if (length(coef(m)) > 2) {
      v <- vif(m)
      data.frame(Variabel=names(v), VIF=round(v,4),
                 Keputusan=ifelse(v<10,"Tidak Multikolinear ✓","Multikolinear ✗"))
    } else {
      data.frame(Info="VIF membutuhkan minimal 2 prediktor.")
    }
  })
  
  output$ket_vif <- renderUI({
    req(model_sudah_dijalankan())
    m <- model_regresi()
    if (length(coef(m)) > 2) {
      v <- vif(m)
      if (all(v < 10))
        div(style="background:#d4edda;padding:10px;border-radius:6px;color:#155724;",
            icon("check"), " Semua VIF < 10. Tidak ada multikolinearitas.")
      else {
        saran <- if (input$metode=="ridge")
          "Ridge cocok untuk menangani multikolinearitas — koefisien tetap stabil meski VIF tinggi."
        else "Pertimbangkan menghapus variabel yang berkolinear, atau gunakan Ridge Regression."
        div(style="background:#f8d7da;padding:10px;border-radius:6px;color:#721c24;",
            icon("times"), paste(" Terdapat multikolinearitas (VIF ≥ 10).", saran))
      }
    }
  })
  
  output$plot_vif <- renderPlot({
    req(model_sudah_dijalankan())
    m <- model_regresi()
    if (length(coef(m)) > 2) {
      v      <- vif(m)
      df_vif <- data.frame(Variabel=names(v), VIF=v)
      ggplot(df_vif, aes(x=reorder(Variabel,VIF), y=VIF,
                         fill=ifelse(VIF>=10,"Tinggi","Normal"))) +
        geom_col(alpha=0.85) +
        geom_hline(yintercept=10, color="red", linetype="dashed", linewidth=1) +
        coord_flip() +
        scale_fill_manual(values=c("Normal"="#27ae60","Tinggi"="#e74c3c")) +
        annotate("text", x=0.6, y=10.3, label="VIF = 10", color="red", size=4) +
        labs(title="Nilai VIF per Prediktor", x="", y="VIF", fill="") +
        theme_minimal(base_size=12)
    }
  })
  
  output$plot_acf <- renderPlot({
    req(model_sudah_dijalankan())
    m        <- model_regresi()
    acf_data <- acf(residuals(m), lag.max=20, plot=FALSE)
    df_acf   <- data.frame(Lag=acf_data$lag[-1], ACF=acf_data$acf[-1])
    ci       <- qnorm(0.975) / sqrt(length(residuals(m)))
    ggplot(df_acf, aes(x=Lag, y=ACF)) +
      geom_bar(stat="identity", fill="#9b59b6", alpha=0.8, width=0.4) +
      geom_hline(yintercept=c(ci,-ci), color="blue", linetype="dashed") +
      geom_hline(yintercept=0, color="black") +
      labs(title="ACF Plot Residual", x="Lag", y="Autokorelasi") +
      theme_minimal(base_size=13)
  })
  
  output$tabel_dw <- renderTable({
    req(model_sudah_dijalankan())
    
    if (input$metode == "wls") {
      # Pakai alternatif: Breusch-Godfrey test
      bg <- bgtest(model_regresi())
      
      data.frame(
        Uji = "Breusch-Godfrey (Autokorelasi)",
        Statistik = round(bg$statistic, 4),
        df = bg$parameter,
        `p-value` = format.pval(bg$p.value, digits = 4),
        Keputusan = ifelse(bg$p.value > 0.05,
                           "Tidak Ada Autokorelasi ✓",
                           "Ada Autokorelasi ✗"),
        check.names = FALSE
      )
      
    } else {
      # OLS tetap pakai DW
      dw <- dwtest(model_regresi())
      
      data.frame(
        Uji = "Durbin-Watson",
        `DW-Statistik` = round(dw$statistic, 4),
        `p-value` = format.pval(dw$p.value, digits = 4),
        Keputusan = ifelse(dw$p.value > 0.05,
                           "Tidak Ada Autokorelasi ✓",
                           "Ada Autokorelasi ✗"),
        check.names = FALSE
      )
    }
  })
  
  output$ket_dw <- renderUI({
    req(model_sudah_dijalankan())
    
    if (input$metode == "wls") {
      bg <- bgtest(model_regresi())
      
      if (bg$p.value > 0.05)
        div(style="background:#d4edda;padding:10px;border-radius:6px;color:#155724;",
            icon("check"), " Tidak terdapat autokorelasi (Breusch-Godfrey, p-value > 0.05).")
      else
        div(style="background:#f8d7da;padding:10px;border-radius:6px;color:#721c24;",
            icon("times"),
            " Terdapat autokorelasi. WLS tidak mengatasi autokorelasi — pertimbangkan GLS atau model time series.")
      
    } else {
      dw <- dwtest(model_regresi())
      
      if (dw$p.value > 0.05)
        div(style="background:#d4edda;padding:10px;border-radius:6px;color:#155724;",
            icon("check"), " Tidak terdapat autokorelasi (p-value > 0.05).")
      else
        div(style="background:#f8d7da;padding:10px;border-radius:6px;color:#721c24;",
            icon("times"),
            " Terdapat autokorelasi. Pertimbangkan transformasi atau model lain.")
    }
  })
}

# JALANKAN APLIKASI
shinyApp(ui = ui, server = server)
