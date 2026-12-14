# ==============================================================================
# Forecasting Shiny Module UI & Server (Assignment 2)
# Covers Stationary, Trend, Seasonal, and Box-Jenkins Forecasting Methods
# ==============================================================================

forecasting_ui <- function(id) {
  ns <- NS(id)
  
  sidebarLayout(
    sidebarPanel(
      width = 4,
      
      h4("1. Data Input"),
      radioButtons(
        ns("data_source"),
        "Data source:",
        choices = c(
          "Upload Excel / CSV file" = "upload",
          "Use built-in sample data (for testing)" = "sample"
        ),
        selected = "upload"
      ),
      
      conditionalPanel(
        condition = "input.data_source == 'upload'",
        ns = ns,
        fileInput(
          ns("file"),
          "Upload Excel (.xlsx, .xls) or CSV (.csv)",
          accept = c(".xlsx", ".xls", ".csv")
        )
      ),
      
      selectInput(ns("series_col"), "Select series column:", choices = NULL),
      numericInput(ns("horizon"), "Forecast horizon (h future periods):", value = 4, min = 1, max = 50, step = 1),
      
      hr(),
      h4("2. Forecasting Method"),
      selectInput(
        ns("method"),
        "Choose method:",
        choices = list(
          "Stationary Series" = c(
            "Moving Average (MA)" = "ma",
            "Weighted Moving Average (WMA)" = "wma",
            "Simple Exponential Smoothing (SES)" = "ses",
            "Seasonal Factors (Quick & Dirty)" = "sf"
          ),
          "Trend Series" = c(
            "Holt's Method (Double Exp. Smoothing)" = "holt"
          ),
          "Seasonal Series" = c(
            "Seasonal Decomposition (Moving Averages)" = "decomp",
            "Winters' Method (Triple Exp. Smoothing)" = "winters"
          ),
          "Box-Jenkins" = c(
            "AR (Autoregressive)" = "bj_ar",
            "MA (Moving Average)" = "bj_ma",
            "ARMA" = "bj_arma",
            "ARIMA" = "bj_arima"
          )
        ),
        selected = "ma"
      ),
      
      hr(),
      h4("3. Method Parameters"),
      
      # --- Moving Average ---
      conditionalPanel(
        condition = "input.method == 'ma'",
        ns = ns,
        radioButtons(
          ns("ma_mode"), "Parameter selection:",
          choices = c("Enter manually" = "manual", "Search best N" = "auto"),
          selected = "manual"
        ),
        conditionalPanel(
          condition = "input.ma_mode == 'manual'",
          ns = ns,
          numericInput(ns("ma_n"), "N (number of past periods):", value = 3, min = 1, step = 1)
        ),
        conditionalPanel(
          condition = "input.ma_mode == 'auto'",
          ns = ns,
          selectInput(ns("ma_crit"), "Optimization criterion:", choices = c("MAD", "MSE", "MAPE"))
        )
      ),
      
      # --- Weighted Moving Average ---
      conditionalPanel(
        condition = "input.method == 'wma'",
        ns = ns,
        radioButtons(
          ns("wma_mode"), "Parameter selection:",
          choices = c("Enter weights manually" = "manual", "Search best weights" = "auto"),
          selected = "manual"
        ),
        conditionalPanel(
          condition = "input.wma_mode == 'manual'",
          ns = ns,
          textInput(ns("wma_weights"), "Weights (most recent first, comma-separated):", value = "0.5, 0.3, 0.2"),
          helpText("Weights are automatically normalized to sum to 1.")
        ),
        conditionalPanel(
          condition = "input.wma_mode == 'auto'",
          ns = ns,
          numericInput(ns("wma_auto_n"), "Number of periods (N):", value = 3, min = 2, max = 12, step = 1),
          selectInput(ns("wma_crit"), "Optimization criterion:", choices = c("MAD", "MSE", "MAPE"))
        )
      ),
      
      # --- Simple Exponential Smoothing ---
      conditionalPanel(
        condition = "input.method == 'ses'",
        ns = ns,
        radioButtons(
          ns("ses_mode"), "Parameter selection:",
          choices = c("Enter alpha manually" = "manual", "Search best alpha" = "auto"),
          selected = "manual"
        ),
        conditionalPanel(
          condition = "input.ses_mode == 'manual'",
          ns = ns,
          numericInput(ns("ses_alpha"), "Alpha (0 < alpha < 1):", value = 0.2, min = 0.01, max = 0.99, step = 0.05)
        ),
        conditionalPanel(
          condition = "input.ses_mode == 'auto'",
          ns = ns,
          selectInput(ns("ses_crit"), "Optimization criterion:", choices = c("MAD", "MSE", "MAPE"))
        ),
        radioButtons(
          ns("ses_init_mode"), "Initial level (S0):",
          choices = c("Estimate via regression" = "reg", "Enter manually" = "manual"),
          selected = "reg"
        ),
        conditionalPanel(
          condition = "input.ses_init_mode == 'manual'",
          ns = ns,
          numericInput(ns("ses_init_level"), "Manual initial level (S0):", value = 100)
        )
      ),
      
      # --- Seasonal Factors (Quick & Dirty) ---
      conditionalPanel(
        condition = "input.method == 'sf'",
        ns = ns,
        radioButtons(
          ns("sf_mode"), "Season length (m):",
          choices = c("Enter manually" = "manual", "Search best m" = "auto"),
          selected = "manual"
        ),
        conditionalPanel(
          condition = "input.sf_mode == 'manual'",
          ns = ns,
          numericInput(ns("sf_m"), "Season length (m):", value = 4, min = 2, max = 24, step = 1)
        ),
        conditionalPanel(
          condition = "input.sf_mode == 'auto'",
          ns = ns,
          selectInput(ns("sf_crit"), "Optimization criterion:", choices = c("MAD", "MSE", "MAPE"))
        )
      ),
      
      # --- Holt's Method ---
      conditionalPanel(
        condition = "input.method == 'holt'",
        ns = ns,
        radioButtons(
          ns("holt_mode"), "Parameter selection:",
          choices = c("Enter manually" = "manual", "Search best alpha & beta" = "auto"),
          selected = "manual"
        ),
        conditionalPanel(
          condition = "input.holt_mode == 'manual'",
          ns = ns,
          numericInput(ns("holt_alpha"), "Alpha (level, 0-1):", value = 0.2, min = 0.01, max = 0.99, step = 0.05),
          numericInput(ns("holt_beta"), "Beta (trend, 0-1):", value = 0.1, min = 0.01, max = 0.99, step = 0.05)
        ),
        conditionalPanel(
          condition = "input.holt_mode == 'auto'",
          ns = ns,
          selectInput(ns("holt_crit"), "Optimization criterion:", choices = c("MAD", "MSE", "MAPE"))
        ),
        radioButtons(
          ns("holt_init_mode"), "Initial level & slope:",
          choices = c("Estimate via regression" = "reg", "Enter manually" = "manual"),
          selected = "reg"
        ),
        conditionalPanel(
          condition = "input.holt_init_mode == 'manual'",
          ns = ns,
          numericInput(ns("holt_init_level"), "Manual initial level (S0):", value = 100),
          numericInput(ns("holt_init_slope"), "Manual initial slope (G0):", value = 0)
        )
      ),
      
      # --- Seasonal Decomposition ---
      conditionalPanel(
        condition = "input.method == 'decomp'",
        ns = ns,
        radioButtons(
          ns("decomp_type"), "Decomposition model:",
          choices = c("Multiplicative" = "multiplicative", "Additive" = "additive"),
          selected = "multiplicative"
        ),
        radioButtons(
          ns("decomp_mode"), "Season length (m):",
          choices = c("Enter manually" = "manual", "Search best m" = "auto"),
          selected = "manual"
        ),
        conditionalPanel(
          condition = "input.decomp_mode == 'manual'",
          ns = ns,
          numericInput(ns("decomp_m"), "Season length (m):", value = 4, min = 2, max = 24, step = 1)
        ),
        conditionalPanel(
          condition = "input.decomp_mode == 'auto'",
          ns = ns,
          selectInput(ns("decomp_crit"), "Optimization criterion:", choices = c("MAD", "MSE", "MAPE"))
        )
      ),
      
      # --- Winters' Method ---
      conditionalPanel(
        condition = "input.method == 'winters'",
        ns = ns,
        radioButtons(
          ns("winters_type"), "Seasonality model:",
          choices = c("Multiplicative" = "multiplicative", "Additive" = "additive"),
          selected = "multiplicative"
        ),
        numericInput(ns("winters_m"), "Season length (m):", value = 4, min = 2, max = 24, step = 1),
        radioButtons(
          ns("winters_mode"), "Parameter selection:",
          choices = c("Enter manually" = "manual", "Search best alpha, beta, gamma" = "auto"),
          selected = "manual"
        ),
        conditionalPanel(
          condition = "input.winters_mode == 'manual'",
          ns = ns,
          numericInput(ns("winters_alpha"), "Alpha (level, 0-1):", value = 0.2, min = 0.01, max = 0.99, step = 0.05),
          numericInput(ns("winters_beta"), "Beta (trend, 0-1):", value = 0.1, min = 0.01, max = 0.99, step = 0.05),
          numericInput(ns("winters_gamma"), "Gamma (seasonal, 0-1):", value = 0.2, min = 0.01, max = 0.99, step = 0.05)
        ),
        conditionalPanel(
          condition = "input.winters_mode == 'auto'",
          ns = ns,
          selectInput(ns("winters_crit"), "Optimization criterion:", choices = c("MAD", "MSE", "MAPE"))
        ),
        radioButtons(
          ns("winters_init_mode"), "Initial level & slope:",
          choices = c("Estimate via regression" = "reg", "Enter manually" = "manual"),
          selected = "reg"
        ),
        conditionalPanel(
          condition = "input.winters_init_mode == 'manual'",
          ns = ns,
          numericInput(ns("winters_init_level"), "Manual initial level (S0):", value = 100),
          numericInput(ns("winters_init_slope"), "Manual initial slope (G0):", value = 0)
        )
      ),
      
      # --- Box-Jenkins (AR, MA, ARMA, ARIMA) ---
      conditionalPanel(
        condition = "input.method == 'bj_ar' || input.method == 'bj_ma' || input.method == 'bj_arma' || input.method == 'bj_arima'",
        ns = ns,
        radioButtons(
          ns("bj_mode"), "Order selection:",
          choices = c("Enter order manually" = "manual", "Search best order" = "auto"),
          selected = "manual"
        ),
        conditionalPanel(
          condition = "input.bj_mode == 'manual'",
          ns = ns,
          conditionalPanel(
            condition = "input.method == 'bj_ar' || input.method == 'bj_arma' || input.method == 'bj_arima'",
            ns = ns,
            numericInput(ns("bj_p"), "AR order (p):", value = 1, min = 0, max = 6, step = 1)
          ),
          conditionalPanel(
            condition = "input.method == 'bj_arima'",
            ns = ns,
            numericInput(ns("bj_d"), "Differencing order (d):", value = 1, min = 0, max = 2, step = 1)
          ),
          conditionalPanel(
            condition = "input.method == 'bj_ma' || input.method == 'bj_arma' || input.method == 'bj_arima'",
            ns = ns,
            numericInput(ns("bj_q"), "MA order (q):", value = 1, min = 0, max = 6, step = 1)
          )
        ),
        conditionalPanel(
          condition = "input.bj_mode == 'auto'",
          ns = ns,
          selectInput(ns("bj_crit"), "Selection criterion:", choices = c("AIC", "MAD", "MSE", "MAPE")),
          numericInput(ns("bj_max_order"), "Maximum order (p, q):", value = 3, min = 1, max = 5, step = 1)
        )
      )
    ),
    
    mainPanel(
      width = 8,
      uiOutput(ns("summary_header")),
      tabsetPanel(
        id = ns("results_tabs"),
        tabPanel(
          "Forecast & Plot",
          br(),
          plotOutput(ns("fc_plot"), height = "400px"),
          fluidRow(
            column(
              6,
              h4("Error Measures"),
              tableOutput(ns("error_table"))
            ),
            column(
              6,
              h4("Future Forecasts"),
              tableOutput(ns("future_table"))
            )
          ),
          uiOutput(ns("extra_info_ui"))
        ),
        tabPanel(
          "Period-by-Period Table",
          br(),
          tableOutput(ns("period_table"))
        ),
        tabPanel(
          "Model Details & Diagnostics",
          br(),
          uiOutput(ns("diagnostics_ui"))
        )
      )
    )
  )
}

forecasting_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Built-in sample dataset (quarterly demand with trend & seasonality)
    sample_df <- data.frame(
      Period = 1:24,
      Stationary_Demand = c(
        240, 231, 220, 245, 238, 226, 234, 242,
        229, 235, 248, 233, 227, 241, 236, 229,
        244, 238, 232, 246, 239, 228, 235, 243
      ),
      Trend_Seasonal_Demand = c(
        120, 150, 210, 140, 135, 168, 232, 158,
        152, 185, 255, 174, 168, 204, 280, 192,
        185, 224, 305, 210, 202, 244, 330, 228
      )
    )
    
    raw_data <- reactive({
      if (input$data_source == "sample") {
        return(sample_df)
      }
      req(input$file)
      read_series_file(input$file$datapath, input$file$name)
    })
    
    observeEvent(raw_data(), {
      df <- raw_data()
      cols <- get_numeric_columns(df)
      # Prefer a column not named Period/Time/Index if available
      non_id <- cols[!tolower(cols) %in% c("period", "time", "t", "id", "index", "month", "quarter", "year")]
      default_col <- if (length(non_id) > 0) non_id[1] else if (length(cols) > 0) cols[1] else ""
      updateSelectInput(session, "series_col", choices = cols, selected = default_col)
    })
    
    series_data <- reactive({
      df <- raw_data()
      req(df, input$series_col)
      validate(need(input$series_col %in% names(df), "Please select a valid numeric column."))
      y <- extract_numeric_series(df, input$series_col)
      validate(need(length(y) >= 6, "The selected series must contain at least 6 numeric observations."))
      y
    })
    
    # Pre-fill manual initial level/slope inputs with regression estimates when series changes
    observeEvent(series_data(), {
      y <- series_data()
      reg <- fit_init_regression(y)
      updateNumericInput(session, "ses_init_level", value = round(reg$level, 2))
      updateNumericInput(session, "holt_init_level", value = round(reg$level, 2))
      updateNumericInput(session, "holt_init_slope", value = round(reg$slope, 2))
      updateNumericInput(session, "winters_init_level", value = round(reg$level, 2))
      updateNumericInput(session, "winters_init_slope", value = round(reg$slope, 2))
    })
    
    # Core model execution reactive
    model_result <- reactive({
      y <- series_data()
      h <- suppressWarnings(as.integer(input$horizon))
      if (is.na(h) || h < 1) h <- 1L
      m_type <- input$method
      
      search_tbl <- NULL
      extra_note <- NULL
      
      res <- tryCatch({
        if (m_type == "ma") {
          if (input$ma_mode == "auto") {
            sr <- search_moving_average(y, criterion = input$ma_crit)
            search_tbl <- sr$table
            extra_note <- sprintf("Optimal N found by %s: N = %d", input$ma_crit, sr$best_N)
            fc_moving_average(y, N = sr$best_N, h = h)
          } else {
            fc_moving_average(y, N = input$ma_n, h = h)
          }
          
        } else if (m_type == "wma") {
          if (input$wma_mode == "auto") {
            sr <- search_weighted_ma(y, N = input$wma_auto_n, criterion = input$wma_crit)
            extra_note <- sprintf(
              "Optimal weights (%s): %s",
              input$wma_crit,
              paste(sprintf("%.4f", sr$best_weights), collapse = ", ")
            )
            fc_weighted_ma(y, weights = sr$best_weights, h = h)
          } else {
            w_raw <- suppressWarnings(as.numeric(trimws(strsplit(input$wma_weights, ",")[[1]])))
            validate(need(length(w_raw) >= 1 && !any(is.na(w_raw)),
                          "Enter valid comma-separated numbers for weights (e.g., 0.5, 0.3, 0.2)."))
            fc_weighted_ma(y, weights = w_raw, h = h)
          }
          
        } else if (m_type == "ses") {
          init_l <- if (input$ses_init_mode == "manual") input$ses_init_level else NULL
          if (input$ses_mode == "auto") {
            sr <- search_ses(y, init_level = init_l, criterion = input$ses_crit)
            extra_note <- sprintf("Optimal alpha found by %s: alpha = %.2f", input$ses_crit, sr$best_alpha)
            fc_ses(y, alpha = sr$best_alpha, init_level = init_l, h = h)
          } else {
            fc_ses(y, alpha = input$ses_alpha, init_level = init_l, h = h)
          }
          
        } else if (m_type == "sf") {
          if (input$sf_mode == "auto") {
            sr <- search_seasonal_factors(y, criterion = input$sf_crit)
            search_tbl <- sr$table
            extra_note <- sprintf("Optimal season length found by %s: m = %d", input$sf_crit, sr$best_m)
            fc_seasonal_factors(y, m = sr$best_m, h = h)
          } else {
            fc_seasonal_factors(y, m = input$sf_m, h = h)
          }
          
        } else if (m_type == "holt") {
          init_l <- if (input$holt_init_mode == "manual") input$holt_init_level else NULL
          init_s <- if (input$holt_init_mode == "manual") input$holt_init_slope else NULL
          if (input$holt_mode == "auto") {
            sr <- search_holt(y, init_level = init_l, init_slope = init_s, criterion = input$holt_crit)
            extra_note <- sprintf(
              "Optimal parameters (%s): alpha = %.4f, beta = %.4f",
              input$holt_crit, sr$best_alpha, sr$best_beta
            )
            fc_holt(y, alpha = sr$best_alpha, beta = sr$best_beta,
                    init_level = init_l, init_slope = init_s, h = h)
          } else {
            fc_holt(y, alpha = input$holt_alpha, beta = input$holt_beta,
                    init_level = init_l, init_slope = init_s, h = h)
          }
          
        } else if (m_type == "decomp") {
          if (input$decomp_mode == "auto") {
            sr <- search_seasonal_decomp(y, type = input$decomp_type, criterion = input$decomp_crit)
            search_tbl <- sr$table
            extra_note <- sprintf("Optimal season length found by %s: m = %d", input$decomp_crit, sr$best_m)
            fc_seasonal_decomp(y, m = sr$best_m, type = input$decomp_type, h = h)
          } else {
            fc_seasonal_decomp(y, m = input$decomp_m, type = input$decomp_type, h = h)
          }
          
        } else if (m_type == "winters") {
          init_l <- if (input$winters_init_mode == "manual") input$winters_init_level else NULL
          init_s <- if (input$winters_init_mode == "manual") input$winters_init_slope else NULL
          if (input$winters_mode == "auto") {
            sr <- search_winters(y, m = input$winters_m, init_level = init_l,
                                 init_slope = init_s, type = input$winters_type,
                                 criterion = input$winters_crit)
            extra_note <- sprintf(
              "Optimal parameters (%s): alpha = %.4f, beta = %.4f, gamma = %.4f",
              input$winters_crit, sr$best_alpha, sr$best_beta, sr$best_gamma
            )
            fc_winters(y, m = input$winters_m,
                       alpha = sr$best_alpha, beta = sr$best_beta, gamma = sr$best_gamma,
                       init_level = init_l, init_slope = init_s,
                       type = input$winters_type, h = h)
          } else {
            fc_winters(y, m = input$winters_m,
                       alpha = input$winters_alpha, beta = input$winters_beta, gamma = input$winters_gamma,
                       init_level = init_l, init_slope = init_s,
                       type = input$winters_type, h = h)
          }
          
        } else if (m_type %in% c("bj_ar", "bj_ma", "bj_arma", "bj_arima")) {
          bj_family <- switch(
            m_type,
            "bj_ar" = "AR",
            "bj_ma" = "MA",
            "bj_arma" = "ARMA",
            "bj_arima" = "ARIMA"
          )
          if (input$bj_mode == "auto") {
            max_o <- max(1L, min(5L, as.integer(input$bj_max_order)))
            sr <- search_boxjenkins(y, model_type = bj_family, criterion = input$bj_crit,
                                    max_p = max_o, max_d = 2, max_q = max_o)
            search_tbl <- utils::head(sr$table, 10)
            extra_note <- sprintf(
              "Best %s order by %s: (p = %d, d = %d, q = %d)",
              bj_family, input$bj_crit, sr$best_p, sr$best_d, sr$best_q
            )
            fc_boxjenkins(y, p = sr$best_p, d = sr$best_d, q = sr$best_q, h = h)
          } else {
            p_val <- if (m_type %in% c("bj_ar", "bj_arma", "bj_arima")) input$bj_p else 0L
            d_val <- if (m_type == "bj_arima") input$bj_d else 0L
            q_val <- if (m_type %in% c("bj_ma", "bj_arma", "bj_arima")) input$bj_q else 0L
            fc_boxjenkins(y, p = p_val, d = d_val, q = q_val, h = h)
          }
        }
      }, error = function(e) {
        validate(need(FALSE, paste("Calculation error:", e$message)))
      })
      
      res$search_table <- search_tbl
      res$extra_note <- extra_note
      res$method_code <- m_type
      res
    })
    
    # Summary Header
    output$summary_header <- renderUI({
      res <- model_result()
      tagList(
        h3(res$method),
        if (!is.null(res$extra_note)) {
          tags$p(style = "color: #1f5a99; font-weight: bold;", res$extra_note)
        }
      )
    })
    
    # Main Forecast Plot
    output$fc_plot <- renderPlot({
      res <- model_result()
      y <- res$actual
      fit <- res$fitted
      fut <- res$future
      n <- length(y)
      h <- length(fut)
      
      all_vals <- c(y, fit, fut)
      if (!is.null(res$future_lower)) {
        all_vals <- c(all_vals, res$future_lower, res$future_upper)
      }
      ylim_rng <- range(all_vals, na.rm = TRUE)
      pad <- diff(ylim_rng) * 0.08
      if (pad == 0) pad <- 1
      ylim_rng <- c(ylim_rng[1] - pad, ylim_rng[2] + pad)
      
      plot(
        seq_len(n), y,
        type = "o", pch = 16, col = "#333333", lwd = 1.6,
        xlim = c(1, n + h), ylim = ylim_rng,
        xlab = "Period", ylab = input$series_col,
        main = paste("Actual Series vs.", res$method)
      )
      grid(col = "gray88", lty = "dotted")
      
      # Fitted line
      lines(seq_len(n), fit, type = "o", pch = 17, col = "#1f77b4", lty = 2, lwd = 1.6)
      
      # 95% CI band for Box-Jenkins
      fut_x <- (n + 1):(n + h)
      if (!is.null(res$future_lower) && !is.null(res$future_upper)) {
        polygon(
          c(fut_x, rev(fut_x)),
          c(res$future_lower, rev(res$future_upper)),
          col = grDevices::rgb(0.85, 0.37, 0.01, alpha = 0.15),
          border = NA
        )
      }
      
      # Future forecasts
      lines(fut_x, fut, type = "o", pch = 17, col = "#d95f02", lwd = 2)
      
      legend(
        "topleft",
        legend = c("Actual", "Fitted Forecast", "Future Forecast"),
        col = c("#333333", "#1f77b4", "#d95f02"),
        lty = c(1, 2, 1), pch = c(16, 17, 17), lwd = c(1.6, 1.6, 2),
        bty = "n"
      )
    })
    
    # Error Measures Table (MAD, MSE, MAPE)
    output$error_table <- renderTable({
      res <- model_result()
      data.frame(
        Measure = c("MAD", "MSE", "MAPE (%)"),
        Value = round(c(res$errors$MAD, res$errors$MSE, res$errors$MAPE), 3),
        "Periods Evaluated" = rep(res$errors$evaluated, 3),
        check.names = FALSE
      )
    }, striped = TRUE, bordered = TRUE, hover = TRUE)
    
    # Future Forecasts Table
    output$future_table <- renderTable({
      res <- model_result()
      n <- length(res$actual)
      h <- length(res$future)
      df <- data.frame(
        Period = (n + 1):(n + h),
        Forecast = round(res$future, 3),
        check.names = FALSE
      )
      if (!is.null(res$future_lower)) {
        df[["Lower 95%"]] <- round(res$future_lower, 3)
        df[["Upper 95%"]] <- round(res$future_upper, 3)
      }
      df
    }, striped = TRUE, bordered = TRUE, hover = TRUE)
    
    # Extra info below tables on tab 1 (Initial values / Box-Jenkins params / Seasonal factors)
    output$extra_info_ui <- renderUI({
      res <- model_result()
      mc <- res$method_code
      
      if (mc %in% c("bj_ar", "bj_ma", "bj_arma", "bj_arima")) {
        tagList(
          hr(),
          h4("Box-Jenkins Parameter Estimates"),
          tags$p(sprintf("AIC: %s | Residual Variance (sigma^2): %.4f",
                         ifelse(is.na(res$aic), "N/A", sprintf("%.3f", res$aic)),
                         res$sigma2)),
          tableOutput(ns("bj_param_table")),
          h4("ACF and PACF Plots"),
          plotOutput(ns("bj_acf_plot"), height = "340px")
        )
      } else if (mc %in% c("ses", "holt", "winters")) {
        p <- res$params
        init_txt <- if (mc == "ses") {
          sprintf("Initial Level (S0) = %.3f | Alpha = %.4f", p$init_level, p$alpha)
        } else if (mc == "holt") {
          sprintf("Initial Level (S0) = %.3f | Initial Slope (G0) = %.3f | Alpha = %.4f | Beta = %.4f",
                  p$init_level, p$init_slope, p$alpha, p$beta)
        } else {
          sprintf("Initial Level (S0) = %.3f | Initial Slope (G0) = %.3f | Alpha = %.4f | Beta = %.4f | Gamma = %.4f",
                  p$init_level, p$init_slope, p$alpha, p$beta, p$gamma)
        }
        tagList(
          hr(),
          h4("Initial Values & Smoothing Constants"),
          tags$p(init_txt),
          if (mc == "winters") tagList(h4("Seasonal Factors"), tableOutput(ns("factors_table")))
        )
      } else if (mc %in% c("sf", "decomp")) {
        tagList(
          hr(),
          if (mc == "decomp") {
            tags$p(sprintf("Linear Trend on Deseasonalized Series: T(t) = %.3f + %.3f * t",
                           res$trend_intercept, res$trend_slope))
          },
          h4("Seasonal Factors"),
          tableOutput(ns("factors_table"))
        )
      } else if (mc == "wma") {
        tagList(
          hr(),
          h4("Normalized Weights Used (Most Recent First)"),
          tags$p(paste(sprintf("w%d = %.4f", seq_along(res$params$weights), res$params$weights), collapse = " | "))
        )
      } else {
        NULL
      }
    })
    
    # Period-by-period Table
    output$period_table <- renderTable({
      res <- model_result()
      y <- res$actual
      f <- res$fitted
      n <- length(y)
      h <- length(res$future)
      
      err <- f - y
      abs_err <- abs(err)
      sq_err <- err^2
      ape <- ifelse(abs(y) > 1e-12, abs(err / y) * 100, NA_real_)
      
      df_hist <- data.frame(
        Period = seq_len(n),
        "Actual (D)" = round(y, 3),
        "Forecast (F)" = round(f, 3),
        "Error (F - D)" = round(err, 3),
        "|Error|" = round(abs_err, 3),
        "Error^2" = round(sq_err, 3),
        "APE (%)" = round(ape, 2),
        check.names = FALSE
      )
      
      df_fut <- data.frame(
        Period = (n + 1):(n + h),
        "Actual (D)" = rep(NA_real_, h),
        "Forecast (F)" = round(res$future, 3),
        "Error (F - D)" = rep(NA_real_, h),
        "|Error|" = rep(NA_real_, h),
        "Error^2" = rep(NA_real_, h),
        "APE (%)" = rep(NA_real_, h),
        check.names = FALSE
      )
      
      rbind(df_hist, df_fut)
    }, striped = TRUE, bordered = TRUE, hover = TRUE, na = "")
    
    # Seasonal Factors Table
    output$factors_table <- renderTable({
      res <- model_result()
      if (!is.null(res$final_factors)) {
        data.frame(
          Season = seq_along(res$final_factors),
          "Initial Factor" = round(res$init_factors, 4),
          "Final Factor" = round(res$final_factors, 4),
          check.names = FALSE
        )
      } else if (!is.null(res$factors)) {
        data.frame(
          Season = seq_along(res$factors),
          "Seasonal Factor" = round(res$factors, 4),
          check.names = FALSE
        )
      }
    }, striped = TRUE, bordered = TRUE)
    
    # Box-Jenkins Parameter Estimates Table
    output$bj_param_table <- renderTable({
      res <- model_result()
      req(res$param_table)
      res$param_table
    }, striped = TRUE, bordered = TRUE)
    
    # Box-Jenkins ACF & PACF Plot (Series / Differenced Series)
    output$bj_acf_plot <- renderPlot({
      res <- model_result()
      y <- res$actual
      d <- if (!is.null(res$params$d)) res$params$d else 0L
      y_work <- if (d > 0 && length(y) > d + 2) diff(y, differences = d) else y
      lbl <- if (d > 0) sprintf("Differenced Series (d = %d)", d) else "Original Series"
      
      old_par <- par(mfrow = c(1, 2), mar = c(4.5, 4, 3, 1.5))
      on.exit(par(old_par), add = TRUE)
      stats::acf(y_work, main = paste("ACF -", lbl))
      stats::pacf(y_work, main = paste("PACF -", lbl))
    })
    
    # Residual ACF & PACF Plot for Box-Jenkins Diagnostics Tab
    output$bj_resid_plot <- renderPlot({
      res <- model_result()
      req(res$residuals)
      old_par <- par(mfrow = c(1, 2), mar = c(4.5, 4, 3, 1.5))
      on.exit(par(old_par), add = TRUE)
      stats::acf(res$residuals, na.action = na.pass, main = "Residual ACF")
      stats::pacf(res$residuals, na.action = na.pass, main = "Residual PACF")
    })
    
    # Decomposition Plot
    output$decomp_plot <- renderPlot({
      res <- model_result()
      req(res$trend, res$deseasonalized)
      n <- length(res$actual)
      old_par <- par(mfrow = c(2, 1), mar = c(3.5, 4, 2.5, 1))
      on.exit(par(old_par), add = TRUE)
      plot(seq_len(n), res$actual, type = "l", col = "gray50", lwd = 1.5,
           xlab = "Period", ylab = "Value", main = "Actual vs. Centered Moving Average (CMA)")
      lines(seq_len(n), res$cma, col = "#1f77b4", lwd = 2)
      legend("topleft", c("Actual", "CMA"), col = c("gray50", "#1f77b4"), lwd = c(1.5, 2), bty = "n")
      
      plot(seq_len(n), res$deseasonalized, type = "l", col = "#2ca02c", lwd = 1.5,
           xlab = "Period", ylab = "Value", main = "Deseasonalized Series & Linear Trend")
      lines(seq_len(n), res$trend, col = "#d62728", lwd = 2, lty = 2)
      legend("topleft", c("Deseasonalized", "Linear Trend"), col = c("#2ca02c", "#d62728"),
             lwd = c(1.5, 2), lty = c(1, 2), bty = "n")
    })
    
    # Parameter Search Table
    output$search_table <- renderTable({
      res <- model_result()
      req(res$search_table)
      df <- res$search_table
      num_cols <- vapply(df, is.numeric, logical(1))
      df[num_cols] <- lapply(df[num_cols], function(x) round(x, 3))
      df
    }, striped = TRUE, bordered = TRUE)
    
    # Diagnostics Tab UI
    output$diagnostics_ui <- renderUI({
      res <- model_result()
      mc <- res$method_code
      elements <- list()
      
      if (mc == "decomp") {
        elements[[length(elements) + 1]] <- tagList(
          h4("Decomposition Components"),
          plotOutput(ns("decomp_plot"), height = "480px")
        )
      }
      
      if (mc %in% c("bj_ar", "bj_ma", "bj_arma", "bj_arima")) {
        elements[[length(elements) + 1]] <- tagList(
          h4("Residual Diagnostics (ACF & PACF)"),
          plotOutput(ns("bj_resid_plot"), height = "320px")
        )
      }
      
      if (!is.null(res$search_table)) {
        elements[[length(elements) + 1]] <- tagList(
          h4("Parameter Search Comparison"),
          tableOutput(ns("search_table"))
        )
      }
      
      if (length(elements) == 0) {
        tags$p("Select 'Search best ...' mode, Seasonal Decomposition, or a Box-Jenkins model to view extra diagnostics and parameter search comparisons here.")
      } else {
        tagList(elements)
      }
    })
  })
}