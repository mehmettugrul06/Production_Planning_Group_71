# ==============================================================================
# Inventory Planning Shiny Module UI & Server (Assignment 5)
# Sub-modules: ABC Analysis, EOQ & ROP, EPQ, All-Units Quantity Discount, Newsvendor
# ==============================================================================

inventory_planning_ui <- function(id) {
  ns <- NS(id)

  tabsetPanel(
    id = ns("inv_tabs"),

    # --- 1. ABC Analysis ------------------------------------------------------
    tabPanel(
      "ABC Analysis",
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 4,
          h4("Item List Input"),
          radioButtons(
            ns("abc_source"),
            "Data source:",
            choices = c(
              "Upload Excel / CSV file" = "upload",
              "Use built-in sample item list" = "sample"
            ),
            selected = "sample"
          ),
          conditionalPanel(
            condition = "input.abc_source == 'upload'",
            ns = ns,
            fileInput(
              ns("abc_file"),
              "Upload Excel (.xlsx, .xls) or CSV (.csv)",
              accept = c(".xlsx", ".xls", ".csv")
            )
          ),
          selectInput(ns("abc_code_col"), "Item code column:", choices = NULL),
          selectInput(ns("abc_dem_col"), "Annual demand column:", choices = NULL),
          selectInput(ns("abc_cost_col"), "Unit cost column:", choices = NULL),
          hr(),
          h4("Class Cumulative % Limits"),
          numericInput(ns("abc_lim_a"), "Class A upper limit (% of $ volume):", value = 80, min = 1, max = 98, step = 1),
          numericInput(ns("abc_lim_b"), "Class B upper limit (% of $ volume):", value = 95, min = 2, max = 99, step = 1),
          hr(),
          h4("Download ABC Results"),
          downloadButton(ns("dl_abc_xlsx"), "Download Excel (.xlsx)"),
          tags$div(style = "margin-top: 6px;"),
          downloadButton(ns("dl_abc_csv"), "Download CSV (.csv)")
        ),
        mainPanel(
          width = 8,
          uiOutput(ns("abc_policy_box")),
          h4("Pareto Chart"),
          plotOutput(ns("abc_plot"), height = "380px"),
          h4("Class Summary"),
          div(style = "overflow-x: auto;", tableOutput(ns("abc_summary_table"))),
          hr(),
          h4("ABC Classification Table"),
          div(style = "overflow-x: auto;", tableOutput(ns("abc_table")))
        )
      )
    ),

    # --- 2. EOQ & Reorder Point -----------------------------------------------
    tabPanel(
      "EOQ & Reorder Point",
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 4,
          h4("Optional: Load Item from File"),
          fileInput(
            ns("eoq_file"),
            "Upload Excel/CSV (optional):",
            accept = c(".xlsx", ".xls", ".csv")
          ),
          uiOutput(ns("eoq_item_picker")),
          hr(),
          h4("Demand & Lead Time"),
          numericInput(ns("eoq_work_days"), "Working days per year:", value = 250, min = 1, max = 366, step = 1),
          fluidRow(
            column(6, numericInput(ns("eoq_demand"), "Demand:", value = 20, min = 0.001, step = 1)),
            column(6, selectInput(ns("eoq_dem_unit"), "Demand unit:",
                                  choices = c("Per Day" = "day", "Per Week" = "week",
                                              "Per Month" = "month", "Per Year" = "year"),
                                  selected = "day"))
          ),
          fluidRow(
            column(6, numericInput(ns("eoq_lt"), "Lead time:", value = 5, min = 0, step = 1)),
            column(6, selectInput(ns("eoq_lt_unit"), "Lead time unit:",
                                  choices = c("Days" = "day", "Weeks" = "week",
                                              "Months" = "month", "Years" = "year"),
                                  selected = "day"))
          ),
          hr(),
          h4("Cost Parameters"),
          numericInput(ns("eoq_K"), "Ordering cost per order (K, $):", value = 100, min = 0.01, step = 5),
          numericInput(ns("eoq_c"), "Unit purchase cost (c, $):", value = 25, min = 0, step = 1),
          radioButtons(
            ns("eoq_h_mode"),
            "Holding cost entry:",
            choices = c("Interest rate x Unit cost (I% x c)" = "ic", "Direct annual h ($/unit/yr)" = "direct"),
            selected = "ic"
          ),
          conditionalPanel(
            condition = "input.eoq_h_mode == 'ic'",
            ns = ns,
            numericInput(ns("eoq_I"), "Annual holding rate I (%):", value = 20, min = 0.01, step = 1)
          ),
          conditionalPanel(
            condition = "input.eoq_h_mode == 'direct'",
            ns = ns,
            numericInput(ns("eoq_h"), "Annual holding cost h ($/unit/yr):", value = 5, min = 0.01, step = 0.5)
          ),
          hr(),
          h4("Download Policy Table"),
          downloadButton(ns("dl_eoq_xlsx"), "Download Excel (.xlsx)"),
          tags$div(style = "margin-top: 6px;"),
          downloadButton(ns("dl_eoq_csv"), "Download CSV (.csv)")
        ),
        mainPanel(
          width = 8,
          uiOutput(ns("eoq_policy_box")),
          h4("Inventory Level Over Time (Rounded Policy)"),
          plotOutput(ns("eoq_plot"), height = "370px"),
          h4("EOQ & Reorder Point Results"),
          div(style = "overflow-x: auto;", tableOutput(ns("eoq_table")))
        )
      )
    ),

    # --- 3. Production Lot Size (EPQ) -----------------------------------------
    tabPanel(
      "Production Lot Size (EPQ)",
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 4,
          h4("Demand & Production Rate"),
          numericInput(ns("epq_work_days"), "Working days per year:", value = 250, min = 1, max = 366, step = 1),
          fluidRow(
            column(6, numericInput(ns("epq_demand"), "Demand rate:", value = 20, min = 0.001, step = 1)),
            column(6, selectInput(ns("epq_dem_unit"), "Demand unit:",
                                  choices = c("Per Day" = "day", "Per Week" = "week",
                                              "Per Month" = "month", "Per Year" = "year"),
                                  selected = "day"))
          ),
          fluidRow(
            column(6, numericInput(ns("epq_P"), "Production rate (P):", value = 80, min = 0.001, step = 5)),
            column(6, selectInput(ns("epq_P_unit"), "P unit:",
                                  choices = c("Per Day" = "day", "Per Week" = "week",
                                              "Per Month" = "month", "Per Year" = "year"),
                                  selected = "day"))
          ),
          fluidRow(
            column(6, numericInput(ns("epq_lt"), "Setup lead time (opt.):", value = 0, min = 0, step = 1)),
            column(6, selectInput(ns("epq_lt_unit"), "Lead time unit:",
                                  choices = c("Days" = "day", "Weeks" = "week",
                                              "Months" = "month", "Years" = "year"),
                                  selected = "day"))
          ),
          hr(),
          h4("Cost Parameters"),
          numericInput(ns("epq_K"), "Setup cost per run (K, $):", value = 250, min = 0.01, step = 10),
          numericInput(ns("epq_c"), "Unit production cost (c, $):", value = 40, min = 0, step = 1),
          radioButtons(
            ns("epq_h_mode"),
            "Holding cost entry:",
            choices = c("Interest rate x Unit cost (I% x c)" = "ic", "Direct annual h ($/unit/yr)" = "direct"),
            selected = "ic"
          ),
          conditionalPanel(
            condition = "input.epq_h_mode == 'ic'",
            ns = ns,
            numericInput(ns("epq_I"), "Annual holding rate I (%):", value = 25, min = 0.01, step = 1)
          ),
          conditionalPanel(
            condition = "input.epq_h_mode == 'direct'",
            ns = ns,
            numericInput(ns("epq_h"), "Annual holding cost h ($/unit/yr):", value = 10, min = 0.01, step = 0.5)
          ),
          hr(),
          h4("Download Policy Table"),
          downloadButton(ns("dl_epq_xlsx"), "Download Excel (.xlsx)"),
          tags$div(style = "margin-top: 6px;"),
          downloadButton(ns("dl_epq_csv"), "Download CSV (.csv)")
        ),
        mainPanel(
          width = 8,
          uiOutput(ns("epq_policy_box")),
          h4("Production & Inventory Level Over Time"),
          plotOutput(ns("epq_plot"), height = "370px"),
          h4("EPQ Policy Results"),
          div(style = "overflow-x: auto;", tableOutput(ns("epq_table")))
        )
      )
    ),

    # --- 4. All-Units Quantity Discount ---------------------------------------
    tabPanel(
      "All-Units Quantity Discount",
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 4,
          h4("Demand & Ordering Parameters"),
          numericInput(ns("qd_work_days"), "Working days per year:", value = 250, min = 1, max = 366, step = 1),
          fluidRow(
            column(6, numericInput(ns("qd_demand"), "Demand:", value = 1200, min = 0.001, step = 50)),
            column(6, selectInput(ns("qd_dem_unit"), "Demand unit:",
                                  choices = c("Per Day" = "day", "Per Week" = "week",
                                              "Per Month" = "month", "Per Year" = "year"),
                                  selected = "year"))
          ),
          fluidRow(
            column(6, numericInput(ns("qd_lt"), "Lead time (opt.):", value = 5, min = 0, step = 1)),
            column(6, selectInput(ns("qd_lt_unit"), "Lead time unit:",
                                  choices = c("Days" = "day", "Weeks" = "week",
                                              "Months" = "month", "Years" = "year"),
                                  selected = "day"))
          ),
          numericInput(ns("qd_K"), "Ordering cost (K, $):", value = 150, min = 0.01, step = 10),
          radioButtons(
            ns("qd_h_mode"),
            "Holding cost entry:",
            choices = c("Interest rate x Tier Price (I% x c_j)" = "ic", "Fixed annual h ($/unit/yr)" = "direct"),
            selected = "ic"
          ),
          conditionalPanel(
            condition = "input.qd_h_mode == 'ic'",
            ns = ns,
            numericInput(ns("qd_I"), "Annual holding rate I (%):", value = 20, min = 0.01, step = 1)
          ),
          conditionalPanel(
            condition = "input.qd_h_mode == 'direct'",
            ns = ns,
            numericInput(ns("qd_h"), "Annual holding cost h ($/unit/yr):", value = 10, min = 0.01, step = 0.5)
          ),
          hr(),
          h4("Editable Price Breaks Table"),
          helpText("Enter Minimum Quantity (strictly increasing) and Unit Price for each range."),
          uiOutput(ns("qd_breaks_editor")),
          fluidRow(
            column(6, actionButton(ns("qd_add_row"), "+ Add Range", class = "btn-sm btn-primary")),
            column(6, actionButton(ns("qd_del_row"), "- Remove Last", class = "btn-sm btn-default"))
          ),
          hr(),
          h4("Download Policy Table"),
          downloadButton(ns("dl_qd_xlsx"), "Download Excel (.xlsx)"),
          tags$div(style = "margin-top: 6px;"),
          downloadButton(ns("dl_qd_csv"), "Download CSV (.csv)")
        ),
        mainPanel(
          width = 8,
          uiOutput(ns("qd_policy_box")),
          h4("Total Annual Cost Curves by Price Tier"),
          helpText("Solid segments show the realizable quantity range for each price; dashed lines show non-realizable extensions."),
          plotOutput(ns("qd_plot"), height = "380px"),
          h4("Price Tier Evaluation Table"),
          div(style = "overflow-x: auto;", tableOutput(ns("qd_table")))
        )
      )
    ),

    # --- 5. Single Period (Newsvendor) ----------------------------------------
    tabPanel(
      "Single Period (Newsvendor)",
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 4,
          h4("Economics & Starting Stock"),
          numericInput(ns("nv_c"), "Unit purchase/production cost (c, $):", value = 30, min = 0.01, step = 1),
          numericInput(ns("nv_p"), "Unit selling price (p, $):", value = 55, min = 0.01, step = 1),
          numericInput(ns("nv_v"), "Unit salvage value (v, $):", value = 10, min = 0, step = 1),
          numericInput(ns("nv_g"), "Lost customer penalty cost (g, $, optional):", value = 0, min = 0, step = 1),
          numericInput(ns("nv_u"), "Starting inventory on hand (u, units):", value = 0, min = 0, step = 1),
          hr(),
          h4("Demand Distribution"),
          radioButtons(
            ns("nv_dist_mode"),
            "Demand type:",
            choices = c("Normal Distribution" = "normal", "Discrete Demand Table" = "discrete"),
            selected = "normal"
          ),
          conditionalPanel(
            condition = "input.nv_dist_mode == 'normal'",
            ns = ns,
            numericInput(ns("nv_mean"), "Mean demand (mu):", value = 200, min = 0.01, step = 10),
            numericInput(ns("nv_sd"), "Standard deviation (sigma):", value = 40, min = 0.01, step = 5)
          ),
          conditionalPanel(
            condition = "input.nv_dist_mode == 'discrete'",
            ns = ns,
            radioButtons(
              ns("nv_disc_src"),
              "Discrete table source:",
              choices = c("Enter / edit table below" = "manual", "Upload Excel / CSV file" = "upload"),
              selected = "manual"
            ),
            conditionalPanel(
              condition = "input.nv_disc_src == 'manual'",
              ns = ns,
              helpText("Columns: Demand, Probability (probabilities must sum to 1)."),
              textAreaInput(
                ns("nv_disc_text"),
                "Discrete Demand Table:",
                value = paste(
                  "Demand,Probability",
                  "100,0.10",
                  "150,0.20",
                  "200,0.35",
                  "250,0.20",
                  "300,0.15",
                  sep = "\n"
                ),
                rows = 7
              )
            ),
            conditionalPanel(
              condition = "input.nv_disc_src == 'upload'",
              ns = ns,
              fileInput(
                ns("nv_disc_file"),
                "Upload Excel/CSV (Col 1 = Demand, Col 2 = Probability):",
                accept = c(".xlsx", ".xls", ".csv")
              )
            )
          ),
          hr(),
          h4("Download Policy Table"),
          downloadButton(ns("dl_nv_xlsx"), "Download Excel (.xlsx)"),
          tags$div(style = "margin-top: 6px;"),
          downloadButton(ns("dl_nv_csv"), "Download CSV (.csv)")
        ),
        mainPanel(
          width = 8,
          uiOutput(ns("nv_policy_box")),
          h4("Demand Distribution & Optimal Q*"),
          plotOutput(ns("nv_plot"), height = "370px"),
          h4("Newsvendor Policy Summary"),
          div(style = "overflow-x: auto;", tableOutput(ns("nv_table"))),
          uiOutput(ns("nv_disc_detail_ui"))
        )
      )
    )
  )
}

inventory_planning_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Built-in sample ABC dataset
    sample_abc_df <- data.frame(
      Item_Code = paste0("SKU-", sprintf("%03d", 1:12)),
      Annual_Demand = c(1200, 450, 3000, 800, 5000, 250, 1500, 600, 4000, 900, 2200, 350),
      Unit_Cost = c(180, 320, 12, 65, 4.5, 410, 15, 42, 2.2, 28, 3.5, 18),
      stringsAsFactors = FALSE
    )

    # Helper to write xlsx cleanly with fallback message if writexl missing
    safe_write_xlsx <- function(df_list, file) {
      if (requireNamespace("writexl", quietly = TRUE)) {
        writexl::write_xlsx(df_list, path = file)
      } else {
        stop("Package 'writexl' is required for Excel export. Install it via install.packages('writexl').")
      }
    }

    # ==========================================================================
    # 1. ABC ANALYSIS SERVER
    # ==========================================================================
    abc_raw <- reactive({
      if (input$abc_source == "sample") {
        return(sample_abc_df)
      }
      req(input$abc_file)
      tryCatch(
        inv_read_table_file(input$abc_file$datapath, input$abc_file$name),
        error = function(e) validate(need(FALSE, paste("File read error:", e$message)))
      )
    })

    observeEvent(abc_raw(), {
      df <- abc_raw()
      cols <- names(df)
      guess_col <- function(patterns, fallback_idx) {
        hit <- cols[grepl(patterns, cols, ignore.case = TRUE)]
        if (length(hit) > 0) hit[1] else cols[min(fallback_idx, length(cols))]
      }
      updateSelectInput(session, "abc_code_col", choices = cols,
                        selected = guess_col("item|sku|code|name|part", 1))
      updateSelectInput(session, "abc_dem_col", choices = cols,
                        selected = guess_col("demand|qty|quantity|usage|annual", 2))
      updateSelectInput(session, "abc_cost_col", choices = cols,
                        selected = guess_col("cost|price|unit", 3))
    })

    abc_res <- reactive({
      df <- abc_raw()
      req(df, input$abc_code_col, input$abc_dem_col, input$abc_cost_col)
      tryCatch(
        inv_abc_analysis(df, input$abc_code_col, input$abc_dem_col, input$abc_cost_col,
                         limit_a = input$abc_lim_a, limit_b = input$abc_lim_b),
        error = function(e) validate(need(FALSE, paste("Warning:", e$message)))
      )
    })

    output$abc_policy_box <- renderUI({
      res <- abc_res()
      tags$div(
        class = "alert alert-info",
        tags$strong("Policy Summary: "), res$policy_sentence
      )
    })

    output$abc_summary_table <- renderTable({
      abc_res()$summary
    }, striped = TRUE, bordered = TRUE, hover = TRUE)

    output$abc_table <- renderTable({
      abc_res()$table
    }, striped = TRUE, bordered = TRUE, hover = TRUE)

    output$abc_plot <- renderPlot({
      res <- abc_res()
      tbl <- res$table
      bar_cols <- ifelse(tbl$Class == "A", "#d32f2f",
                         ifelse(tbl$Class == "B", "#f57c00", "#1976d2"))

      old_par <- par(mar = c(6, 5, 3.5, 5))
      on.exit(par(old_par), add = TRUE)

      bp <- barplot(
        tbl$Annual_Volume,
        names.arg = tbl$Item_Code,
        col = bar_cols,
        border = NA,
        las = 2,
        ylab = "Annual Dollar Volume ($)",
        main = "ABC Analysis Pareto Chart",
        ylim = c(0, max(tbl$Annual_Volume) * 1.15)
      )
      grid(nx = NA, ny = NULL, col = "gray88", lty = "dotted")

      par(new = TRUE)
      plot(
        bp, tbl$Cumulative_Pct,
        type = "o", pch = 16, col = "#212121", lwd = 2,
        axes = FALSE, xlab = "", ylab = "",
        xlim = range(bp) + c(-0.6, 0.6),
        ylim = c(0, 105)
      )
      axis(side = 4, at = seq(0, 100, by = 20))
      mtext("Cumulative % of Dollar Volume", side = 4, line = 3)

      abline(h = res$limit_a, col = "#d32f2f", lty = 2, lwd = 1.4)
      abline(h = res$limit_b, col = "#f57c00", lty = 2, lwd = 1.4)

      legend(
        "right",
        legend = c(
          sprintf("Class A (<= %g%%)", res$limit_a),
          sprintf("Class B (<= %g%%)", res$limit_b),
          "Class C",
          "Cumulative %"
        ),
        fill = c("#d32f2f", "#f57c00", "#1976d2", NA),
        border = c(NA, NA, NA, NA),
        lty = c(NA, NA, NA, 1),
        pch = c(NA, NA, NA, 16),
        col = c(NA, NA, NA, "#212121"),
        bty = "n",
        cex = 0.85
      )
    })

    output$dl_abc_xlsx <- downloadHandler(
      filename = function() "abc_analysis_results.xlsx",
      content = function(file) {
        res <- abc_res()
        safe_write_xlsx(list(ABC_Items = res$table, Class_Summary = res$summary), file)
      }
    )

    output$dl_abc_csv <- downloadHandler(
      filename = function() "abc_analysis_results.csv",
      content = function(file) {
        utils::write.csv(abc_res()$table, file, row.names = FALSE)
      }
    )

    # ==========================================================================
    # 2. EOQ & REORDER POINT SERVER
    # ==========================================================================
    eoq_uploaded_df <- reactive({
      req(input$eoq_file)
      tryCatch(
        inv_read_table_file(input$eoq_file$datapath, input$eoq_file$name),
        error = function(e) NULL
      )
    })

    output$eoq_item_picker <- renderUI({
      df <- eoq_uploaded_df()
      req(df)
      if (nrow(df) == 0) return(NULL)
      choices <- seq_len(nrow(df))
      names(choices) <- as.character(df[[1]])
      tagList(
        selectInput(ns("eoq_pick_row"), "Select item from uploaded file:", choices = choices),
        actionButton(ns("eoq_load_btn"), "Load Selected Item", class = "btn-sm btn-info")
      )
    })

    observeEvent(input$eoq_load_btn, {
      df <- eoq_uploaded_df()
      req(df, input$eoq_pick_row)
      r <- as.integer(input$eoq_pick_row)
      cols <- tolower(names(df))
      find_val <- function(pat) {
        idx <- which(grepl(pat, cols))
        if (length(idx) > 0) suppressWarnings(as.numeric(df[r, idx[1]])) else NA_real_
      }
      d_v <- find_val("demand|lambda|usage")
      c_v <- find_val("unit_cost|cost|price")
      k_v <- find_val("setup|order_cost|^k$")
      l_v <- find_val("lead")
      if (!is.na(d_v) && d_v > 0) {
        updateNumericInput(session, "eoq_demand", value = d_v)
        if (any(grepl("annual", cols))) updateSelectInput(session, "eoq_dem_unit", selected = "year")
      }
      if (!is.na(c_v) && c_v >= 0) updateNumericInput(session, "eoq_c", value = c_v)
      if (!is.na(k_v) && k_v > 0) updateNumericInput(session, "eoq_K", value = k_v)
      if (!is.na(l_v) && l_v >= 0) updateNumericInput(session, "eoq_lt", value = l_v)
    })

    eoq_res <- reactive({
      tryCatch(
        inv_eoq_rop(
          demand_val = input$eoq_demand,
          demand_unit = input$eoq_dem_unit,
          setup_cost = input$eoq_K,
          h_mode = input$eoq_h_mode,
          h_direct = input$eoq_h,
          i_pct = input$eoq_I,
          unit_cost = input$eoq_c,
          lead_time_val = input$eoq_lt,
          lead_time_unit = input$eoq_lt_unit,
          work_days = input$eoq_work_days
        ),
        error = function(e) validate(need(FALSE, paste("Warning:", e$message)))
      )
    })

    output$eoq_policy_box <- renderUI({
      res <- eoq_res()
      tags$div(
        class = "alert alert-success",
        tags$strong("Policy Summary: "), res$policy_sentence
      )
    })

    output$eoq_table <- renderTable({
      eoq_res()$table
    }, striped = TRUE, bordered = TRUE, hover = TRUE)

    output$eoq_plot <- renderPlot({
      res <- eoq_res()
      Q <- res$rounded$Q
      T_days <- res$rounded$cycle_days
      rop_oh <- res$rounded$rop_onhand_round
      m_open <- res$rounded$orders_on_way
      n_cycles <- 3

      x_pts <- numeric(0)
      y_pts <- numeric(0)
      for (k in 0:(n_cycles - 1)) {
        t0 <- k * T_days
        t1 <- (k + 1) * T_days
        x_pts <- c(x_pts, t0, t0, t1)
        y_pts <- c(y_pts, 0, Q, 0)
      }

      plot(
        x_pts, y_pts,
        type = "l", col = "#1565c0", lwd = 2.2,
        xlim = c(0, n_cycles * T_days),
        ylim = c(0, max(Q, rop_oh) * 1.18),
        xlab = "Time (Working Days)", ylab = "On-Hand Inventory (Units)",
        main = sprintf("EOQ Inventory Cycle (Q = %d, T = %.1f working days)", Q, T_days)
      )
      grid(col = "gray88", lty = "dotted")

      abline(h = rop_oh, col = "#d32f2f", lty = 2, lwd = 1.8)
      abline(h = Q / 2, col = "#2e7d32", lty = 3, lwd = 1.5)

      rop_lbl <- if (m_open > 0) {
        sprintf("On-hand ROP = %d (%d open order(s))", rop_oh, m_open)
      } else {
        sprintf("Reorder Point R = %d", rop_oh)
      }
      legend(
        "topright",
        legend = c("On-Hand Inventory", rop_lbl, sprintf("Average Inventory (Q/2 = %.1f)", Q / 2)),
        col = c("#1565c0", "#d32f2f", "#2e7d32"),
        lty = c(1, 2, 3), lwd = c(2.2, 1.8, 1.5), bty = "n"
      )
    })

    output$dl_eoq_xlsx <- downloadHandler(
      filename = function() "eoq_policy.xlsx",
      content = function(file) safe_write_xlsx(list(EOQ_Policy = eoq_res()$table), file)
    )

    output$dl_eoq_csv <- downloadHandler(
      filename = function() "eoq_policy.csv",
      content = function(file) utils::write.csv(eoq_res()$table, file, row.names = FALSE)
    )

    # ==========================================================================
    # 3. EPQ SERVER
    # ==========================================================================
    epq_res <- reactive({
      tryCatch(
        inv_epq(
          demand_val = input$epq_demand,
          demand_unit = input$epq_dem_unit,
          prod_rate_val = input$epq_P,
          prod_rate_unit = input$epq_P_unit,
          setup_cost = input$epq_K,
          h_mode = input$epq_h_mode,
          h_direct = input$epq_h,
          i_pct = input$epq_I,
          unit_cost = input$epq_c,
          lead_time_val = input$epq_lt,
          lead_time_unit = input$epq_lt_unit,
          work_days = input$epq_work_days
        ),
        error = function(e) validate(need(FALSE, paste("Warning:", e$message)))
      )
    })

    output$epq_policy_box <- renderUI({
      res <- epq_res()
      tags$div(
        class = "alert alert-success",
        tags$strong("Policy Summary: "), res$policy_sentence
      )
    })

    output$epq_table <- renderTable({
      epq_res()$table
    }, striped = TRUE, bordered = TRUE, hover = TRUE)

    output$epq_plot <- renderPlot({
      res <- epq_res()
      t_up <- res$rounded$uptime_days
      t_cyc <- res$rounded$cycle_days
      imax <- res$rounded$imax
      n_cycles <- 3

      x_pts <- numeric(0)
      y_pts <- numeric(0)
      for (k in 0:(n_cycles - 1)) {
        t0 <- k * t_cyc
        x_pts <- c(x_pts, t0, t0 + t_up, t0 + t_cyc)
        y_pts <- c(y_pts, 0, imax, 0)
      }

      plot(
        x_pts, y_pts,
        type = "l", col = "#00695c", lwd = 2.2,
        xlim = c(0, n_cycles * t_cyc),
        ylim = c(0, imax * 1.2),
        xlab = "Time (Working Days)", ylab = "Inventory Level (Units)",
        main = sprintf("EPQ Inventory Cycle (Q = %d, I_max = %.1f, Uptime = %.1f d)",
                       res$rounded$Q, imax, t_up)
      )
      grid(col = "gray88", lty = "dotted")

      # Highlight first uptime zone
      polygon(c(0, t_up, t_up, 0), c(0, imax, 0, 0),
              col = grDevices::rgb(0, 0.41, 0.36, alpha = 0.14), border = NA)
      abline(h = imax, col = "#d32f2f", lty = 2, lwd = 1.5)
      abline(h = imax / 2, col = "#1976d2", lty = 3, lwd = 1.5)

      legend(
        "topright",
        legend = c("Inventory Level", sprintf("Max Inventory (I_max = %.1f)", imax),
                   sprintf("Average Inventory (%.1f)", imax / 2)),
        col = c("#00695c", "#d32f2f", "#1976d2"),
        lty = c(1, 2, 3), lwd = c(2.2, 1.5, 1.5), bty = "n"
      )
    })

    output$dl_epq_xlsx <- downloadHandler(
      filename = function() "epq_policy.xlsx",
      content = function(file) safe_write_xlsx(list(EPQ_Policy = epq_res()$table), file)
    )

    output$dl_epq_csv <- downloadHandler(
      filename = function() "epq_policy.csv",
      content = function(file) utils::write.csv(epq_res()$table, file, row.names = FALSE)
    )

    # ==========================================================================
    # 4. ALL-UNITS QUANTITY DISCOUNT SERVER (Editable Dynamic Table)
    # ==========================================================================
    qd_n_rows <- reactiveVal(3L)
    qd_defaults <- reactiveVal(data.frame(
      Min_Qty = c(0, 500, 1000),
      Unit_Price = c(50, 48, 45),
      stringsAsFactors = FALSE
    ))

    # Capture current UI inputs before adding/removing a row
    capture_qd_table <- function(n_curr) {
      mq <- numeric(n_curr)
      pr <- numeric(n_curr)
      def <- qd_defaults()
      for (i in seq_len(n_curr)) {
        v_q <- input[[paste0("qd_minq_", i)]]
        v_p <- input[[paste0("qd_price_", i)]]
        mq[i] <- if (!is.null(v_q)) v_q else if (i <= nrow(def)) def$Min_Qty[i] else (i - 1) * 500
        pr[i] <- if (!is.null(v_p)) v_p else if (i <= nrow(def)) def$Unit_Price[i] else max(1, 50 - (i - 1) * 2)
      }
      data.frame(Min_Qty = mq, Unit_Price = pr, stringsAsFactors = FALSE)
    }

    observeEvent(input$qd_add_row, {
      n_curr <- qd_n_rows()
      cur_df <- capture_qd_table(n_curr)
      next_q <- if (n_curr > 0 && is.finite(cur_df$Min_Qty[n_curr])) cur_df$Min_Qty[n_curr] + 500 else 0
      next_p <- if (n_curr > 0 && is.finite(cur_df$Unit_Price[n_curr])) max(1, cur_df$Unit_Price[n_curr] - 2) else 40
      new_df <- rbind(cur_df, data.frame(Min_Qty = next_q, Unit_Price = next_p))
      qd_defaults(new_df)
      qd_n_rows(n_curr + 1L)
    })

    observeEvent(input$qd_del_row, {
      n_curr <- qd_n_rows()
      if (n_curr > 1L) {
        cur_df <- capture_qd_table(n_curr)
        qd_defaults(cur_df[seq_len(n_curr - 1L), , drop = FALSE])
        qd_n_rows(n_curr - 1L)
      }
    })

    output$qd_breaks_editor <- renderUI({
      n_r <- qd_n_rows()
      def <- qd_defaults()
      rows_ui <- lapply(seq_len(n_r), function(i) {
        val_q <- if (i <= nrow(def)) def$Min_Qty[i] else (i - 1) * 500
        val_p <- if (i <= nrow(def)) def$Unit_Price[i] else 40
        tags$tr(
          tags$td(style = "vertical-align: middle; font-weight: bold;", paste0("Tier ", i)),
          tags$td(numericInput(ns(paste0("qd_minq_", i)), label = NULL, value = val_q, min = 0, step = 50)),
          tags$td(numericInput(ns(paste0("qd_price_", i)), label = NULL, value = val_p, min = 0.01, step = 1))
        )
      })
      tags$table(
        class = "table table-condensed table-bordered",
        tags$thead(tags$tr(tags$th("Tier"), tags$th("Min Qty"), tags$th("Unit Price ($)"))),
        tags$tbody(rows_ui)
      )
    })

    qd_res <- reactive({
      n_r <- qd_n_rows()
      mq <- numeric(n_r)
      pr <- numeric(n_r)
      for (i in seq_len(n_r)) {
        v_q <- input[[paste0("qd_minq_", i)]]
        v_p <- input[[paste0("qd_price_", i)]]
        req(!is.null(v_q), !is.null(v_p))
        mq[i] <- v_q
        pr[i] <- v_p
      }
      bdf <- data.frame(Min_Qty = mq, Unit_Price = pr, stringsAsFactors = FALSE)
      tryCatch(
        inv_all_units_discount(
          demand_val = input$qd_demand,
          demand_unit = input$qd_dem_unit,
          setup_cost = input$qd_K,
          h_mode = input$qd_h_mode,
          h_direct = input$qd_h,
          i_pct = input$qd_I,
          breaks_df = bdf,
          lead_time_val = input$qd_lt,
          lead_time_unit = input$qd_lt_unit,
          work_days = input$qd_work_days
        ),
        error = function(e) validate(need(FALSE, paste("Warning:", e$message)))
      )
    })

    output$qd_policy_box <- renderUI({
      res <- qd_res()
      tags$div(
        class = "alert alert-success",
        tags$strong("Policy Summary: "), res$policy_sentence
      )
    })

    output$qd_table <- renderTable({
      qd_res()$table
    }, striped = TRUE, bordered = TRUE, hover = TRUE)

    output$qd_plot <- renderPlot({
      res <- qd_res()
      n_t <- length(res$prices)
      lam <- res$lambda
      K <- res$setup_cost

      q_max_plot <- max(res$best_q * 1.6, max(res$min_q) * 1.5, 200)
      q_min_plot <- max(1, min(res$best_q * 0.2, min(res$table$EOQ_Exact) * 0.3, 20))
      q_grid <- seq(q_min_plot, q_max_plot, length.out = 400)

      tc_mat <- matrix(NA_real_, nrow = length(q_grid), ncol = n_t)
      for (j in seq_len(n_t)) {
        tc_mat[, j] <- res$prices[j] * lam + (K * lam / q_grid) + (res$h_vec[j] * q_grid / 2)
      }

      # Cap y-axis reasonably so curves around optimum are clearly visible
      y_min <- min(res$best_cost, min(tc_mat, na.rm = TRUE)) * 0.96
      y_cap <- max(res$table$Total_Annual_Cost) * 1.15
      y_max <- min(max(tc_mat, na.rm = TRUE), y_cap)
      if (y_max <= y_min) y_max <- y_min * 1.2 + 100

      cols <- grDevices::hcl.colors(max(n_t, 3), palette = "Dark 3")[seq_len(n_t)]

      plot(
        NA, xlim = c(0, q_max_plot), ylim = c(y_min, y_max),
        xlab = "Order Quantity (Q)", ylab = "Total Annual Cost ($)",
        main = "All-Units Quantity Discount Cost Curves"
      )
      grid(col = "gray88", lty = "dotted")

      for (j in seq_len(n_t)) {
        # Full curve dashed
        lines(q_grid, tc_mat[, j], col = cols[j], lty = 2, lwd = 1.4)
        # Realizable segment solid & thick
        in_rng <- (q_grid >= res$min_q[j]) & (q_grid < res$upper_q[j])
        if (any(in_rng)) {
          lines(q_grid[in_rng], tc_mat[in_rng, j], col = cols[j], lty = 1, lwd = 3)
        }
      }

      # Mark optimal order quantity
      points(res$best_q, res$best_cost, pch = 18, col = "#d32f2f", cex = 2.2)
      abline(v = res$best_q, col = "#d32f2f", lty = 3, lwd = 1.3)

      leg_txt <- c(
        sprintf("Tier %d ($%.2f)", seq_len(n_t), res$prices),
        sprintf("Optimal Q* = %d ($%.2f)", res$best_q, res$best_cost)
      )
      legend(
        "topright",
        legend = leg_txt,
        col = c(cols, "#d32f2f"),
        lty = c(rep(1, n_t), NA),
        lwd = c(rep(2.5, n_t), 0),
        pch = c(rep(NA, n_t), 18),
        pt.cex = c(rep(1, n_t), 1.6),
        bty = "n",
        cex = 0.85
      )
    })

    output$dl_qd_xlsx <- downloadHandler(
      filename = function() "quantity_discount_policy.xlsx",
      content = function(file) safe_write_xlsx(list(Discount_Policy = qd_res()$table), file)
    )

    output$dl_qd_csv <- downloadHandler(
      filename = function() "quantity_discount_policy.csv",
      content = function(file) utils::write.csv(qd_res()$table, file, row.names = FALSE)
    )

    # ==========================================================================
    # 5. SINGLE PERIOD (NEWSVENDOR) SERVER
    # ==========================================================================
    nv_res <- reactive({
      tryCatch({
        if (input$nv_dist_mode == "normal") {
          inv_newsvendor_normal(
            unit_cost = input$nv_c,
            selling_price = input$nv_p,
            salvage_val = input$nv_v,
            penalty_cost = input$nv_g,
            mean_d = input$nv_mean,
            sd_d = input$nv_sd,
            start_inv = input$nv_u
          )
        } else {
          if (input$nv_disc_src == "manual") {
            disc_df <- parse_csv_text(input$nv_disc_text, header = TRUE)
          } else {
            req(input$nv_disc_file)
            disc_df <- inv_read_table_file(input$nv_disc_file$datapath, input$nv_disc_file$name)
          }
          inv_newsvendor_discrete(
            unit_cost = input$nv_c,
            selling_price = input$nv_p,
            salvage_val = input$nv_v,
            penalty_cost = input$nv_g,
            disc_df = disc_df,
            start_inv = input$nv_u
          )
        }
      }, error = function(e) {
        validate(need(FALSE, paste("Warning:", e$message)))
      })
    })

    output$nv_policy_box <- renderUI({
      res <- nv_res()
      tags$div(
        class = "alert alert-success",
        tags$strong("Policy Summary: "), res$policy_sentence
      )
    })

    output$nv_table <- renderTable({
      nv_res()$table
    }, striped = TRUE, bordered = TRUE, hover = TRUE)

    output$nv_disc_detail_ui <- renderUI({
      res <- nv_res()
      if (res$mode == "discrete") {
        tagList(
          hr(),
          h4("Discrete Demand & Cumulative Probability Table"),
          div(style = "overflow-x: auto;", tableOutput(ns("nv_disc_table")))
        )
      }
    })

    output$nv_disc_table <- renderTable({
      res <- nv_res()
      req(res$mode == "discrete")
      res$dist_table
    }, striped = TRUE, bordered = TRUE, hover = TRUE)

    output$nv_plot <- renderPlot({
      res <- nv_res()
      if (res$mode == "normal") {
        mu <- res$mean_d
        sd_v <- res$sd_d
        q_star <- res$q_round
        x_lo <- max(0, mu - 3.5 * sd_v)
        x_hi <- max(mu + 3.5 * sd_v, q_star + sd_v)
        x_seq <- seq(x_lo, x_hi, length.out = 300)
        y_seq <- stats::dnorm(x_seq, mean = mu, sd = sd_v)

        plot(
          x_seq, y_seq,
          type = "l", col = "#1565c0", lwd = 2.2,
          xlab = "Demand", ylab = "Density",
          main = sprintf("Normal Demand & Optimal Stock Level (Q* = %d, CR = %.3f)", q_star, res$cr)
        )
        grid(col = "gray88", lty = "dotted")

        # Shade area <= Q*
        x_sh <- x_seq[x_seq <= q_star]
        if (length(x_sh) > 1) {
          polygon(c(x_sh[1], x_sh, max(x_sh)),
                  c(0, stats::dnorm(x_sh, mean = mu, sd = sd_v), 0),
                  col = grDevices::rgb(0.08, 0.40, 0.75, alpha = 0.22), border = NA)
        }
        abline(v = mu, col = "gray45", lty = 2, lwd = 1.5)
        abline(v = q_star, col = "#d32f2f", lty = 1, lwd = 2.2)

        legend(
          "topright",
          legend = c(
            sprintf("Shaded Area = CR (%.3f)", res$cr),
            sprintf("Mean Demand (mu = %.1f)", mu),
            sprintf("Optimal Q* = %d", q_star)
          ),
          fill = c(grDevices::rgb(0.08, 0.40, 0.75, alpha = 0.22), NA, NA),
          border = c(NA, NA, NA),
          col = c(NA, "gray45", "#d32f2f"),
          lty = c(NA, 2, 1),
          lwd = c(0, 1.5, 2.2),
          bty = "n"
        )
      } else {
        dt <- res$dist_table
        bar_cols <- ifelse(dt$Demand == res$q_exact, "#2e7d32", "#90caf9")
        bp <- barplot(
          dt$Cumulative_Prob,
          names.arg = dt$Demand,
          col = bar_cols,
          ylim = c(0, 1.08),
          xlab = "Demand Level", ylab = "Cumulative Probability F(Q)",
          main = sprintf("Discrete Cumulative Demand & Critical Ratio (Q* = %d, CR = %.3f)",
                         res$q_round, res$cr)
        )
        grid(nx = NA, ny = NULL, col = "gray88", lty = "dotted")
        abline(h = res$cr, col = "#d32f2f", lty = 2, lwd = 2)
        text(bp, dt$Cumulative_Prob, labels = sprintf("%.2f", dt$Cumulative_Prob), pos = 3, cex = 0.85)
        legend(
          "topleft",
          legend = c(sprintf("Selected Q* = %d", res$q_round), sprintf("Critical Ratio = %.3f", res$cr)),
          fill = c("#2e7d32", NA), border = c(NA, NA),
          col = c(NA, "#d32f2f"), lty = c(NA, 2), lwd = c(0, 2), bty = "n"
        )
      }
    })

    output$dl_nv_xlsx <- downloadHandler(
      filename = function() "newsvendor_policy.xlsx",
      content = function(file) {
        res <- nv_res()
        sheets <- list(Newsvendor_Policy = res$table)
        if (res$mode == "discrete") sheets$Discrete_Demand <- res$dist_table
        safe_write_xlsx(sheets, file)
      }
    )

    output$dl_nv_csv <- downloadHandler(
      filename = function() "newsvendor_policy.csv",
      content = function(file) utils::write.csv(nv_res()$table, file, row.names = FALSE)
    )
  })
}
