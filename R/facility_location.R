# ==============================================================================
# Facility Location Shiny Module UI & Server (Assignment 4)
# Sub-modules: Factor Rating & Break-Even, Load-Distance & CoG, Single New Facility
# ==============================================================================

facility_location_ui <- function(id) {
  ns <- NS(id)

  tabsetPanel(
    id = ns("loc_tabs"),

    # --- 1. Weighted Factor Rating & Break-Even -------------------------------
    tabPanel(
      "Factor Rating & Break-Even",
      br(),
      h3("Part (i): Weighted Factor Rating"),
      sidebarLayout(
        sidebarPanel(
          width = 4,
          helpText("Columns: Factor, Weight, followed by one column per candidate site."),
          textAreaInput(
            ns("fr_table"),
            "Factor Rating Table (CSV format):",
            value = paste(
              "Factor,Weight,Site_A,Site_B,Site_C",
              "Labor Availability,0.30,80,70,90",
              "Proximity to Market,0.25,75,90,65",
              "Transportation,0.20,85,80,75",
              "Land & Utility Cost,0.15,70,60,85",
              "Community & Taxes,0.10,90,75,80",
              sep = "\n"
            ),
            rows = 7
          )
        ),
        mainPanel(
          width = 8,
          uiOutput(ns("fr_summary")),
          fluidRow(
            column(5, h4("Site Ranking"), tableOutput(ns("fr_rank_table"))),
            column(7, h4("Weighted Score Breakdown"), tableOutput(ns("fr_detail_table")))
          )
        )
      ),

      hr(),
      h3("Part (ii): Location Break-Even Analysis"),
      sidebarLayout(
        sidebarPanel(
          width = 4,
          helpText("Columns: Site, Fixed_Cost, Variable_Cost (per unit)."),
          textAreaInput(
            ns("be_table"),
            "Site Cost Data (CSV format):",
            value = paste(
              "Site,Fixed_Cost,Variable_Cost",
              "Site_A,30000,75",
              "Site_B,60000,45",
              "Site_C,110000,25",
              sep = "\n"
            ),
            rows = 6
          ),
          numericInput(ns("be_volume"), "Evaluate at Volume (Q):", value = 2000, min = 0, step = 100),
          numericInput(ns("be_max_q"), "Plot Maximum Volume (Q max):", value = 4000, min = 10, step = 500)
        ),
        mainPanel(
          width = 8,
          uiOutput(ns("be_summary")),
          plotOutput(ns("be_plot"), height = "360px"),
          fluidRow(
            column(6, h4("Crossover Volumes"), tableOutput(ns("be_cross_table"))),
            column(6, h4("Optimal Volume Ranges"), tableOutput(ns("be_range_table")))
          ),
          h4("Cost Comparison at Selected Volume"),
          tableOutput(ns("be_eval_table"))
        )
      )
    ),

    # --- 2. Load-Distance & Centre of Gravity ---------------------------------
    tabPanel(
      "Load-Distance & Centre of Gravity",
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 4,
          h4("Inputs"),
          radioButtons(
            ns("ld_metric"),
            "Distance metric:",
            choices = c("Rectilinear (Manhattan)" = "rectilinear", "Euclidean (Straight-line)" = "euclidean"),
            selected = "rectilinear"
          ),
          textAreaInput(
            ns("ld_points"),
            "Existing Points (Point, X, Y, Load):",
            value = paste(
              "Point,X,Y,Load",
              "P1,2,8,40",
              "P2,6,4,60",
              "P3,10,9,30",
              "P4,8,2,50",
              "P5,3,3,20",
              sep = "\n"
            ),
            rows = 7
          ),
          textAreaInput(
            ns("ld_candidates"),
            "Candidate Sites (Site, X, Y):",
            value = paste(
              "Site,X,Y",
              "Cand_1,5,5",
              "Cand_2,7,6",
              "Cand_3,6,4",
              sep = "\n"
            ),
            rows = 5
          )
        ),
        mainPanel(
          width = 8,
          uiOutput(ns("ld_summary")),
          plotOutput(ns("ld_plot"), height = "380px"),
          h4("Candidate Sites Load-Distance Ranking"),
          tableOutput(ns("ld_rank_table"))
        )
      )
    ),

    # --- 3. Single New Facility (Weighted Median & Weiszfeld) -----------------
    tabPanel(
      "Single New Facility",
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 4,
          h4("Existing Demand Points"),
          helpText("Computes both the Rectilinear Minisum (Weighted Median Rule) and Euclidean Minisum (Weiszfeld Algorithm from Centre of Gravity)."),
          textAreaInput(
            ns("sf_points"),
            "Existing Points (Point, X, Y, Weight):",
            value = paste(
              "Point,X,Y,Weight",
              "P1,2,8,40",
              "P2,6,4,60",
              "P3,10,9,30",
              "P4,8,2,50",
              "P5,3,3,20",
              sep = "\n"
            ),
            rows = 7
          ),
          numericInput(ns("sf_tol"), "Weiszfeld convergence tolerance:", value = 0.0001, min = 1e-7, max = 1, step = 0.0001),
          numericInput(ns("sf_max_iter"), "Weiszfeld max iterations:", value = 50, min = 5, max = 500, step = 5)
        ),
        mainPanel(
          width = 8,
          uiOutput(ns("sf_summary")),
          plotOutput(ns("sf_plot"), height = "380px"),
          hr(),
          h4("Rectilinear Minisum: Weighted Median Rule"),
          uiOutput(ns("sf_wm_notes")),
          fluidRow(
            column(6, h5("Sorted X Coordinates"), tableOutput(ns("sf_wm_x_table"))),
            column(6, h5("Sorted Y Coordinates"), tableOutput(ns("sf_wm_y_table")))
          ),
          hr(),
          h4("Euclidean Minisum: Weiszfeld Iterations (Started from Centre of Gravity)"),
          tableOutput(ns("sf_weiszfeld_table"))
        )
      )
    )
  )
}

facility_location_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # --- 1a. Factor Rating Server ---------------------------------------------
    fr_res <- reactive({
      tryCatch({
        df <- parse_csv_text(input$fr_table, header = TRUE)
        loc_factor_rating(df)
      }, error = function(e) {
        validate(need(FALSE, paste("Factor rating error:", e$message)))
      })
    })

    output$fr_summary <- renderUI({
      res <- fr_res()
      tags$div(
        class = "alert alert-success",
        tags$strong(sprintf(
          "Best Site by Weighted Factor Rating: %s (Sum of weights = %.3f)",
          res$best_site, res$weight_sum
        ))
      )
    })

    output$fr_rank_table <- renderTable({
      fr_res()$ranking_table
    }, striped = TRUE, bordered = TRUE, hover = TRUE)

    output$fr_detail_table <- renderTable({
      fr_res()$detail_table
    }, striped = TRUE, bordered = TRUE)

    # --- 1b. Break-Even Server ------------------------------------------------
    be_res <- reactive({
      tryCatch({
        df <- parse_csv_text(input$be_table, header = TRUE)
        loc_breakeven(df, eval_volume = input$be_volume)
      }, error = function(e) {
        validate(need(FALSE, paste("Break-even error:", e$message)))
      })
    })

    output$be_summary <- renderUI({
      res <- be_res()
      tags$div(
        class = "alert alert-info",
        tags$strong(sprintf(
          "At Q = %g units, the cheapest site is %s (Total Cost = %.2f).",
          input$be_volume, res$cheapest_site, res$cheapest_cost
        ))
      )
    })

    output$be_plot <- renderPlot({
      res <- be_res()
      max_q <- max(input$be_max_q, input$be_volume * 1.15, 100)
      if (!all(is.na(res$crossovers[["Crossover Volume (Q)"]]))) {
        max_q <- max(max_q, max(res$crossovers[["Crossover Volume (Q)"]], na.rm = TRUE) * 1.25)
      }
      q_grid <- seq(0, max_q, length.out = 200)
      n_s <- length(res$sites)
      cols <- grDevices::hcl.colors(max(n_s, 3), palette = "Dark 3")[seq_len(n_s)]

      y_max <- max(res$fc + res$vc * max_q)
      plot(
        q_grid, res$fc[1] + res$vc[1] * q_grid,
        type = "l", col = cols[1], lwd = 2.2,
        ylim = c(0, y_max * 1.05),
        xlab = "Production Volume (Q)", ylab = "Total Cost",
        main = "Location Break-Even Total Cost Lines"
      )
      grid(col = "gray88", lty = "dotted")

      if (n_s > 1) {
        for (i in 2:n_s) {
          lines(q_grid, res$fc[i] + res$vc[i] * q_grid, col = cols[i], lwd = 2.2)
        }
      }

      if (!all(is.na(res$crossovers[["Crossover Volume (Q)"]]))) {
        cx <- res$crossovers[["Crossover Volume (Q)"]]
        cy <- res$crossovers[["Total Cost at Crossover"]]
        points(cx, cy, pch = 19, col = "#d32f2f", cex = 1.2)
      }

      abline(v = input$be_volume, col = "#333333", lty = 2, lwd = 1.4)
      legend(
        "topleft",
        legend = c(res$sites, paste("Q =", input$be_volume)),
        col = c(cols, "#333333"),
        lty = c(rep(1, n_s), 2),
        lwd = c(rep(2.2, n_s), 1.4),
        bty = "n"
      )
    })

    output$be_cross_table <- renderTable({
      be_res()$crossovers
    }, striped = TRUE, bordered = TRUE)

    output$be_range_table <- renderTable({
      be_res()$optimal_ranges
    }, striped = TRUE, bordered = TRUE)

    output$be_eval_table <- renderTable({
      be_res()$eval_table
    }, striped = TRUE, bordered = TRUE, hover = TRUE)

    # --- 2. Load-Distance & CoG Server ----------------------------------------
    ld_res <- reactive({
      tryCatch({
        p_df <- parse_csv_text(input$ld_points, header = TRUE)
        c_df <- parse_csv_text(input$ld_candidates, header = TRUE)
        loc_load_distance(p_df, c_df, metric = input$ld_metric)
      }, error = function(e) {
        validate(need(FALSE, paste("Load-distance error:", e$message)))
      })
    })

    output$ld_summary <- renderUI({
      res <- ld_res()
      tags$div(
        class = "alert alert-info",
        tags$strong(sprintf(
          "Centre of Gravity: (X = %.3f, Y = %.3f) | CoG Load-Distance (%s): %.3f | Best Candidate: %s",
          res$cg$x, res$cg$y, tools::toTitleCase(res$metric), res$cg$score, res$best_site
        ))
      )
    })

    output$ld_rank_table <- renderTable({
      ld_res()$ranking_table
    }, striped = TRUE, bordered = TRUE, hover = TRUE)

    output$ld_plot <- renderPlot({
      res <- ld_res()
      pts <- res$points
      cnd <- res$candidates
      cg <- res$cg

      all_x <- c(pts$X, cnd$X, cg$x)
      all_y <- c(pts$Y, cnd$Y, cg$y)
      pad_x <- max(diff(range(all_x)) * 0.15, 1)
      pad_y <- max(diff(range(all_y)) * 0.15, 1)

      cex_pts <- 1.2 + 1.8 * (pts$Load / max(pts$Load))

      plot(
        pts$X, pts$Y,
        pch = 21, bg = "#90caf9", col = "#1565c0", cex = cex_pts,
        xlim = c(min(all_x) - pad_x, max(all_x) + pad_x),
        ylim = c(min(all_y) - pad_y, max(all_y) + pad_y),
        xlab = "X Coordinate", ylab = "Y Coordinate",
        main = paste0("Existing Points, Candidate Sites & Centre of Gravity (", tools::toTitleCase(res$metric), ")")
      )
      grid(col = "gray88", lty = "dotted")
      text(pts$X, pts$Y, labels = paste0(pts$Point, " (", pts$Load, ")"), pos = 3, cex = 0.85, col = "#0d47a1")

      points(cnd$X, cnd$Y, pch = 17, col = "#2e7d32", cex = 1.6)
      text(cnd$X, cnd$Y, labels = cnd$Site, pos = 1, cex = 0.85, font = 2, col = "#1b5e20")

      points(cg$x, cg$y, pch = 8, col = "#d32f2f", cex = 2, lwd = 2)
      text(cg$x, cg$y, labels = "CoG", pos = 4, cex = 0.9, font = 2, col = "#d32f2f")

      legend(
        "topright",
        legend = c("Existing Points (size = load)", "Candidate Sites", "Centre of Gravity"),
        pch = c(21, 17, 8), pt.bg = c("#90caf9", NA, NA),
        col = c("#1565c0", "#2e7d32", "#d32f2f"), pt.cex = c(1.5, 1.3, 1.5), bty = "n"
      )
    })

    # --- 3. Single New Facility Server ----------------------------------------
    sf_res <- reactive({
      tryCatch({
        p_df <- parse_csv_text(input$sf_points, header = TRUE)
        loc_single_facility(p_df, tol = input$sf_tol, max_iter = input$sf_max_iter)
      }, error = function(e) {
        validate(need(FALSE, paste("Single facility error:", e$message)))
      })
    })

    output$sf_summary <- renderUI({
      res <- sf_res()
      tags$div(
        class = "alert alert-success",
        tags$p(tags$strong(sprintf(
          "Rectilinear Minisum (Weighted Median): (X* = %.3f, Y* = %.3f) | Total Weighted Distance = %.3f",
          res$rectilinear$x, res$rectilinear$y, res$rectilinear$cost
        ))),
        tags$p(style = "margin-bottom: 0;", tags$strong(sprintf(
          "Euclidean Minisum (Weiszfeld, %d iterations): (X* = %.4f, Y* = %.4f) | Total Weighted Distance = %.4f",
          nrow(res$euclidean$iterations) - 1L, res$euclidean$x, res$euclidean$y, res$euclidean$cost
        )))
      )
    })

    output$sf_wm_notes <- renderUI({
      res <- sf_res()
      tags$p(sprintf(
        "Half Total Weight (W/2) = %.2f  |  X*: %s  |  Y*: %s",
        res$rectilinear$half_weight, res$rectilinear$x_note, res$rectilinear$y_note
      ))
    })

    output$sf_wm_x_table <- renderTable({
      sf_res()$rectilinear$x_table
    }, striped = TRUE, bordered = TRUE)

    output$sf_wm_y_table <- renderTable({
      sf_res()$rectilinear$y_table
    }, striped = TRUE, bordered = TRUE)

    output$sf_weiszfeld_table <- renderTable({
      sf_res()$euclidean$iterations
    }, striped = TRUE, bordered = TRUE, hover = TRUE)

    output$sf_plot <- renderPlot({
      res <- sf_res()
      pts <- res$points
      all_x <- c(pts$X, res$cg$x, res$rectilinear$x, res$euclidean$x)
      all_y <- c(pts$Y, res$cg$y, res$rectilinear$y, res$euclidean$y)
      pad_x <- max(diff(range(all_x)) * 0.15, 1)
      pad_y <- max(diff(range(all_y)) * 0.15, 1)

      cex_pts <- 1.2 + 1.8 * (pts$Weight / max(pts$Weight))

      plot(
        pts$X, pts$Y,
        pch = 21, bg = "#cfd8dc", col = "#37474f", cex = cex_pts,
        xlim = c(min(all_x) - pad_x, max(all_x) + pad_x),
        ylim = c(min(all_y) - pad_y, max(all_y) + pad_y),
        xlab = "X Coordinate", ylab = "Y Coordinate",
        main = "Single New Facility Optimal Locations"
      )
      grid(col = "gray88", lty = "dotted")
      text(pts$X, pts$Y, labels = paste0(pts$Point, " (w=", pts$Weight, ")"), pos = 3, cex = 0.85)

      it <- res$euclidean$iterations
      lines(it$X, it$Y, col = "#d32f2f", lty = 2, lwd = 1.5)

      points(res$cg$x, res$cg$y, pch = 8, col = "#f57c00", cex = 1.8, lwd = 2)
      points(res$rectilinear$x, res$rectilinear$y, pch = 15, col = "#1976d2", cex = 1.8)
      points(res$euclidean$x, res$euclidean$y, pch = 17, col = "#d32f2f", cex = 1.8)

      legend(
        "topright",
        legend = c(
          "Existing Points", "Centre of Gravity (Start)",
          "Rectilinear Optimal (Weighted Median)", "Euclidean Optimal (Weiszfeld)"
        ),
        pch = c(21, 8, 15, 17),
        pt.bg = c("#cfd8dc", NA, NA, NA),
        col = c("#37474f", "#f57c00", "#1976d2", "#d32f2f"),
        pt.cex = c(1.4, 1.4, 1.4, 1.4),
        bty = "n"
      )
    })
  })
}
