# ==============================================================================
# Facility Layout Shiny Module UI & Server (Assignment 4)
# Sub-modules: From-To Chart, Assignment Model (Hungarian), Pairwise Exchange (CRAFT)
# ==============================================================================

facility_layout_ui <- function(id) {
  ns <- NS(id)

  tabsetPanel(
    id = ns("layout_tabs"),

    # --- 1. From-To Chart -----------------------------------------------------
    tabPanel(
      "From-To Chart",
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 4,
          h4("From-To Chart Inputs"),
          helpText("Enter comma-separated square matrices. First column and first row must be department names."),
          textAreaInput(
            ns("ft_trips"),
            "Trips Matrix (From rows -> To columns):",
            value = paste(
              "Dept,A,B,C,D",
              "A,0,20,10,5",
              "B,15,0,30,10",
              "C,5,25,0,40",
              "D,10,5,15,0",
              sep = "\n"
            ),
            rows = 6
          ),
          textAreaInput(
            ns("ft_dist"),
            "Distance Matrix:",
            value = paste(
              "Dept,A,B,C,D",
              "A,0,10,20,30",
              "B,10,0,10,20",
              "C,20,10,0,10",
              "D,30,20,10,0",
              sep = "\n"
            ),
            rows = 6
          ),
          numericInput(ns("ft_unit_cost"), "Cost per unit distance:", value = 1, min = 0, step = 0.5),
          numericInput(ns("ft_top_k"), "Number of largest cells to highlight:", value = 3, min = 1, max = 20, step = 1)
        ),
        mainPanel(
          width = 8,
          uiOutput(ns("ft_summary")),
          h4("Cost Matrix (Trips x Distance x Unit Cost) with Row & Column Totals"),
          helpText("Highlighted cells indicate the largest flow costs."),
          uiOutput(ns("ft_cost_table")),
          hr(),
          h4("Largest Flow-Cost Cells"),
          tableOutput(ns("ft_top_table"))
        )
      )
    ),

    # --- 2. Assignment Model (Hungarian) --------------------------------------
    tabPanel(
      "Assignment Model (Hungarian)",
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 4,
          h4("Machine-to-Location Assignment"),
          helpText("Rows = Machines, Columns = Locations. Use 'M' (or 'X') for forbidden pairs. Dummy machines are added automatically if Locations > Machines."),
          textAreaInput(
            ns("asg_matrix"),
            "Cost Matrix (use M for not allowed):",
            value = paste(
              "Machine,Loc1,Loc2,Loc3,Loc4",
              "M1,14,5,8,7",
              "M2,2,M,6,5",
              "M3,7,8,3,9",
              sep = "\n"
            ),
            rows = 7
          )
        ),
        mainPanel(
          width = 8,
          uiOutput(ns("asg_summary")),
          h4("Optimal Assignment"),
          tableOutput(ns("asg_table")),
          hr(),
          h4("Cost Matrix with Optimal Assignments Highlighted"),
          uiOutput(ns("asg_visual_matrix"))
        )
      )
    ),

    # --- 3. Pairwise Exchange (CRAFT Idea) ------------------------------------
    tabPanel(
      "Pairwise Exchange (CRAFT)",
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 4,
          h4("CRAFT Pairwise Exchange Inputs"),
          helpText("Enter department centroids (Dept, X, Y) and the flow matrix between departments."),
          textAreaInput(
            ns("craft_coords"),
            "Department Centroids (Dept, X, Y):",
            value = paste(
              "Dept,X,Y",
              "A,10,10",
              "B,30,10",
              "C,10,30",
              "D,30,30",
              sep = "\n"
            ),
            rows = 6
          ),
          textAreaInput(
            ns("craft_flows"),
            "Flow Matrix:",
            value = paste(
              "Dept,A,B,C,D",
              "A,0,5,20,40",
              "B,0,0,35,10",
              "C,0,0,0,5",
              "D,0,0,0,0",
              sep = "\n"
            ),
            rows = 6
          )
        ),
        mainPanel(
          width = 8,
          uiOutput(ns("craft_summary")),
          fluidRow(
            column(6, h4("Final Department Centroids"), tableOutput(ns("craft_final_coords"))),
            column(6, h4("Iteration Summary"), tableOutput(ns("craft_iter_summary")))
          ),
          h4("Initial vs. Final Centroid Layout"),
          plotOutput(ns("craft_plot"), height = "340px"),
          hr(),
          h4("All Candidate Exchanges Evaluated per Iteration"),
          tableOutput(ns("craft_cand_table"))
        )
      )
    )
  )
}

facility_layout_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # --- 1. From-To Chart Server ----------------------------------------------
    ft_res <- reactive({
      tryCatch({
        t_parsed <- parse_numeric_matrix(input$ft_trips, allow_forbidden = FALSE)
        d_parsed <- parse_numeric_matrix(input$ft_dist, allow_forbidden = FALSE)
        fl_from_to(
          t_parsed$matrix, d_parsed$matrix,
          unit_cost = input$ft_unit_cost, top_k = input$ft_top_k
        )
      }, error = function(e) {
        validate(need(FALSE, paste("Input error:", e$message)))
      })
    })

    output$ft_summary <- renderUI({
      res <- ft_res()
      tags$div(
        class = "alert alert-info",
        tags$strong(sprintf("Total Material Handling Cost: %.2f", res$total_cost))
      )
    })

    output$ft_cost_table <- renderUI({
      res <- ft_res()
      cm <- res$cost_matrix
      hl <- res$highlight_mask
      rnames <- rownames(cm)
      cnames <- colnames(cm)
      nr <- nrow(cm)
      nc <- ncol(cm)

      header_cells <- c(
        list(tags$th("From / To")),
        lapply(cnames, tags$th),
        list(tags$th("Row Total", style = "background-color: #eef2f7;"))
      )

      body_rows <- lapply(seq_len(nr), function(i) {
        cells <- lapply(seq_len(nc), function(j) {
          st <- if (hl[i, j]) {
            "background-color: #ffe0b2; font-weight: bold; color: #b71c1c;"
          } else {
            ""
          }
          tags$td(sprintf("%.2f", cm[i, j]), style = st)
        })
        tags$tr(
          tags$th(rnames[i]),
          cells,
          tags$td(
            sprintf("%.2f", res$row_totals[i]),
            style = "background-color: #eef2f7; font-weight: bold;"
          )
        )
      })

      col_tot_row <- tags$tr(
        tags$th("Col Total", style = "background-color: #eef2f7;"),
        lapply(seq_len(nc), function(j) {
          tags$td(
            sprintf("%.2f", res$col_totals[j]),
            style = "background-color: #eef2f7; font-weight: bold;"
          )
        }),
        tags$td(
          sprintf("%.2f", res$total_cost),
          style = "background-color: #d4e6f1; font-weight: bold;"
        )
      )

      tags$table(
        class = "table table-bordered table-condensed",
        tags$thead(tags$tr(header_cells)),
        tags$tbody(body_rows, col_tot_row)
      )
    })

    output$ft_top_table <- renderTable({
      ft_res()$top_flows
    }, striped = TRUE, bordered = TRUE, hover = TRUE)

    # --- 2. Assignment Model Server -------------------------------------------
    asg_res <- reactive({
      tryCatch({
        parsed <- parse_numeric_matrix(input$asg_matrix, allow_forbidden = TRUE)
        fl_assignment_model(parsed$matrix, parsed$forbidden)
      }, error = function(e) {
        validate(need(FALSE, paste("Input error:", e$message)))
      })
    })

    output$asg_summary <- renderUI({
      res <- asg_res()
      if (!res$feasible) {
        tags$div(
          class = "alert alert-danger",
          tags$strong("No feasible assignment exists because forbidden pairs (M) block all valid assignments.")
        )
      } else {
        dummy_note <- if (res$n_dummy_machines > 0) {
          sprintf(" (%d dummy machine(s) added to balance the matrix.)", res$n_dummy_machines)
        } else if (res$n_dummy_locations > 0) {
          sprintf(" (%d dummy location(s) added to balance the matrix.)", res$n_dummy_locations)
        } else {
          ""
        }
        tags$div(
          class = "alert alert-success",
          tags$strong(sprintf("Optimal Total Assignment Cost: %.2f%s", res$total_cost, dummy_note))
        )
      }
    })

    output$asg_table <- renderTable({
      asg_res()$assignment_table
    }, striped = TRUE, bordered = TRUE, hover = TRUE)

    output$asg_visual_matrix <- renderUI({
      res <- asg_res()
      mat <- res$padded_matrix
      forb <- res$padded_forbidden
      acols <- res$assign_cols
      rnames <- rownames(mat)
      cnames <- colnames(mat)

      header_cells <- c(list(tags$th("Machine / Location")), lapply(cnames, tags$th))
      body_rows <- lapply(seq_len(nrow(mat)), function(i) {
        cells <- lapply(seq_len(ncol(mat)), function(j) {
          is_sel <- (acols[i] == j)
          lbl <- if (forb[i, j]) "M" else sprintf("%.2f", mat[i, j])
          st <- if (is_sel && !forb[i, j]) {
            "background-color: #c8e6c9; font-weight: bold; color: #1b5e20;"
          } else if (forb[i, j]) {
            "background-color: #ffcdd2; color: #b71c1c;"
          } else {
            ""
          }
          cell_txt <- if (is_sel && !forb[i, j]) paste0(lbl, " *") else lbl
          tags$td(cell_txt, style = st)
        })
        tags$tr(tags$th(rnames[i]), cells)
      })

      tags$table(
        class = "table table-bordered table-condensed",
        tags$thead(tags$tr(header_cells)),
        tags$tbody(body_rows)
      )
    })

    # --- 3. Pairwise Exchange (CRAFT) Server ----------------------------------
    craft_res <- reactive({
      tryCatch({
        cdf <- parse_csv_text(input$craft_coords, header = TRUE)
        if (ncol(cdf) < 3) stop("Centroids table must have 3 columns: Dept, X, Y.")
        coords <- data.frame(
          Dept = as.character(cdf[[1]]),
          X = suppressWarnings(as.numeric(cdf[[2]])),
          Y = suppressWarnings(as.numeric(cdf[[3]])),
          stringsAsFactors = FALSE
        )
        if (any(is.na(coords$X)) || any(is.na(coords$Y))) {
          stop("Centroid X and Y values must be numeric.")
        }
        f_parsed <- parse_numeric_matrix(input$craft_flows, allow_forbidden = FALSE)
        fl_craft_exchange(coords, f_parsed$matrix)
      }, error = function(e) {
        validate(need(FALSE, paste("Input error:", e$message)))
      })
    })

    output$craft_summary <- renderUI({
      res <- craft_res()
      pct <- if (res$initial_cost > 0) 100 * res$total_savings / res$initial_cost else 0
      tags$div(
        class = "alert alert-info",
        tags$strong(sprintf(
          "Initial Cost: %.2f  |  Final Cost: %.2f  |  Total Savings: %.2f (%.1f%%)",
          res$initial_cost, res$final_cost, res$total_savings, pct
        ))
      )
    })

    output$craft_final_coords <- renderTable({
      craft_res()$final_coords
    }, striped = TRUE, bordered = TRUE)

    output$craft_iter_summary <- renderTable({
      craft_res()$iteration_summary
    }, striped = TRUE, bordered = TRUE)

    output$craft_cand_table <- renderTable({
      craft_res()$candidate_history
    }, striped = TRUE, bordered = TRUE, hover = TRUE)

    output$craft_plot <- renderPlot({
      res <- craft_res()
      ic <- res$initial_coords
      fc <- res$final_coords

      xr <- range(c(ic$X, fc$X))
      yr <- range(c(ic$Y, fc$Y))
      px <- max(diff(xr) * 0.2, 5)
      py <- max(diff(yr) * 0.2, 5)

      old_par <- par(mfrow = c(1, 2), mar = c(4, 4, 3, 1.5))
      on.exit(par(old_par), add = TRUE)

      plot(
        ic$X, ic$Y, pch = 21, bg = "#90caf9", col = "#0d47a1", cex = 2.6,
        xlim = c(xr[1] - px, xr[2] + px), ylim = c(yr[1] - py, yr[2] + py),
        xlab = "X", ylab = "Y",
        main = sprintf("Initial Layout (Cost = %.1f)", res$initial_cost)
      )
      grid()
      text(ic$X, ic$Y, labels = ic$Dept, cex = 0.9, font = 2)

      plot(
        fc$X, fc$Y, pch = 21, bg = "#a5d6a7", col = "#1b5e20", cex = 2.6,
        xlim = c(xr[1] - px, xr[2] + px), ylim = c(yr[1] - py, yr[2] + py),
        xlab = "X", ylab = "Y",
        main = sprintf("Final Layout (Cost = %.1f)", res$final_cost)
      )
      grid()
      text(fc$X, fc$Y, labels = fc$Dept, cex = 0.9, font = 2)
    })
  })
}
