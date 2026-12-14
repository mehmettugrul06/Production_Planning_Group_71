# ==============================================================================
# Facility Layout & Facility Location Core Engine (Assignment 4)
# Pure base R implementation - zero external solver dependencies
# ==============================================================================

# --- 0. Text / CSV Parsing Helpers --------------------------------------------

parse_csv_text <- function(txt, header = TRUE) {
  txt <- trimws(txt)
  if (!nzchar(txt)) stop("Input table is empty.")
  lines <- strsplit(txt, "\r?\n")[[1]]
  lines <- trimws(lines)
  lines <- lines[nzchar(lines)]
  if (length(lines) == 0) stop("Input table is empty.")
  sep_char <- if (grepl(",", lines[1])) {
    ","
  } else if (grepl(";", lines[1])) {
    ";"
  } else if (grepl("\t", lines[1])) {
    "\t"
  } else {
    ","
  }
  df <- utils::read.table(
    text = paste(lines, collapse = "\n"),
    sep = sep_char,
    header = header,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    strip.white = TRUE
  )
  df
}

parse_numeric_matrix <- function(txt, allow_forbidden = FALSE) {
  df <- parse_csv_text(txt, header = TRUE)
  if (ncol(df) < 2) stop("Matrix must include a row-name column and at least one data column.")
  rnames <- as.character(df[[1]])
  cnames <- colnames(df)[-1]
  raw_mat <- as.matrix(df[, -1, drop = FALSE])
  nrow_m <- nrow(raw_mat)
  ncol_m <- ncol(raw_mat)

  num_mat <- matrix(NA_real_, nrow = nrow_m, ncol = ncol_m, dimnames = list(rnames, cnames))
  forb_mat <- matrix(FALSE, nrow = nrow_m, ncol = ncol_m, dimnames = list(rnames, cnames))

  for (i in seq_len(nrow_m)) {
    for (j in seq_len(ncol_m)) {
      val_str <- trimws(as.character(raw_mat[i, j]))
      if (allow_forbidden && toupper(val_str) %in% c("M", "X", "NA", "-", "INF")) {
        forb_mat[i, j] <- TRUE
        num_mat[i, j] <- Inf
      } else {
        num_v <- suppressWarnings(as.numeric(val_str))
        if (is.na(num_v)) {
          stop(sprintf("Invalid numeric value '%s' at row '%s', column '%s'.",
                       val_str, rnames[i], cnames[j]))
        }
        num_mat[i, j] <- num_v
      }
    }
  }
  list(matrix = num_mat, forbidden = forb_mat, rownames = rnames, colnames = cnames)
}

# ==============================================================================
# PART A: FACILITY LAYOUT
# ==============================================================================

# --- A1. From-To Chart --------------------------------------------------------

fl_from_to <- function(trips_mat, dist_mat, unit_cost = 1, top_k = 3) {
  if (!all(dim(trips_mat) == dim(dist_mat))) {
    stop("Trips matrix and distance matrix must have the exact same dimensions.")
  }
  if (any(trips_mat < 0) || any(dist_mat < 0) || unit_cost < 0) {
    stop("Trips, distances, and unit cost must be non-negative.")
  }

  cost_mat <- trips_mat * dist_mat * unit_cost
  row_totals <- rowSums(cost_mat)
  col_totals <- colSums(cost_mat)
  total_cost <- sum(cost_mat)

  vals <- as.numeric(cost_mat)
  pos_idx <- which(vals > 0)
  highlight_mask <- matrix(FALSE, nrow = nrow(cost_mat), ncol = ncol(cost_mat))
  top_flows <- data.frame(
    Rank = integer(0), From = character(0), To = character(0),
    Trips = numeric(0), Distance = numeric(0), Cost = numeric(0),
    Share_Pct = numeric(0), stringsAsFactors = FALSE
  )

  if (length(pos_idx) > 0) {
    ord <- pos_idx[order(vals[pos_idx], decreasing = TRUE)]
    k <- min(as.integer(top_k), length(ord))
    if (k >= 1) {
      cutoff <- vals[ord[k]]
      chosen <- pos_idx[vals[pos_idx] >= cutoff - 1e-12]
      chosen <- chosen[order(vals[chosen], decreasing = TRUE)]
      highlight_mask[chosen] <- TRUE
      rc <- arrayInd(chosen, dim(cost_mat))
      rnames <- rownames(cost_mat)
      cnames <- colnames(cost_mat)
      top_flows <- data.frame(
        Rank = seq_along(chosen),
        From = rnames[rc[, 1]],
        To = cnames[rc[, 2]],
        Trips = round(trips_mat[chosen], 2),
        Distance = round(dist_mat[chosen], 2),
        Cost = round(cost_mat[chosen], 2),
        "Share (%)" = round(100 * cost_mat[chosen] / max(total_cost, 1e-12), 2),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }
  }

  list(
    cost_matrix = cost_mat,
    row_totals = row_totals,
    col_totals = col_totals,
    total_cost = total_cost,
    highlight_mask = highlight_mask,
    top_flows = top_flows
  )
}

# --- A2. Assignment Model (Exact Hungarian Algorithm, O(n^3)) -----------------

hungarian_solve <- function(cost_sq) {
  n <- nrow(cost_sq)
  u <- numeric(n + 1L)
  v <- numeric(n + 1L)
  p <- integer(n + 1L)
  way <- integer(n + 1L)

  for (i in seq_len(n)) {
    p[1L] <- i
    j0 <- 0L
    minv <- rep(Inf, n + 1L)
    used <- rep(FALSE, n + 1L)

    repeat {
      used[j0 + 1L] <- TRUE
      i0 <- p[j0 + 1L]
      delta <- Inf
      j1 <- 0L
      for (j in seq_len(n)) {
        if (!used[j + 1L]) {
          cur <- cost_sq[i0, j] - u[i0 + 1L] - v[j + 1L]
          if (cur < minv[j + 1L]) {
            minv[j + 1L] <- cur
            way[j + 1L] <- j0
          }
          if (minv[j + 1L] < delta) {
            delta <- minv[j + 1L]
            j1 <- j
          }
        }
      }
      for (j in 0:n) {
        if (used[j + 1L]) {
          u[p[j + 1L] + 1L] <- u[p[j + 1L] + 1L] + delta
          v[j + 1L] <- v[j + 1L] - delta
        } else {
          minv[j + 1L] <- minv[j + 1L] - delta
        }
      }
      j0 <- j1
      if (p[j0 + 1L] == 0L) break
    }

    repeat {
      j1 <- way[j0 + 1L]
      p[j0 + 1L] <- p[j1 + 1L]
      j0 <- j1
      if (j0 == 0L) break
    }
  }

  assign <- integer(n)
  for (j in seq_len(n)) {
    assign[p[j + 1L]] <- j
  }
  assign
}

fl_assignment_model <- function(cost_mat, forb_mat) {
  n_m <- nrow(cost_mat)
  n_l <- ncol(cost_mat)
  rnames <- rownames(cost_mat)
  cnames <- colnames(cost_mat)

  finite_vals <- cost_mat[!forb_mat & is.finite(cost_mat)]
  max_abs <- if (length(finite_vals) > 0) max(abs(finite_vals), 1) else 1
  n_sq <- max(n_m, n_l)
  big_M <- max(1e7, 1000 * max_abs * n_sq)

  work_mat <- cost_mat
  work_mat[forb_mat] <- big_M

  padded_rnames <- rnames
  padded_cnames <- cnames
  padded_forb <- forb_mat
  n_dummy_machines <- 0L
  n_dummy_locations <- 0L

  if (n_l > n_m) {
    n_dummy_machines <- n_l - n_m
    dummy_rows <- matrix(0, nrow = n_dummy_machines, ncol = n_l)
    dummy_names <- paste0("Dummy_Machine_", seq_len(n_dummy_machines))
    work_mat <- rbind(work_mat, dummy_rows)
    padded_forb <- rbind(padded_forb, matrix(FALSE, nrow = n_dummy_machines, ncol = n_l))
    padded_rnames <- c(rnames, dummy_names)
  } else if (n_m > n_l) {
    n_dummy_locations <- n_m - n_l
    dummy_cols <- matrix(0, nrow = n_m, ncol = n_dummy_locations)
    dummy_names <- paste0("Dummy_Location_", seq_len(n_dummy_locations))
    work_mat <- cbind(work_mat, dummy_cols)
    padded_forb <- cbind(padded_forb, matrix(FALSE, nrow = n_m, ncol = n_dummy_locations))
    padded_cnames <- c(cnames, dummy_names)
  }
  rownames(work_mat) <- padded_rnames
  colnames(work_mat) <- padded_cnames

  assign_cols <- hungarian_solve(work_mat)

  feasible <- TRUE
  rows <- vector("list", n_sq)
  total_cost <- 0
  for (i in seq_len(n_sq)) {
    j <- assign_cols[i]
    is_forb <- padded_forb[i, j]
    if (is_forb) feasible <- FALSE
    is_dummy <- (i > n_m) || (j > n_l)
    c_val <- if (is_forb) NA_real_ else work_mat[i, j]
    if (!is_forb) total_cost <- total_cost + c_val
    rows[[i]] <- data.frame(
      Machine = padded_rnames[i],
      "Assigned Location" = padded_cnames[j],
      Cost = if (is_forb) "Forbidden (M)" else sprintf("%.2f", c_val),
      Status = if (is_forb) "Infeasible" else if (is_dummy) "Dummy" else "Assigned",
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }

  assign_df <- do.call(rbind, rows)
  list(
    assignment_table = assign_df,
    total_cost = if (feasible) total_cost else NA_real_,
    feasible = feasible,
    n_dummy_machines = n_dummy_machines,
    n_dummy_locations = n_dummy_locations,
    padded_matrix = work_mat,
    padded_forbidden = padded_forb,
    assign_cols = assign_cols
  )
}

# --- A3. Pairwise Exchange (CRAFT Idea) ---------------------------------------

calc_layout_cost <- function(coords_df, flow_mat) {
  n <- nrow(coords_df)
  dist_mat <- matrix(0, nrow = n, ncol = n)
  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      dist_mat[i, j] <- abs(coords_df$X[i] - coords_df$X[j]) + abs(coords_df$Y[i] - coords_df$Y[j])
    }
  }
  sum(flow_mat * dist_mat)
}

fl_craft_exchange <- function(coords_df, flow_mat, max_iter = 50) {
  n <- nrow(coords_df)
  if (n < 2) stop("At least 2 departments are required for pairwise exchange.")
  if (!all(dim(flow_mat) == c(n, n))) {
    stop("Flow matrix dimensions must match the number of departments.")
  }

  cur_coords <- coords_df
  init_coords <- coords_df
  init_cost <- calc_layout_cost(cur_coords, flow_mat)
  cur_cost <- init_cost

  iter_summary <- list()
  all_candidates <- list()

  for (iter in seq_len(max_iter)) {
    cand_rows <- list()
    best_cost <- cur_cost
    best_pair <- NULL
    idx <- 0L

    for (i in 1:(n - 1)) {
      for (j in (i + 1):n) {
        idx <- idx + 1L
        test_coords <- cur_coords
        tmp_x <- test_coords$X[i]
        tmp_y <- test_coords$Y[i]
        test_coords$X[i] <- test_coords$X[j]
        test_coords$Y[i] <- test_coords$Y[j]
        test_coords$X[j] <- tmp_x
        test_coords$Y[j] <- tmp_y

        new_c <- calc_layout_cost(test_coords, flow_mat)
        delta <- new_c - cur_cost

        cand_rows[[idx]] <- data.frame(
          Iteration = iter,
          Swap = paste0(cur_coords$Dept[i], " <-> ", cur_coords$Dept[j]),
          "Current Cost" = round(cur_cost, 3),
          "Candidate Cost" = round(new_c, 3),
          "Change" = round(delta, 3),
          Selected = "",
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        if (new_c < best_cost - 1e-9) {
          best_cost <- new_c
          best_pair <- c(i, j)
        }
      }
    }

    cand_df <- do.call(rbind, cand_rows)

    if (!is.null(best_pair)) {
      i <- best_pair[1]
      j <- best_pair[2]
      best_label <- paste0(cur_coords$Dept[i], " <-> ", cur_coords$Dept[j])
      cand_df$Selected[cand_df$Swap == best_label] <- "BEST SWAP"

      tmp_x <- cur_coords$X[i]
      tmp_y <- cur_coords$Y[i]
      cur_coords$X[i] <- cur_coords$X[j]
      cur_coords$Y[i] <- cur_coords$Y[j]
      cur_coords$X[j] <- tmp_x
      cur_coords$Y[j] <- tmp_y

      iter_summary[[iter]] <- data.frame(
        Iteration = iter,
        "Applied Swap" = best_label,
        "Previous Cost" = round(cur_cost, 3),
        "New Cost" = round(best_cost, 3),
        "Savings" = round(cur_cost - best_cost, 3),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      cur_cost <- best_cost
      all_candidates[[iter]] <- cand_df
    } else {
      iter_summary[[iter]] <- data.frame(
        Iteration = iter,
        "Applied Swap" = "None (Optimal reached)",
        "Previous Cost" = round(cur_cost, 3),
        "New Cost" = round(cur_cost, 3),
        "Savings" = 0,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      all_candidates[[iter]] <- cand_df
      break
    }
  }

  list(
    initial_coords = init_coords,
    final_coords = cur_coords,
    initial_cost = init_cost,
    final_cost = cur_cost,
    total_savings = init_cost - cur_cost,
    iteration_summary = do.call(rbind, iter_summary),
    candidate_history = do.call(rbind, all_candidates)
  )
}

# ==============================================================================
# PART B: FACILITY LOCATION
# ==============================================================================

# --- B1a. Weighted Factor Rating ----------------------------------------------

loc_factor_rating <- function(df) {
  if (ncol(df) < 3) stop("Table must have Factor, Weight, and at least one candidate site column.")
  factors <- as.character(df[[1]])
  weights <- suppressWarnings(as.numeric(df[[2]]))
  if (any(is.na(weights)) || any(weights < 0)) stop("Weights must be non-negative numbers.")
  if (sum(weights) <= 0) stop("Sum of weights must be positive.")

  site_names <- colnames(df)[-(1:2)]
  score_mat <- sapply(df[, -(1:2), drop = FALSE], function(col) {
    v <- suppressWarnings(as.numeric(col))
    if (any(is.na(v))) stop("All site scores must be numeric.")
    v
  })
  if (is.null(dim(score_mat))) {
    score_mat <- matrix(score_mat, nrow = length(factors), ncol = length(site_names))
  }
  colnames(score_mat) <- site_names

  w_sum <- sum(weights)
  weighted_mat <- sweep(score_mat, 1, weights, "*")
  totals <- colSums(weighted_mat)
  norm_totals <- totals / w_sum

  detail_df <- data.frame(Factor = factors, Weight = weights, check.names = FALSE, stringsAsFactors = FALSE)
  for (s in site_names) {
    detail_df[[paste0(s, " (Weighted)")]] <- round(weighted_mat[, s], 3)
  }

  ord <- order(totals, decreasing = TRUE)
  ranking_df <- data.frame(
    Rank = seq_along(site_names),
    Site = site_names[ord],
    "Weighted Score" = round(totals[ord], 3),
    "Normalized Score" = round(norm_totals[ord], 3),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  list(
    detail_table = detail_df,
    ranking_table = ranking_df,
    weight_sum = w_sum,
    best_site = ranking_df$Site[1]
  )
}

# --- B1b. Location Break-Even Analysis ----------------------------------------

loc_breakeven <- function(df, eval_volume = 1000) {
  if (ncol(df) < 3) stop("Table must have columns: Site, Fixed_Cost, Variable_Cost.")
  sites <- as.character(df[[1]])
  fc <- suppressWarnings(as.numeric(df[[2]]))
  vc <- suppressWarnings(as.numeric(df[[3]]))
  if (any(is.na(fc)) || any(is.na(vc))) stop("Fixed and variable costs must be numeric.")
  n <- length(sites)

  cross_list <- list()
  c_idx <- 0L
  if (n >= 2) {
    for (i in 1:(n - 1)) {
      for (j in (i + 1):n) {
        if (abs(vc[i] - vc[j]) > 1e-12) {
          q_star <- (fc[i] - fc[j]) / (vc[j] - vc[i])
          if (q_star > 0) {
            c_idx <- c_idx + 1L
            tc_star <- fc[i] + vc[i] * q_star
            cross_list[[c_idx]] <- data.frame(
              Pair = paste0(sites[i], " vs ", sites[j]),
              "Crossover Volume (Q)" = round(q_star, 2),
              "Total Cost at Crossover" = round(tc_star, 2),
              check.names = FALSE,
              stringsAsFactors = FALSE
            )
          }
        }
      }
    }
  }
  cross_df <- if (length(cross_list) > 0) {
    res_c <- do.call(rbind, cross_list)
    res_c[order(res_c[["Crossover Volume (Q)"]]), , drop = FALSE]
  } else {
    data.frame(
      Pair = "No positive crossovers",
      "Crossover Volume (Q)" = NA_real_,
      "Total Cost at Crossover" = NA_real_,
      check.names = FALSE
    )
  }

  crit_q <- sort(unique(c(0, if (length(cross_list) > 0) cross_df[["Crossover Volume (Q)"]] else numeric(0))))
  mids <- numeric(length(crit_q))
  for (k in seq_along(crit_q)) {
    if (k < length(crit_q)) {
      mids[k] <- (crit_q[k] + crit_q[k + 1]) / 2
    } else {
      mids[k] <- max(crit_q[k] * 1.5 + 100, eval_volume * 1.2 + 100)
    }
  }
  best_per_seg <- vapply(mids, function(q) {
    which.min(fc + vc * q)
  }, integer(1))

  seg_rows <- list()
  s_idx <- 0L
  start_q <- crit_q[1]
  cur_win <- best_per_seg[1]
  if (length(best_per_seg) > 1) {
    for (k in 2:length(best_per_seg)) {
      if (best_per_seg[k] != cur_win) {
        s_idx <- s_idx + 1L
        seg_rows[[s_idx]] <- data.frame(
          "Volume Range" = sprintf("%.2f to %.2f", start_q, crit_q[k]),
          "Cheapest Site" = sites[cur_win],
          check.names = FALSE, stringsAsFactors = FALSE
        )
        start_q <- crit_q[k]
        cur_win <- best_per_seg[k]
      }
    }
  }
  s_idx <- s_idx + 1L
  seg_rows[[s_idx]] <- data.frame(
    "Volume Range" = sprintf(">= %.2f", start_q),
    "Cheapest Site" = sites[cur_win],
    check.names = FALSE, stringsAsFactors = FALSE
  )
  ranges_df <- do.call(rbind, seg_rows)

  eval_costs <- fc + vc * eval_volume
  ord_e <- order(eval_costs)
  eval_df <- data.frame(
    Rank = seq_len(n),
    Site = sites[ord_e],
    "Fixed Cost" = round(fc[ord_e], 2),
    "Variable Cost" = round(vc[ord_e], 2),
    "Total Cost at Q" = round(eval_costs[ord_e], 2),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  list(
    sites = sites,
    fc = fc,
    vc = vc,
    crossovers = cross_df,
    optimal_ranges = ranges_df,
    eval_table = eval_df,
    cheapest_site = eval_df$Site[1],
    cheapest_cost = eval_df[["Total Cost at Q"]][1]
  )
}

# --- B2. Load-Distance & Centre of Gravity ------------------------------------

loc_load_distance <- function(points_df, candidates_df, metric = "rectilinear") {
  px <- suppressWarnings(as.numeric(points_df[[2]]))
  py <- suppressWarnings(as.numeric(points_df[[3]]))
  pw <- suppressWarnings(as.numeric(points_df[[4]]))
  if (any(is.na(px)) || any(is.na(py)) || any(is.na(pw))) {
    stop("Existing points table must have numeric X, Y, and Load columns.")
  }
  if (any(pw < 0) || sum(pw) <= 0) stop("Loads must be non-negative with a positive total.")

  cg_x <- sum(pw * px) / sum(pw)
  cg_y <- sum(pw * py) / sum(pw)

  calc_ld <- function(x, y) {
    d <- if (metric == "rectilinear") {
      abs(x - px) + abs(y - py)
    } else {
      sqrt((x - px)^2 + (y - py)^2)
    }
    sum(pw * d)
  }

  cg_score <- calc_ld(cg_x, cg_y)

  c_names <- as.character(candidates_df[[1]])
  cx <- suppressWarnings(as.numeric(candidates_df[[2]]))
  cy <- suppressWarnings(as.numeric(candidates_df[[3]]))
  if (any(is.na(cx)) || any(is.na(cy))) {
    stop("Candidate sites table must have numeric X and Y columns.")
  }

  scores <- mapply(calc_ld, cx, cy)
  ord <- order(scores)

  res_df <- data.frame(
    Rank = seq_along(c_names),
    Site = c_names[ord],
    X = round(cx[ord], 3),
    Y = round(cy[ord], 3),
    "Load-Distance Score" = round(scores[ord], 3),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  list(
    points = data.frame(Point = as.character(points_df[[1]]), X = px, Y = py, Load = pw, stringsAsFactors = FALSE),
    candidates = data.frame(Site = c_names, X = cx, Y = cy, Score = scores, stringsAsFactors = FALSE),
    cg = list(x = cg_x, y = cg_y, score = cg_score),
    ranking_table = res_df,
    best_site = res_df$Site[1],
    metric = metric
  )
}

# --- B3. Single New Facility (Weighted Median & Weiszfeld) --------------------

weighted_median_axis <- function(coords, weights, labels) {
  ord <- order(coords)
  c_s <- coords[ord]
  w_s <- weights[ord]
  l_s <- labels[ord]
  cum_w <- cumsum(w_s)
  tot_w <- sum(w_s)
  half_w <- tot_w / 2

  idx <- which(cum_w >= half_w - 1e-12)[1]
  is_interval <- (abs(cum_w[idx] - half_w) < 1e-12) && (idx < length(c_s))
  opt_val <- c_s[idx]
  opt_note <- if (is_interval) {
    sprintf("Optimal interval: [%.3f, %.3f] (using %.3f)", c_s[idx], c_s[idx + 1], opt_val)
  } else {
    sprintf("Unique weighted median: %.3f", opt_val)
  }

  tbl <- data.frame(
    Point = l_s,
    Coordinate = round(c_s, 3),
    Weight = round(w_s, 3),
    "Cumulative Weight" = round(cum_w, 3),
    "Cumulative (%)" = round(100 * cum_w / tot_w, 2),
    Selected = ifelse(seq_along(c_s) == idx, "MEDIAN (>= W/2)", ""),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  list(opt = opt_val, half_weight = half_w, table = tbl, note = opt_note)
}

loc_single_facility <- function(points_df, tol = 1e-4, max_iter = 100) {
  p_names <- as.character(points_df[[1]])
  px <- suppressWarnings(as.numeric(points_df[[2]]))
  py <- suppressWarnings(as.numeric(points_df[[3]]))
  pw <- suppressWarnings(as.numeric(points_df[[4]]))
  if (any(is.na(px)) || any(is.na(py)) || any(is.na(pw))) {
    stop("Existing points must have numeric X, Y, and Weight columns.")
  }
  if (any(pw < 0) || sum(pw) <= 0) stop("Weights must be non-negative with a positive total.")

  wm_x <- weighted_median_axis(px, pw, p_names)
  wm_y <- weighted_median_axis(py, pw, p_names)
  rect_cost <- sum(pw * (abs(wm_x$opt - px) + abs(wm_y$opt - py)))

  x_cur <- sum(pw * px) / sum(pw)
  y_cur <- sum(pw * py) / sum(pw)

  euc_cost <- function(x, y) sum(pw * sqrt((x - px)^2 + (y - py)^2))

  iter_rows <- list()
  iter_rows[[1]] <- data.frame(
    Iteration = 0L,
    X = round(x_cur, 4),
    Y = round(y_cur, 4),
    "Weighted Euclidean Distance" = round(euc_cost(x_cur, y_cur), 4),
    "Step Change" = NA_real_,
    check.names = FALSE
  )

  converged <- FALSE
  for (k in seq_len(max_iter)) {
    d <- sqrt((x_cur - px)^2 + (y_cur - py)^2)
    zero_idx <- which(d < 1e-10)

    if (length(zero_idx) > 0) {
      m_idx <- zero_idx[1]
      other <- setdiff(seq_along(px), m_idx)
      if (length(other) == 0) {
        converged <- TRUE
        break
      }
      rx <- sum(pw[other] * (px[m_idx] - px[other]) / d[other])
      ry <- sum(pw[other] * (py[m_idx] - py[other]) / d[other])
      r_norm <- sqrt(rx^2 + ry^2)
      if (r_norm <= pw[m_idx] + 1e-10) {
        converged <- TRUE
        break
      }
      d[zero_idx] <- 1e-6
    }

    w_over_d <- pw / d
    x_new <- sum(w_over_d * px) / sum(w_over_d)
    y_new <- sum(w_over_d * py) / sum(w_over_d)
    step_diff <- sqrt((x_new - x_cur)^2 + (y_new - y_cur)^2)

    x_cur <- x_new
    y_cur <- y_new

    iter_rows[[k + 1L]] <- data.frame(
      Iteration = k,
      X = round(x_cur, 4),
      Y = round(y_cur, 4),
      "Weighted Euclidean Distance" = round(euc_cost(x_cur, y_cur), 4),
      "Step Change" = round(step_diff, 6),
      check.names = FALSE
    )

    if (step_diff < tol) {
      converged <- TRUE
      break
    }
  }

  iter_df <- do.call(rbind, iter_rows)

  list(
    points = data.frame(Point = p_names, X = px, Y = py, Weight = pw, stringsAsFactors = FALSE),
    cg = list(x = sum(pw * px) / sum(pw), y = sum(pw * py) / sum(pw)),
    rectilinear = list(
      x = wm_x$opt, y = wm_y$opt, cost = rect_cost,
      x_table = wm_x$table, y_table = wm_y$table,
      x_note = wm_x$note, y_note = wm_y$note,
      half_weight = wm_x$half_weight
    ),
    euclidean = list(
      x = x_cur, y = y_cur, cost = euc_cost(x_cur, y_cur),
      iterations = iter_df, converged = converged
    )
  )
}
