# ==============================================================================
# Inventory Planning Core Engine (Assignment 5)
# Modules: ABC Analysis, EOQ & ROP, EPQ, All-Units Quantity Discount, Newsvendor
# Pure base R + readxl/writexl support
# ==============================================================================

# --- 0. General Helpers & Unit Conversions ------------------------------------

inv_periods_per_year <- function(unit, work_days = 250) {
  if (is.na(work_days) || work_days <= 0) {
    stop("Working days per year must be a positive number.")
  }
  switch(
    tolower(unit),
    "day" = as.numeric(work_days),
    "week" = 52,
    "month" = 12,
    "year" = 1,
    stop("Invalid time unit. Choose day, week, month, or year.")
  )
}

inv_format_duration <- function(years_val, work_days = 250) {
  days_val <- years_val * work_days
  weeks_val <- years_val * 52
  months_val <- years_val * 12
  if (days_val < 14) {
    sprintf("%.1f working days", days_val)
  } else if (weeks_val < 12) {
    sprintf("%.1f weeks", weeks_val)
  } else if (months_val < 24) {
    sprintf("%.1f months", months_val)
  } else {
    sprintf("%.2f years", years_val)
  }
}

inv_read_table_file <- function(filepath, filename) {
  ext <- tolower(tools::file_ext(filename))
  if (ext %in% c("xlsx", "xls")) {
    df <- as.data.frame(readxl::read_excel(filepath))
  } else if (ext == "csv") {
    df <- tryCatch(
      utils::read.csv(filepath, stringsAsFactors = FALSE, check.names = FALSE),
      error = function(e) NULL
    )
    if (is.null(df) || ncol(df) <= 1) {
      df2 <- tryCatch(
        utils::read.csv2(filepath, stringsAsFactors = FALSE, check.names = FALSE),
        error = function(e) NULL
      )
      if (!is.null(df2) && ncol(df2) > 1) df <- df2
    }
  } else {
    stop("Unsupported file format. Please upload an Excel (.xlsx, .xls) or CSV (.csv) file.")
  }
  df
}

inv_validate_positive <- function(val, label, allow_zero = FALSE) {
  if (is.null(val) || length(val) == 0 || is.na(val) || !is.finite(val)) {
    stop(sprintf("Missing or invalid value for '%s'.", label))
  }
  if (allow_zero) {
    if (val < 0) stop(sprintf("'%s' cannot be negative (entered: %g).", label, val))
  } else {
    if (val <= 0) stop(sprintf("'%s' must be strictly positive (entered: %g).", label, val))
  }
}

inv_compute_h <- function(h_mode, h_direct, i_pct, unit_cost) {
  if (h_mode == "direct") {
    inv_validate_positive(h_direct, "Annual holding cost (h)", allow_zero = FALSE)
    return(as.numeric(h_direct))
  } else {
    inv_validate_positive(i_pct, "Annual holding rate I (%)", allow_zero = FALSE)
    inv_validate_positive(unit_cost, "Unit cost (c)", allow_zero = FALSE)
    return((as.numeric(i_pct) / 100) * as.numeric(unit_cost))
  }
}

# --- 1. ABC Analysis ----------------------------------------------------------

inv_abc_analysis <- function(df, code_col, demand_col, cost_col, limit_a = 80, limit_b = 95) {
  if (is.null(df) || nrow(df) == 0) stop("Uploaded item list is empty.")
  if (!(code_col %in% names(df)) || !(demand_col %in% names(df)) || !(cost_col %in% names(df))) {
    stop("Please select valid columns for Item Code, Annual Demand, and Unit Cost.")
  }
  inv_validate_positive(limit_a, "Class A cumulative % limit", allow_zero = FALSE)
  inv_validate_positive(limit_b, "Class B cumulative % limit", allow_zero = FALSE)
  if (limit_a >= limit_b || limit_b >= 100) {
    stop("Class limits must satisfy 0 < Class A limit < Class B limit < 100.")
  }

  codes <- as.character(df[[code_col]])
  dem <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df[[demand_col]]))))
  cst <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df[[cost_col]]))))

  if (any(is.na(codes)) || any(!nzchar(trimws(codes)))) {
    stop("Item code column contains missing values.")
  }
  if (any(is.na(dem)) || any(is.na(cst))) {
    stop("Annual demand or unit cost column contains missing or non-numeric values.")
  }
  if (any(dem < 0) || any(cst < 0)) {
    stop("Annual demand and unit cost cannot contain negative values.")
  }

  vol <- dem * cst
  total_vol <- sum(vol)
  if (total_vol <= 0) stop("Total annual dollar volume must be positive.")

  ord <- order(vol, decreasing = TRUE)
  codes <- codes[ord]
  dem <- dem[ord]
  cst <- cst[ord]
  vol <- vol[ord]

  vol_pct <- 100 * vol / total_vol
  cum_vol <- cumsum(vol)
  cum_pct <- 100 * cum_vol / total_vol
  n <- length(codes)
  item_cum_pct <- 100 * seq_len(n) / n

  # Assign classes based on cumulative % thresholds (first item always A if alone > limit_a)
  prev_cum <- c(0, cum_pct[-n])
  cls <- ifelse(
    cum_pct <= limit_a + 1e-9 | seq_len(n) == 1L,
    "A",
    ifelse(cum_pct <= limit_b + 1e-9 | prev_cum < limit_a - 1e-9, "B", "C")
  )
  # Ensure monotonic A -> B -> C strictly following threshold boundaries cleanly:
  cls <- character(n)
  for (i in seq_len(n)) {
    if (i == 1L || cum_pct[i] <= limit_a + 1e-9) {
      cls[i] <- "A"
    } else if (cum_pct[i] <= limit_b + 1e-9) {
      cls[i] <- "B"
    } else {
      cls[i] <- "C"
    }
  }

  result_tbl <- data.frame(
    Rank = seq_len(n),
    Item_Code = codes,
    Annual_Demand = round(dem, 2),
    Unit_Cost = round(cst, 2),
    Annual_Volume = round(vol, 2),
    Volume_Pct = round(vol_pct, 2),
    Cumulative_Volume = round(cum_vol, 2),
    Cumulative_Pct = round(cum_pct, 2),
    Item_Cum_Pct = round(item_cum_pct, 2),
    Class = cls,
    stringsAsFactors = FALSE
  )

  # Summary table by class
  classes <- c("A", "B", "C")
  sum_rows <- lapply(classes, function(cl) {
    idx <- which(cls == cl)
    cnt <- length(idx)
    v_sum <- if (cnt > 0) sum(vol[idx]) else 0
    data.frame(
      Class = cl,
      Item_Count = cnt,
      Pct_of_Items = round(100 * cnt / n, 2),
      Annual_Volume = round(v_sum, 2),
      Pct_of_Volume = round(100 * v_sum / total_vol, 2),
      stringsAsFactors = FALSE
    )
  })
  summary_tbl <- do.call(rbind, sum_rows)

  n_a <- summary_tbl$Item_Count[1]
  pct_a_items <- summary_tbl$Pct_of_Items[1]
  pct_a_vol <- summary_tbl$Pct_of_Volume[1]
  n_b <- summary_tbl$Item_Count[2]
  n_c <- summary_tbl$Item_Count[3]

  policy_sentence <- sprintf(
    "Focus tightest inventory control on %d Class A item(s) (%.1f%% of SKUs, generating %.1f%% of annual dollar volume), moderate control on %d Class B item(s), and simple control on %d Class C item(s).",
    n_a, pct_a_items, pct_a_vol, n_b, n_c
  )

  list(
    table = result_tbl,
    summary = summary_tbl,
    total_volume = total_vol,
    limit_a = limit_a,
    limit_b = limit_b,
    policy_sentence = policy_sentence
  )
}

# --- 2. EOQ & Reorder Point ---------------------------------------------------

inv_eoq_rop <- function(demand_val, demand_unit, setup_cost, h_mode, h_direct, i_pct,
                        unit_cost, lead_time_val, lead_time_unit, work_days = 250) {
  inv_validate_positive(demand_val, "Demand", allow_zero = FALSE)
  inv_validate_positive(setup_cost, "Ordering / setup cost (K)", allow_zero = FALSE)
  inv_validate_positive(lead_time_val, "Lead time", allow_zero = TRUE)
  inv_validate_positive(work_days, "Working days per year", allow_zero = FALSE)
  if (h_mode == "direct" && !is.null(unit_cost) && !is.na(unit_cost)) {
    inv_validate_positive(unit_cost, "Unit cost (c)", allow_zero = TRUE)
  }

  h <- inv_compute_h(h_mode, h_direct, i_pct, unit_cost)
  lambda <- demand_val * inv_periods_per_year(demand_unit, work_days)
  tau_years <- lead_time_val / inv_periods_per_year(lead_time_unit, work_days)

  # Exact EOQ
  q_exact <- sqrt(2 * setup_cost * lambda / h)
  q_round <- ceiling(q_exact)

  calc_policy <- function(Q) {
    n_orders <- lambda / Q
    cycle_yr <- Q / lambda
    cycle_days <- cycle_yr * work_days
    ord_cost <- setup_cost * lambda / Q
    hold_cost <- h * Q / 2
    tot_rel_cost <- ord_cost + hold_cost
    purch_cost <- if (!is.null(unit_cost) && !is.na(unit_cost) && unit_cost > 0) unit_cost * lambda else NA_real_
    tot_all_cost <- if (!is.na(purch_cost)) tot_rel_cost + purch_cost else NA_real_

    rop_pos_exact <- lambda * tau_years
    rop_pos_round <- ceiling(rop_pos_exact)

    orders_on_way <- floor(tau_years / cycle_yr)
    # Handle exact boundary where tau is exact multiple of cycle time
    if (orders_on_way > 0 && abs(tau_years - orders_on_way * cycle_yr) < 1e-10) {
      rop_onhand_exact <- 0
    } else {
      rop_onhand_exact <- rop_pos_exact - orders_on_way * Q
    }
    rop_onhand_round <- ceiling(max(0, rop_onhand_exact))

    list(
      Q = Q,
      n_orders = n_orders,
      cycle_yr = cycle_yr,
      cycle_days = cycle_days,
      ord_cost = ord_cost,
      hold_cost = hold_cost,
      tot_rel_cost = tot_rel_cost,
      purch_cost = purch_cost,
      tot_all_cost = tot_all_cost,
      rop_pos_exact = rop_pos_exact,
      rop_pos_round = rop_pos_round,
      orders_on_way = orders_on_way,
      rop_onhand_exact = rop_onhand_exact,
      rop_onhand_round = rop_onhand_round
    )
  }

  p_ex <- calc_policy(q_exact)
  p_rd <- calc_policy(q_round)

  policy_tbl <- data.frame(
    Metric = c(
      "Annual Demand (lambda, units/year)",
      "Annual Holding Cost (h, $/unit/year)",
      "Lead Time (working days)",
      "Order Quantity (Q*)",
      "Orders per Year",
      "Time Between Orders (working days)",
      "Time Between Orders (weeks)",
      "Reorder Point - Inventory Position (R = lambda * tau)",
      "Orders Already On The Way (m)",
      "Effective On-Hand Reorder Point (R_on-hand)",
      "Annual Ordering Cost ($)",
      "Annual Holding Cost ($)",
      "Annual Total Relevant Cost ($)"
    ),
    Exact_Continuous = c(
      round(lambda, 2), round(h, 4), round(tau_years * work_days, 2),
      round(p_ex$Q, 2), round(p_ex$n_orders, 2), round(p_ex$cycle_days, 2),
      round(p_ex$cycle_yr * 52, 2), round(p_ex$rop_pos_exact, 2),
      p_ex$orders_on_way, round(p_ex$rop_onhand_exact, 2),
      round(p_ex$ord_cost, 2), round(p_ex$hold_cost, 2), round(p_ex$tot_rel_cost, 2)
    ),
    Rounded_Policy = c(
      round(lambda, 2), round(h, 4), round(tau_years * work_days, 2),
      p_rd$Q, round(p_rd$n_orders, 2), round(p_rd$cycle_days, 2),
      round(p_rd$cycle_yr * 52, 2), p_rd$rop_pos_round,
      p_rd$orders_on_way, p_rd$rop_onhand_round,
      round(p_rd$ord_cost, 2), round(p_rd$hold_cost, 2), round(p_rd$tot_rel_cost, 2)
    ),
    stringsAsFactors = FALSE
  )

  if (!is.na(p_rd$purch_cost)) {
    extra <- data.frame(
      Metric = c("Annual Purchase Cost ($)", "Annual Total Cost incl. Purchase ($)"),
      Exact_Continuous = c(round(p_ex$purch_cost, 2), round(p_ex$tot_all_cost, 2)),
      Rounded_Policy = c(round(p_rd$purch_cost, 2), round(p_rd$tot_all_cost, 2)),
      stringsAsFactors = FALSE
    )
    policy_tbl <- rbind(policy_tbl, extra)
  }

  dur_str <- inv_format_duration(p_rd$cycle_yr, work_days)
  policy_sentence <- if (p_rd$orders_on_way > 0) {
    sprintf(
      "Order %d units whenever on-hand stock falls to %d units (with %d order(s) already on the way; inventory position ROP = %d units); this happens about every %s at an annual relevant cost of $%.2f.",
      p_rd$Q, p_rd$rop_onhand_round, p_rd$orders_on_way, p_rd$rop_pos_round, dur_str, p_rd$tot_rel_cost
    )
  } else {
    sprintf(
      "Order %d units when stock falls to %d units; this happens about every %s at an annual relevant cost of $%.2f.",
      p_rd$Q, p_rd$rop_onhand_round, dur_str, p_rd$tot_rel_cost
    )
  }

  list(
    lambda = lambda,
    h = h,
    tau_years = tau_years,
    work_days = work_days,
    exact = p_ex,
    rounded = p_rd,
    table = policy_tbl,
    policy_sentence = policy_sentence
  )
}

# --- 3. Production Lot Size (EPQ) ---------------------------------------------

inv_epq <- function(demand_val, demand_unit, prod_rate_val, prod_rate_unit,
                    setup_cost, h_mode, h_direct, i_pct, unit_cost,
                    lead_time_val = 0, lead_time_unit = "day", work_days = 250) {
  inv_validate_positive(demand_val, "Demand", allow_zero = FALSE)
  inv_validate_positive(prod_rate_val, "Production rate (P)", allow_zero = FALSE)
  inv_validate_positive(setup_cost, "Setup cost (K)", allow_zero = FALSE)
  inv_validate_positive(lead_time_val, "Lead time", allow_zero = TRUE)
  inv_validate_positive(work_days, "Working days per year", allow_zero = FALSE)

  h <- inv_compute_h(h_mode, h_direct, i_pct, unit_cost)
  lambda <- demand_val * inv_periods_per_year(demand_unit, work_days)
  P <- prod_rate_val * inv_periods_per_year(prod_rate_unit, work_days)
  tau_years <- lead_time_val / inv_periods_per_year(lead_time_unit, work_days)

  if (P <= lambda) {
    stop(sprintf(
      "Production rate P (%.2f units/year) must be strictly greater than demand rate lambda (%.2f units/year). Otherwise inventory cannot accumulate.",
      P, lambda
    ))
  }

  ratio <- lambda / P
  q_exact <- sqrt((2 * setup_cost * lambda) / (h * (1 - ratio)))
  q_round <- ceiling(q_exact)

  calc_epq <- function(Q) {
    cycle_yr <- Q / lambda
    uptime_yr <- Q / P
    downtime_yr <- cycle_yr - uptime_yr
    imax <- Q * (1 - ratio)
    runs_per_yr <- lambda / Q
    setup_c <- setup_cost * runs_per_yr
    hold_c <- h * imax / 2
    tot_c <- setup_c + hold_c
    rop_exact <- lambda * tau_years
    rop_round <- ceiling(rop_exact)
    list(
      Q = Q,
      runs_per_yr = runs_per_yr,
      cycle_yr = cycle_yr,
      cycle_days = cycle_yr * work_days,
      uptime_yr = uptime_yr,
      uptime_days = uptime_yr * work_days,
      downtime_yr = downtime_yr,
      downtime_days = downtime_yr * work_days,
      imax = imax,
      setup_cost = setup_c,
      hold_cost = hold_c,
      tot_cost = tot_c,
      rop_exact = rop_exact,
      rop_round = rop_round
    )
  }

  p_ex <- calc_epq(q_exact)
  p_rd <- calc_epq(q_round)

  policy_tbl <- data.frame(
    Metric = c(
      "Annual Demand (lambda, units/year)",
      "Annual Production Rate (P, units/year)",
      "Annual Holding Cost (h, $/unit/year)",
      "Production Lot Size (Q*)",
      "Production Runs per Year",
      "Uptime per Cycle (working days)",
      "Downtime per Cycle (working days)",
      "Total Cycle Time (working days)",
      "Maximum Inventory Level (I_max)",
      "Reorder Point (if lead time > 0)",
      "Annual Setup Cost ($)",
      "Annual Holding Cost ($)",
      "Annual Total Relevant Cost ($)"
    ),
    Exact_Continuous = c(
      round(lambda, 2), round(P, 2), round(h, 4),
      round(p_ex$Q, 2), round(p_ex$runs_per_yr, 2),
      round(p_ex$uptime_days, 2), round(p_ex$downtime_days, 2), round(p_ex$cycle_days, 2),
      round(p_ex$imax, 2), round(p_ex$rop_exact, 2),
      round(p_ex$setup_cost, 2), round(p_ex$hold_cost, 2), round(p_ex$tot_cost, 2)
    ),
    Rounded_Policy = c(
      round(lambda, 2), round(P, 2), round(h, 4),
      p_rd$Q, round(p_rd$runs_per_yr, 2),
      round(p_rd$uptime_days, 2), round(p_rd$downtime_days, 2), round(p_rd$cycle_days, 2),
      round(p_rd$imax, 2), p_rd$rop_round,
      round(p_rd$setup_cost, 2), round(p_rd$hold_cost, 2), round(p_rd$tot_cost, 2)
    ),
    stringsAsFactors = FALSE
  )

  dur_str <- inv_format_duration(p_rd$cycle_yr, work_days)
  rop_clause <- if (tau_years > 0) sprintf(" (start setup when stock reaches %d units)", p_rd$rop_round) else ""
  policy_sentence <- sprintf(
    "Produce lots of %d units%s; each run lasts %.1f working days followed by %.1f working days of downtime (every %s), reaching a peak stock of %.0f units at an annual relevant cost of $%.2f.",
    p_rd$Q, rop_clause, p_rd$uptime_days, p_rd$downtime_days, dur_str, p_rd$imax, p_rd$tot_cost
  )

  list(
    lambda = lambda,
    P = P,
    h = h,
    work_days = work_days,
    exact = p_ex,
    rounded = p_rd,
    table = policy_tbl,
    policy_sentence = policy_sentence
  )
}

# --- 4. All-Units Quantity Discount -------------------------------------------

inv_all_units_discount <- function(demand_val, demand_unit, setup_cost,
                                   h_mode, h_direct, i_pct,
                                   breaks_df, lead_time_val = 0, lead_time_unit = "day",
                                   work_days = 250) {
  inv_validate_positive(demand_val, "Demand", allow_zero = FALSE)
  inv_validate_positive(setup_cost, "Ordering cost (K)", allow_zero = FALSE)
  inv_validate_positive(lead_time_val, "Lead time", allow_zero = TRUE)
  inv_validate_positive(work_days, "Working days per year", allow_zero = FALSE)

  if (h_mode == "direct") {
    inv_validate_positive(h_direct, "Annual holding cost (h)", allow_zero = FALSE)
  } else {
    inv_validate_positive(i_pct, "Annual holding rate I (%)", allow_zero = FALSE)
  }

  if (is.null(breaks_df) || nrow(breaks_df) == 0) {
    stop("Please enter at least one price break range.")
  }

  min_q <- suppressWarnings(as.numeric(breaks_df$Min_Qty))
  price <- suppressWarnings(as.numeric(breaks_df$Unit_Price))
  if (any(is.na(min_q)) || any(is.na(price))) {
    stop("Price break table contains missing or non-numeric values.")
  }
  if (any(min_q < 0) || any(price <= 0)) {
    stop("Minimum quantities must be >= 0 and unit prices must be strictly positive.")
  }
  if (length(min_q) > 1 && any(diff(min_q) <= 0)) {
    stop("Price break minimum quantities must be in strictly increasing order (e.g., 0, 500, 1000).")
  }

  lambda <- demand_val * inv_periods_per_year(demand_unit, work_days)
  tau_years <- lead_time_val / inv_periods_per_year(lead_time_unit, work_days)
  n_tiers <- length(min_q)

  # Build upper bounds (exclusive / integer upper bound)
  upper_q <- c(min_q[-1] - 1e-9, Inf)
  range_labels <- character(n_tiers)
  for (j in seq_len(n_tiers)) {
    if (j < n_tiers) {
      range_labels[j] <- sprintf("%g to < %g", min_q[j], min_q[j + 1])
    } else {
      range_labels[j] <- sprintf(">= %g", min_q[j])
    }
  }

  rows <- vector("list", n_tiers)
  h_vec <- numeric(n_tiers)
  cand_q_vec <- numeric(n_tiers)
  tot_cost_vec <- numeric(n_tiers)

  for (j in seq_len(n_tiers)) {
    cj <- price[j]
    hj <- if (h_mode == "direct") as.numeric(h_direct) else (as.numeric(i_pct) / 100) * cj
    h_vec[j] <- hj

    eoq_exact <- sqrt(2 * setup_cost * lambda / hj)
    eoq_round <- ceiling(eoq_exact)

    low_bound <- max(1, ceiling(min_q[j]))
    is_realizable <- (eoq_exact >= min_q[j] - 1e-9) && (eoq_exact < upper_q[j])

    if (is_realizable) {
      cand_q <- max(low_bound, eoq_round)
      # Keep inside upper bound if integer ceiling bumped onto next tier
      if (j < n_tiers && cand_q >= min_q[j + 1]) {
        cand_q <- max(low_bound, floor(min_q[j + 1] - 1e-9))
      }
    } else if (eoq_exact < min_q[j]) {
      cand_q <- low_bound
    } else {
      # EOQ above this tier's upper limit; closest feasible quantity in this tier
      cand_q <- max(low_bound, floor(min_q[j + 1] - 1e-9))
    }

    purch_c <- cj * lambda
    ord_c <- setup_cost * lambda / cand_q
    hold_c <- hj * cand_q / 2
    tot_c <- purch_c + ord_c + hold_c

    cand_q_vec[j] <- cand_q
    tot_cost_vec[j] <- tot_c

    rows[[j]] <- data.frame(
      Tier = j,
      Quantity_Range = range_labels[j],
      Unit_Price = round(cj, 4),
      Holding_Cost_h = round(hj, 4),
      EOQ_Exact = round(eoq_exact, 2),
      Realizable = ifelse(is_realizable, "Yes", "No"),
      Candidate_Q = cand_q,
      Purchase_Cost = round(purch_c, 2),
      Ordering_Cost = round(ord_c, 2),
      Holding_Cost = round(hold_c, 2),
      Total_Annual_Cost = round(tot_c, 2),
      Best = "",
      stringsAsFactors = FALSE
    )
  }

  tbl <- do.call(rbind, rows)
  best_idx <- which.min(tot_cost_vec)
  tbl$Best[best_idx] <- "OPTIMAL"

  best_q <- cand_q_vec[best_idx]
  best_price <- price[best_idx]
  best_cost <- tot_cost_vec[best_idx]
  cycle_yr <- best_q / lambda
  dur_str <- inv_format_duration(cycle_yr, work_days)

  rop_pos <- ceiling(lambda * tau_years)
  m_open <- floor(tau_years / cycle_yr)
  rop_onhand <- ceiling(max(0, lambda * tau_years - m_open * best_q))

  rop_txt <- if (tau_years > 0) {
    if (m_open > 0) {
      sprintf(" when on-hand stock falls to %d units (%d order(s) on the way)", rop_onhand, m_open)
    } else {
      sprintf(" when stock falls to %d units", rop_onhand)
    }
  } else {
    ""
  }

  policy_sentence <- sprintf(
    "Order %d units at $%.2f per unit (Tier %d)%s; this happens about every %s at a minimum total annual cost of $%.2f.",
    best_q, best_price, best_idx, rop_txt, dur_str, best_cost
  )

  list(
    lambda = lambda,
    setup_cost = setup_cost,
    min_q = min_q,
    upper_q = upper_q,
    prices = price,
    h_vec = h_vec,
    best_idx = best_idx,
    best_q = best_q,
    best_price = best_price,
    best_cost = best_cost,
    rop_onhand = rop_onhand,
    table = tbl,
    policy_sentence = policy_sentence
  )
}

# --- 5. Single Period (Newsvendor) --------------------------------------------

inv_newsvendor_normal <- function(unit_cost, selling_price, salvage_val, penalty_cost = 0,
                                  mean_d, sd_d, start_inv = 0) {
  inv_validate_positive(unit_cost, "Unit cost (c)", allow_zero = FALSE)
  inv_validate_positive(selling_price, "Selling price (p)", allow_zero = FALSE)
  inv_validate_positive(salvage_val, "Salvage value (v)", allow_zero = TRUE)
  inv_validate_positive(penalty_cost, "Lost customer penalty cost (g)", allow_zero = TRUE)
  inv_validate_positive(mean_d, "Mean demand", allow_zero = FALSE)
  inv_validate_positive(sd_d, "Standard deviation of demand", allow_zero = FALSE)
  inv_validate_positive(start_inv, "Starting inventory (u)", allow_zero = TRUE)

  co <- unit_cost - salvage_val
  cu <- selling_price - unit_cost + penalty_cost
  if (co <= 0) {
    stop(sprintf("Overage cost c_o = c - v must be positive (currently %.2f). Salvage value must be less than unit cost.", co))
  }
  if (cu <= 0) {
    stop(sprintf("Underage cost c_u = p - c + g must be positive (currently %.2f). Selling price + penalty must exceed unit cost.", cu))
  }

  cr <- cu / (cu + co)
  z_star <- stats::qnorm(cr)
  q_exact <- max(0, mean_d + z_star * sd_d)
  q_round <- ceiling(q_exact)
  u_round <- floor(start_inv)
  order_qty <- max(0, q_round - u_round)

  eval_q <- function(Q) {
    z <- (Q - mean_d) / sd_d
    # Standard normal loss function L(z) = phi(z) - z * (1 - Phi(z))
    loss_z <- stats::dnorm(z) - z * (1 - stats::pnorm(z))
    exp_shortage <- sd_d * loss_z
    exp_sales <- mean_d - exp_shortage
    exp_leftover <- Q - exp_sales
    exp_mismatch_cost <- co * exp_leftover + cu * exp_shortage
    exp_profit <- selling_price * exp_sales + salvage_val * exp_leftover -
      unit_cost * Q - penalty_cost * exp_shortage
    list(
      Q = Q, z = z, exp_sales = exp_sales, exp_leftover = exp_leftover,
      exp_shortage = exp_shortage, exp_mismatch_cost = exp_mismatch_cost,
      exp_profit = exp_profit
    )
  }

  ex_res <- eval_q(q_exact)
  rd_res <- eval_q(q_round)

  policy_tbl <- data.frame(
    Metric = c(
      "Overage Cost (c_o = c - v)",
      "Underage Cost (c_u = p - c + g)",
      "Critical Ratio (CR = c_u / (c_u + c_o))",
      "Standard Normal z*",
      "Optimal Order-Up-To Level (Q*)",
      "Starting Inventory (u)",
      "Units to Order (max(0, Q* - u))",
      "Expected Sales (units)",
      "Expected Leftover (units)",
      "Expected Shortage (units)",
      "Expected Overage + Underage Cost ($)",
      "Expected Profit ($)"
    ),
    Exact_Continuous = c(
      round(co, 4), round(cu, 4), round(cr, 4), round(z_star, 4),
      round(q_exact, 2), round(start_inv, 2), round(max(0, q_exact - start_inv), 2),
      round(ex_res$exp_sales, 2), round(ex_res$exp_leftover, 2), round(ex_res$exp_shortage, 2),
      round(ex_res$exp_mismatch_cost, 2), round(ex_res$exp_profit, 2)
    ),
    Rounded_Policy = c(
      round(co, 4), round(cu, 4), round(cr, 4), round(rd_res$z, 4),
      q_round, u_round, order_qty,
      round(rd_res$exp_sales, 2), round(rd_res$exp_leftover, 2), round(rd_res$exp_shortage, 2),
      round(rd_res$exp_mismatch_cost, 2), round(rd_res$exp_profit, 2)
    ),
    stringsAsFactors = FALSE
  )

  policy_sentence <- if (order_qty > 0) {
    sprintf(
      "Target a stock level of %d units (CR = %.3f); with %d unit(s) already on hand, order %d unit(s) for an expected profit of $%.2f and mismatch cost of $%.2f.",
      q_round, cr, u_round, order_qty, rd_res$exp_profit, rd_res$exp_mismatch_cost
    )
  } else {
    sprintf(
      "Target stock level is %d units (CR = %.3f); since starting inventory (%d units) already covers Q*, order 0 units.",
      q_round, cr, u_round
    )
  }

  list(
    mode = "normal",
    co = co, cu = cu, cr = cr, z_star = z_star,
    mean_d = mean_d, sd_d = sd_d,
    q_exact = q_exact, q_round = q_round,
    start_inv = u_round, order_qty = order_qty,
    table = policy_tbl,
    policy_sentence = policy_sentence
  )
}

inv_newsvendor_discrete <- function(unit_cost, selling_price, salvage_val, penalty_cost = 0,
                                    disc_df, start_inv = 0) {
  inv_validate_positive(unit_cost, "Unit cost (c)", allow_zero = FALSE)
  inv_validate_positive(selling_price, "Selling price (p)", allow_zero = FALSE)
  inv_validate_positive(salvage_val, "Salvage value (v)", allow_zero = TRUE)
  inv_validate_positive(penalty_cost, "Lost customer penalty cost (g)", allow_zero = TRUE)
  inv_validate_positive(start_inv, "Starting inventory (u)", allow_zero = TRUE)

  co <- unit_cost - salvage_val
  cu <- selling_price - unit_cost + penalty_cost
  if (co <= 0) {
    stop(sprintf("Overage cost c_o = c - v must be positive (currently %.2f).", co))
  }
  if (cu <= 0) {
    stop(sprintf("Underage cost c_u = p - c + g must be positive (currently %.2f).", cu))
  }

  if (is.null(disc_df) || nrow(disc_df) < 2) {
    stop("Discrete demand table must contain at least 2 rows (Demand, Probability).")
  }
  d_vals <- suppressWarnings(as.numeric(gsub(",", ".", as.character(disc_df[[1]]))))
  p_vals <- suppressWarnings(as.numeric(gsub(",", ".", as.character(disc_df[[2]]))))
  if (any(is.na(d_vals)) || any(is.na(p_vals))) {
    stop("Discrete demand table contains missing or non-numeric values.")
  }
  if (any(d_vals < 0) || any(p_vals < 0)) {
    stop("Demand values and probabilities cannot be negative.")
  }
  p_sum <- sum(p_vals)
  if (abs(p_sum - 1) > 0.01) {
    stop(sprintf("Probabilities must sum to 1.00 (currently sum to %.4f).", p_sum))
  }
  p_vals <- p_vals / p_sum

  ord <- order(d_vals)
  d_vals <- d_vals[ord]
  p_vals <- p_vals[ord]
  cdf <- cumsum(p_vals)

  cr <- cu / (cu + co)
  idx <- which(cdf >= cr - 1e-12)[1]
  q_exact <- d_vals[idx]
  q_round <- ceiling(q_exact)
  u_round <- floor(start_inv)
  order_qty <- max(0, q_round - u_round)

  eval_disc <- function(Q) {
    exp_sales <- sum(pmin(d_vals, Q) * p_vals)
    exp_leftover <- sum(pmax(0, Q - d_vals) * p_vals)
    exp_shortage <- sum(pmax(0, d_vals - Q) * p_vals)
    exp_mismatch <- co * exp_leftover + cu * exp_shortage
    exp_profit <- selling_price * exp_sales + salvage_val * exp_leftover -
      unit_cost * Q - penalty_cost * exp_shortage
    list(
      exp_sales = exp_sales, exp_leftover = exp_leftover,
      exp_shortage = exp_shortage, exp_mismatch_cost = exp_mismatch,
      exp_profit = exp_profit
    )
  }

  rd_res <- eval_disc(q_round)

  dist_tbl <- data.frame(
    Demand = d_vals,
    Probability = round(p_vals, 4),
    Cumulative_Prob = round(cdf, 4),
    Selected = ifelse(seq_along(d_vals) == idx, "Q* (F(Q) >= CR)", ""),
    stringsAsFactors = FALSE
  )

  policy_tbl <- data.frame(
    Metric = c(
      "Overage Cost (c_o = c - v)",
      "Underage Cost (c_u = p - c + g)",
      "Critical Ratio (CR = c_u / (c_u + c_o))",
      "Optimal Order-Up-To Level (Q*)",
      "Starting Inventory (u)",
      "Units to Order (max(0, Q* - u))",
      "Expected Sales (units)",
      "Expected Leftover (units)",
      "Expected Shortage (units)",
      "Expected Overage + Underage Cost ($)",
      "Expected Profit ($)"
    ),
    Value = c(
      round(co, 4), round(cu, 4), round(cr, 4),
      q_round, u_round, order_qty,
      round(rd_res$exp_sales, 2), round(rd_res$exp_leftover, 2), round(rd_res$exp_shortage, 2),
      round(rd_res$exp_mismatch_cost, 2), round(rd_res$exp_profit, 2)
    ),
    stringsAsFactors = FALSE
  )

  policy_sentence <- if (order_qty > 0) {
    sprintf(
      "Target a stock level of %d units (CR = %.3f); with %d unit(s) already on hand, order %d unit(s) for an expected profit of $%.2f and mismatch cost of $%.2f.",
      q_round, cr, u_round, order_qty, rd_res$exp_profit, rd_res$exp_mismatch_cost
    )
  } else {
    sprintf(
      "Target stock level is %d units (CR = %.3f); since starting inventory (%d units) already covers Q*, order 0 units.",
      q_round, cr, u_round
    )
  }

  list(
    mode = "discrete",
    co = co, cu = cu, cr = cr,
    q_exact = q_exact, q_round = q_round,
    start_inv = u_round, order_qty = order_qty,
    dist_table = dist_tbl,
    table = policy_tbl,
    policy_sentence = policy_sentence
  )
}
