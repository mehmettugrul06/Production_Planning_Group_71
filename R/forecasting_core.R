# ==============================================================================
# Forecasting Core Engine (Assignment 2)
# Pure base R + readxl implementation for Stationary, Trend, Seasonal & Box-Jenkins
# ==============================================================================

# --- 1. File Reading & Utilities ----------------------------------------------

read_series_file <- function(filepath, filename) {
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

get_numeric_columns <- function(df) {
  if (is.null(df) || ncol(df) == 0) return(character(0))
  is_num <- vapply(df, function(col) {
    if (is.numeric(col)) return(TRUE)
    vals <- suppressWarnings(as.numeric(gsub(",", ".", as.character(col))))
    mean(!is.na(vals)) > 0.7
  }, logical(1))
  names(df)[is_num]
}

extract_numeric_series <- function(df, col_name) {
  raw <- df[[col_name]]
  if (!is.numeric(raw)) {
    raw <- suppressWarnings(as.numeric(gsub(",", ".", as.character(raw))))
  }
  raw[!is.na(raw)]
}

calc_errors <- function(actual, forecast) {
  valid <- !is.na(actual) & !is.na(forecast) & is.finite(actual) & is.finite(forecast)
  if (!any(valid)) {
    return(list(MAD = NA_real_, MSE = NA_real_, MAPE = NA_real_, evaluated = "None"))
  }
  idx <- which(valid)
  a <- actual[idx]
  f <- forecast[idx]
  e <- f - a
  mad <- mean(abs(e))
  mse <- mean(e^2)
  nz <- abs(a) > 1e-12
  mape <- if (any(nz)) mean(abs(e[nz] / a[nz])) * 100 else NA_real_
  eval_str <- paste0(min(idx), "-", max(idx))
  list(MAD = mad, MSE = mse, MAPE = mape, evaluated = eval_str)
}

get_metric_value <- function(err, criterion = "MAD") {
  val <- err[[criterion]]
  if (is.null(val) || is.na(val) || !is.finite(val)) Inf else val
}

fit_init_regression <- function(y) {
  t_idx <- seq_along(y)
  fit <- stats::lm(y ~ t_idx)
  cf <- stats::coef(fit)
  list(
    level = unname(cf[1]),
    slope = if (length(cf) >= 2 && !is.na(cf[2])) unname(cf[2]) else 0
  )
}

# --- 2. Stationary: Moving Average (MA) ---------------------------------------

fc_moving_average <- function(y, N = 3, h = 1) {
  n <- length(y)
  N <- as.integer(N)
  if (N < 1 || N >= n) stop("N must be between 1 and n - 1.")
  fitted <- rep(NA_real_, n)
  for (t in (N + 1):n) {
    fitted[t] <- mean(y[(t - N):(t - 1)])
  }
  next_val <- mean(y[(n - N + 1):n])
  future <- rep(next_val, h)
  err <- calc_errors(y, fitted)
  list(
    method = paste0("Moving Average (N = ", N, ")"),
    actual = y,
    fitted = fitted,
    future = future,
    errors = err,
    params = list(N = N)
  )
}

search_moving_average <- function(y, criterion = "MAD", max_N = NULL) {
  n <- length(y)
  if (is.null(max_N)) max_N <- min(n - 1, 24)
  candidates <- seq_len(max_N)
  candidates <- candidates[candidates >= 1 & candidates <= (n - 1)]
  results <- lapply(candidates, function(k) {
    res <- fc_moving_average(y, N = k, h = 1)
    data.frame(
      N = k,
      MAD = res$errors$MAD,
      MSE = res$errors$MSE,
      MAPE = res$errors$MAPE
    )
  })
  tbl <- do.call(rbind, results)
  best_idx <- which.min(tbl[[criterion]])
  list(best_N = tbl$N[best_idx], table = tbl)
}

# --- 3. Stationary: Weighted Moving Average (WMA) -----------------------------

fc_weighted_ma <- function(y, weights = c(0.5, 0.3, 0.2), h = 1) {
  n <- length(y)
  w <- as.numeric(weights)
  w <- w[!is.na(w)]
  N <- length(w)
  if (N < 1 || N >= n) stop("Number of weights must be between 1 and n - 1.")
  if (any(w < 0)) stop("Weights must be non-negative.")
  if (sum(w) <= 0) stop("Sum of weights must be positive.")
  w <- w / sum(w) # normalize so sum(w) == 1 (w[1] = most recent period)
  
  fitted <- rep(NA_real_, n)
  for (t in (N + 1):n) {
    past_vals <- rev(y[(t - N):(t - 1)]) # y[t-1], y[t-2], ..., y[t-N]
    fitted[t] <- sum(w * past_vals)
  }
  last_vals <- rev(y[(n - N + 1):n])
  next_val <- sum(w * last_vals)
  future <- rep(next_val, h)
  err <- calc_errors(y, fitted)
  list(
    method = paste0("Weighted Moving Average (N = ", N, ")"),
    actual = y,
    fitted = fitted,
    future = future,
    errors = err,
    params = list(N = N, weights = w)
  )
}

search_weighted_ma <- function(y, N = 3, criterion = "MAD") {
  n <- length(y)
  N <- as.integer(N)
  if (N < 2 || N >= n) stop("N must be between 2 and n - 1 for weight optimization.")
  
  obj <- function(par) {
    ex <- exp(par - max(par))
    w <- ex / sum(ex)
    res <- fc_weighted_ma(y, weights = w, h = 1)
    get_metric_value(res$errors, criterion)
  }
  
  init_par <- seq(0, -1, length.out = N)
  opt <- stats::optim(init_par, obj, method = "Nelder-Mead", control = list(maxit = 1000))
  ex <- exp(opt$par - max(opt$par))
  best_w <- ex / sum(ex)
  list(best_weights = round(best_w, 4), value = opt$value)
}

# --- 4. Stationary: Simple Exponential Smoothing (SES) ------------------------

fc_ses <- function(y, alpha = 0.2, init_level = NULL, h = 1) {
  n <- length(y)
  if (alpha <= 0 || alpha >= 1) stop("Alpha must be strictly between 0 and 1.")
  if (is.null(init_level) || is.na(init_level)) {
    init_level <- fit_init_regression(y)$level
  }
  S <- numeric(n)
  fitted <- numeric(n)
  prev_S <- init_level
  for (t in seq_len(n)) {
    fitted[t] <- prev_S
    S[t] <- alpha * y[t] + (1 - alpha) * prev_S
    prev_S <- S[t]
  }
  future <- rep(S[n], h)
  err <- calc_errors(y, fitted)
  list(
    method = sprintf("Simple Exponential Smoothing (alpha = %.3f)", alpha),
    actual = y,
    fitted = fitted,
    future = future,
    level = S,
    errors = err,
    params = list(alpha = alpha, init_level = init_level)
  )
}

search_ses <- function(y, init_level = NULL, criterion = "MAD") {
  if (is.null(init_level) || is.na(init_level)) {
    init_level <- fit_init_regression(y)$level
  }
  grid <- seq(0.01, 0.99, by = 0.01)
  vals <- vapply(grid, function(a) {
    res <- fc_ses(y, alpha = a, init_level = init_level, h = 1)
    get_metric_value(res$errors, criterion)
  }, numeric(1))
  best_idx <- which.min(vals)
  list(
    best_alpha = grid[best_idx],
    table = data.frame(alpha = grid, score = vals)
  )
}

# --- 5. Stationary: Seasonal Factors (Quick & Dirty Method) -------------------

fc_seasonal_factors <- function(y, m = 4, h = 4) {
  n <- length(y)
  m <- as.integer(m)
  if (m < 2 || m > floor(n / 2)) stop("Season length m must be between 2 and floor(n/2).")
  
  overall_mean <- mean(y)
  if (abs(overall_mean) < 1e-12) stop("Series mean is zero; cannot compute seasonal ratios.")
  
  raw_ratios <- y / overall_mean
  seasons <- ((seq_len(n) - 1) %% m) + 1
  factors <- vapply(seq_len(m), function(s) mean(raw_ratios[seasons == s]), numeric(1))
  factors <- factors * (m / sum(factors)) # normalize so sum(factors) = m
  
  fitted <- overall_mean * factors[seasons]
  fut_seasons <- (((n + seq_len(h)) - 1) %% m) + 1
  future <- overall_mean * factors[fut_seasons]
  err <- calc_errors(y, fitted)
  
  list(
    method = paste0("Seasonal Factors - Quick & Dirty (m = ", m, ")"),
    actual = y,
    fitted = fitted,
    future = future,
    factors = factors,
    overall_mean = overall_mean,
    errors = err,
    params = list(m = m)
  )
}

search_seasonal_factors <- function(y, criterion = "MAD") {
  n <- length(y)
  max_m <- min(floor(n / 2), 24)
  if (max_m < 2) stop("Not enough observations to search for seasonal period m.")
  candidates <- 2:max_m
  rows <- lapply(candidates, function(m) {
    res <- fc_seasonal_factors(y, m = m, h = 1)
    data.frame(m = m, MAD = res$errors$MAD, MSE = res$errors$MSE, MAPE = res$errors$MAPE)
  })
  tbl <- do.call(rbind, rows)
  best_idx <- which.min(tbl[[criterion]])
  list(best_m = tbl$m[best_idx], table = tbl)
}

# --- 6. Trend: Holt's Method (Double Exponential Smoothing) -------------------

fc_holt <- function(y, alpha = 0.2, beta = 0.1, init_level = NULL, init_slope = NULL, h = 4) {
  n <- length(y)
  if (alpha <= 0 || alpha >= 1 || beta <= 0 || beta >= 1) {
    stop("Alpha and beta must be strictly between 0 and 1.")
  }
  if (is.null(init_level) || is.na(init_level) || is.null(init_slope) || is.na(init_slope)) {
    reg <- fit_init_regression(y)
    if (is.null(init_level) || is.na(init_level)) init_level <- reg$level
    if (is.null(init_slope) || is.na(init_slope)) init_slope <- reg$slope
  }
  
  S <- numeric(n)
  G <- numeric(n)
  fitted <- numeric(n)
  prev_S <- init_level
  prev_G <- init_slope
  
  for (t in seq_len(n)) {
    fitted[t] <- prev_S + prev_G
    S[t] <- alpha * y[t] + (1 - alpha) * (prev_S + prev_G)
    G[t] <- beta * (S[t] - prev_S) + (1 - beta) * prev_G
    prev_S <- S[t]
    prev_G <- G[t]
  }
  future <- S[n] + seq_len(h) * G[n]
  err <- calc_errors(y, fitted)
  
  list(
    method = sprintf("Holt's Method (alpha = %.3f, beta = %.3f)", alpha, beta),
    actual = y,
    fitted = fitted,
    future = future,
    level = S,
    slope = G,
    errors = err,
    params = list(alpha = alpha, beta = beta, init_level = init_level, init_slope = init_slope)
  )
}

search_holt <- function(y, init_level = NULL, init_slope = NULL, criterion = "MAD") {
  reg <- fit_init_regression(y)
  if (is.null(init_level) || is.na(init_level)) init_level <- reg$level
  if (is.null(init_slope) || is.na(init_slope)) init_slope <- reg$slope
  
  grid_vals <- seq(0.05, 0.95, by = 0.1)
  best_score <- Inf
  best_par <- c(0.2, 0.1)
  
  for (a in grid_vals) {
    for (b in grid_vals) {
      res <- fc_holt(y, alpha = a, beta = b, init_level = init_level, init_slope = init_slope, h = 1)
      sc <- get_metric_value(res$errors, criterion)
      if (sc < best_score) {
        best_score <- sc
        best_par <- c(a, b)
      }
    }
  }
  
  obj <- function(par) {
    res <- fc_holt(y, alpha = par[1], beta = par[2], init_level = init_level, init_slope = init_slope, h = 1)
    get_metric_value(res$errors, criterion)
  }
  opt <- tryCatch(
    stats::optim(best_par, obj, method = "L-BFGS-B", lower = c(0.01, 0.01), upper = c(0.99, 0.99)),
    error = function(e) list(par = best_par, value = best_score)
  )
  final_par <- if (opt$value < best_score) opt$par else best_par
  list(best_alpha = round(final_par[1], 4), best_beta = round(final_par[2], 4))
}

# --- 7. Seasonal: Classical Decomposition with Moving Averages ----------------

fc_seasonal_decomp <- function(y, m = 4, type = "multiplicative", h = 4) {
  n <- length(y)
  m <- as.integer(m)
  if (m < 2 || m > floor(n / 2)) stop("Season length m must be between 2 and floor(n/2).")
  
  # Centered moving average weights
  if (m %% 2 == 1) {
    f_weights <- rep(1 / m, m)
  } else {
    f_weights <- c(0.5, rep(1, m - 1), 0.5) / m
  }
  cma <- as.numeric(stats::filter(y, f_weights, sides = 2))
  
  seasons <- ((seq_len(n) - 1) %% m) + 1
  
  if (type == "multiplicative") {
    if (any(cma[!is.na(cma)] <= 0)) stop("Multiplicative decomposition requires positive centered moving averages.")
    detrended <- y / cma
    factors <- vapply(seq_len(m), function(s) mean(detrended[seasons == s], na.rm = TRUE), numeric(1))
    factors <- factors * (m / sum(factors))
    deseas <- y / factors[seasons]
  } else {
    detrended <- y - cma
    factors <- vapply(seq_len(m), function(s) mean(detrended[seasons == s], na.rm = TRUE), numeric(1))
    factors <- factors - mean(factors)
    deseas <- y - factors[seasons]
  }
  
  # Fit linear trend on deseasonalized series
  t_idx <- seq_len(n)
  trend_fit <- stats::lm(deseas ~ t_idx)
  a <- unname(stats::coef(trend_fit)[1])
  b <- unname(stats::coef(trend_fit)[2])
  trend_vals <- a + b * t_idx
  
  fut_t <- n + seq_len(h)
  fut_trend <- a + b * fut_t
  fut_seasons <- ((fut_t - 1) %% m) + 1
  
  if (type == "multiplicative") {
    fitted <- trend_vals * factors[seasons]
    future <- fut_trend * factors[fut_seasons]
  } else {
    fitted <- trend_vals + factors[seasons]
    future <- fut_trend + factors[fut_seasons]
  }
  
  err <- calc_errors(y, fitted)
  list(
    method = sprintf("Seasonal Decomposition (%s, m = %d)", tools::toTitleCase(type), m),
    actual = y,
    fitted = fitted,
    future = future,
    cma = cma,
    deseasonalized = deseas,
    trend = trend_vals,
    factors = factors,
    trend_intercept = a,
    trend_slope = b,
    errors = err,
    params = list(m = m, type = type)
  )
}

search_seasonal_decomp <- function(y, type = "multiplicative", criterion = "MAD") {
  n <- length(y)
  max_m <- min(floor(n / 2), 24)
  if (max_m < 2) stop("Not enough observations to search for seasonal period m.")
  candidates <- 2:max_m
  rows <- lapply(candidates, function(m) {
    res <- tryCatch(fc_seasonal_decomp(y, m = m, type = type, h = 1), error = function(e) NULL)
    if (is.null(res)) return(NULL)
    data.frame(m = m, MAD = res$errors$MAD, MSE = res$errors$MSE, MAPE = res$errors$MAPE)
  })
  tbl <- do.call(rbind, Filter(Negate(is.null), rows))
  if (is.null(tbl) || nrow(tbl) == 0) stop("Could not fit decomposition for any m.")
  best_idx <- which.min(tbl[[criterion]])
  list(best_m = tbl$m[best_idx], table = tbl)
}

# --- 8. Seasonal: Winters' Method (Triple Exponential Smoothing) --------------

fc_winters <- function(y, m = 4, alpha = 0.2, beta = 0.1, gamma = 0.2,
                       init_level = NULL, init_slope = NULL,
                       type = "multiplicative", h = 4) {
  n <- length(y)
  m <- as.integer(m)
  if (m < 2 || m > floor(n / 2)) stop("Season length m must be between 2 and floor(n/2).")
  if (alpha <= 0 || alpha >= 1 || beta <= 0 || beta >= 1 || gamma <= 0 || gamma >= 1) {
    stop("Alpha, beta, and gamma must be strictly between 0 and 1.")
  }
  
  reg <- fit_init_regression(y)
  if (is.null(init_level) || is.na(init_level)) init_level <- reg$level
  if (is.null(init_slope) || is.na(init_slope)) init_slope <- reg$slope
  
  # Initial seasonal factors using initial trend line
  t_idx <- seq_len(n)
  base_trend <- init_level + init_slope * t_idx
  seasons <- ((t_idx - 1) %% m) + 1
  
  if (type == "multiplicative") {
    if (any(base_trend <= 0)) base_trend <- rep(mean(y), n)
    raw_c <- y / base_trend
    init_c <- vapply(seq_len(m), function(s) mean(raw_c[seasons == s]), numeric(1))
    init_c <- init_c * (m / sum(init_c))
  } else {
    raw_c <- y - base_trend
    init_c <- vapply(seq_len(m), function(s) mean(raw_c[seasons == s]), numeric(1))
    init_c <- init_c - mean(init_c)
  }
  
  c_vec <- numeric(m + n)
  c_vec[seq_len(m)] <- init_c
  S <- numeric(n)
  G <- numeric(n)
  fitted <- numeric(n)
  
  prev_S <- init_level
  prev_G <- init_slope
  
  for (t in seq_len(n)) {
    c_prev <- c_vec[t]
    if (type == "multiplicative") {
      fitted[t] <- (prev_S + prev_G) * c_prev
      c_safe <- if (abs(c_prev) < 1e-8) 1e-8 else c_prev
      S[t] <- alpha * (y[t] / c_safe) + (1 - alpha) * (prev_S + prev_G)
      G[t] <- beta * (S[t] - prev_S) + (1 - beta) * prev_G
      s_safe <- if (abs(S[t]) < 1e-8) 1e-8 else S[t]
      c_vec[m + t] <- gamma * (y[t] / s_safe) + (1 - gamma) * c_prev
    } else {
      fitted[t] <- prev_S + prev_G + c_prev
      S[t] <- alpha * (y[t] - c_prev) + (1 - alpha) * (prev_S + prev_G)
      G[t] <- beta * (S[t] - prev_S) + (1 - beta) * prev_G
      c_vec[m + t] <- gamma * (y[t] - S[t]) + (1 - gamma) * c_prev
    }
    prev_S <- S[t]
    prev_G <- G[t]
  }
  
  future <- numeric(h)
  for (tau in seq_len(h)) {
    c_fut <- c_vec[n + ((tau - 1) %% m) + 1]
    if (type == "multiplicative") {
      future[tau] <- (S[n] + tau * G[n]) * c_fut
    } else {
      future[tau] <- S[n] + tau * G[n] + c_fut
    }
  }
  
  final_factors <- numeric(m)
  for (s in seq_len(m)) {
    idx_s <- which(seasons == s)
    final_factors[s] <- c_vec[m + max(idx_s)]
  }
  
  err <- calc_errors(y, fitted)
  list(
    method = sprintf("Winters' Method (%s, m = %d, a=%.3f, b=%.3f, g=%.3f)",
                     tools::toTitleCase(type), m, alpha, beta, gamma),
    actual = y,
    fitted = fitted,
    future = future,
    level = S,
    slope = G,
    init_factors = init_c,
    final_factors = final_factors,
    errors = err,
    params = list(m = m, alpha = alpha, beta = beta, gamma = gamma,
                  init_level = init_level, init_slope = init_slope, type = type)
  )
}

search_winters <- function(y, m = 4, init_level = NULL, init_slope = NULL,
                           type = "multiplicative", criterion = "MAD") {
  reg <- fit_init_regression(y)
  if (is.null(init_level) || is.na(init_level)) init_level <- reg$level
  if (is.null(init_slope) || is.na(init_slope)) init_slope <- reg$slope
  
  grid_vals <- c(0.1, 0.3, 0.5, 0.7, 0.9)
  best_score <- Inf
  best_par <- c(0.2, 0.1, 0.2)
  
  for (a in grid_vals) {
    for (b in grid_vals) {
      for (g in grid_vals) {
        res <- tryCatch(
          fc_winters(y, m = m, alpha = a, beta = b, gamma = g,
                     init_level = init_level, init_slope = init_slope,
                     type = type, h = 1),
          error = function(e) NULL
        )
        if (!is.null(res)) {
          sc <- get_metric_value(res$errors, criterion)
          if (sc < best_score) {
            best_score <- sc
            best_par <- c(a, b, g)
          }
        }
      }
    }
  }
  
  obj <- function(par) {
    res <- tryCatch(
      fc_winters(y, m = m, alpha = par[1], beta = par[2], gamma = par[3],
                 init_level = init_level, init_slope = init_slope,
                 type = type, h = 1),
      error = function(e) NULL
    )
    if (is.null(res)) return(1e12)
    sc <- get_metric_value(res$errors, criterion)
    if (!is.finite(sc)) 1e12 else sc
  }
  
  opt <- tryCatch(
    stats::optim(best_par, obj, method = "L-BFGS-B",
                 lower = c(0.01, 0.01, 0.01), upper = c(0.99, 0.99, 0.99)),
    error = function(e) list(par = best_par, value = best_score)
  )
  final_par <- if (opt$value < best_score) opt$par else best_par
  list(
    best_alpha = round(final_par[1], 4),
    best_beta = round(final_par[2], 4),
    best_gamma = round(final_par[3], 4)
  )
}

# --- 9. Box-Jenkins: AR, MA, ARMA, ARIMA --------------------------------------

fc_boxjenkins <- function(y, p = 1, d = 0, q = 0, h = 4) {
  n <- length(y)
  p <- as.integer(p); d <- as.integer(d); q <- as.integer(q)
  if (p < 0 || d < 0 || q < 0) stop("p, d, q must be non-negative integers.")
  if (p + d + q >= n - 2) stop("Model order is too large for the series length.")
  
  fit <- tryCatch(
    stats::arima(y, order = c(p, d, q), method = "CSS-ML"),
    error = function(e) {
      stats::arima(y, order = c(p, d, q), method = "CSS")
    }
  )
  
  resid <- as.numeric(stats::residuals(fit))
  fitted <- y - resid
  if (d > 0 && d < n) {
    fitted[seq_len(d)] <- NA_real_
  }
  
  pr <- stats::predict(fit, n.ahead = h)
  future <- as.numeric(pr$pred)
  se_fut <- as.numeric(pr$se)
  
  # Parameter estimates table
  cf <- fit$coef
  if (length(cf) > 0) {
    vc <- fit$var.coef
    se <- if (!is.null(vc) && nrow(vc) == length(cf)) {
      sqrt(pmax(0, diag(vc)))
    } else {
      rep(NA_real_, length(cf))
    }
    z_val <- ifelse(!is.na(se) & se > 0, cf / se, NA_real_)
    param_tbl <- data.frame(
      Parameter = names(cf),
      Estimate = round(as.numeric(cf), 4),
      Std_Error = round(se, 4),
      Z_Value = round(z_val, 3),
      stringsAsFactors = FALSE
    )
  } else {
    param_tbl <- data.frame(
      Parameter = "None", Estimate = NA_real_, Std_Error = NA_real_, Z_Value = NA_real_
    )
  }
  
  model_label <- if (d == 0 && q == 0) {
    sprintf("AR(%d)", p)
  } else if (d == 0 && p == 0) {
    sprintf("MA(%d)", q)
  } else if (d == 0) {
    sprintf("ARMA(%d, %d)", p, q)
  } else {
    sprintf("ARIMA(%d, %d, %d)", p, d, q)
  }
  
  err <- calc_errors(y, fitted)
  list(
    method = model_label,
    fit = fit,
    actual = y,
    fitted = fitted,
    residuals = resid,
    future = future,
    future_lower = future - 1.96 * se_fut,
    future_upper = future + 1.96 * se_fut,
    param_table = param_tbl,
    aic = if (!is.null(fit$aic)) fit$aic else NA_real_,
    sigma2 = fit$sigma2,
    errors = err,
    params = list(p = p, d = d, q = q)
  )
}

search_boxjenkins <- function(y, model_type = "ARIMA", criterion = "AIC",
                              max_p = 3, max_d = 2, max_q = 3) {
  if (model_type == "AR") {
    grid <- expand.grid(p = 1:max_p, d = 0, q = 0)
  } else if (model_type == "MA") {
    grid <- expand.grid(p = 0, d = 0, q = 1:max_q)
  } else if (model_type == "ARMA") {
    grid <- expand.grid(p = 1:max_p, d = 0, q = 1:max_q)
  } else {
    grid <- expand.grid(p = 0:max_p, d = 0:max_d, q = 0:max_q)
    grid <- grid[(grid$p + grid$d + grid$q) > 0, , drop = FALSE]
  }
  
  rows <- lapply(seq_len(nrow(grid)), function(i) {
    p <- grid$p[i]; d <- grid$d[i]; q <- grid$q[i]
    res <- tryCatch(fc_boxjenkins(y, p = p, d = d, q = q, h = 1), error = function(e) NULL)
    if (is.null(res)) return(NULL)
    data.frame(
      p = p, d = d, q = q,
      AIC = res$aic,
      MAD = res$errors$MAD,
      MSE = res$errors$MSE,
      MAPE = res$errors$MAPE
    )
  })
  tbl <- do.call(rbind, Filter(Negate(is.null), rows))
  if (is.null(tbl) || nrow(tbl) == 0) stop("No valid Box-Jenkins model converged for this series.")
  
  scores <- tbl[[criterion]]
  scores[is.na(scores) | !is.finite(scores)] <- Inf
  best_idx <- which.min(scores)
  list(
    best_p = tbl$p[best_idx],
    best_d = tbl$d[best_idx],
    best_q = tbl$q[best_idx],
    table = tbl[order(scores), , drop = FALSE]
  )
}