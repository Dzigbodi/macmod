# ==============================================================================
# MACMOD | GENERAL UTILITY FUNCTIONS
# ==============================================================================
# Environment configuration, raw data import, numerical operations and filters.
# Dependencies: dplyr, tidyr, stringr.

# ==============================================================================
# 1. CONFIGURATION AND DATA IMPORT
# ==============================================================================

#' Read and convert an environment variable
#'
#' @param env_var Environment variable name.
#' @param sep Optional splitting pattern.
#' @param type_fun Conversion function.
#' @param format Date format; defaults to day/month/year.
#' @return Converted scalar or vector.
#' @examples
#' read_env_var("PATH")
read_env_var <- function(env_var, sep = NULL, type_fun = as.character,
                         format = NULL) {
  var <- Sys.getenv(env_var)
  
  if (!is.null(sep)) {
    var <- stringr::str_trim(stringr::str_split(var, sep)[[1L]])
  }
  
  if (identical(type_fun, as.Date)) {
    if (is.null(format)) format <- "%d/%m/%Y"
    return(type_fun(var, format = format))
  }
  
  type_fun(var)
}

#' Import annual macroeconomic indicators
#'
#' @details Skips the first metadata row and reshapes only four-digit year columns.
#'
#' @param file Path to a semicolon-delimited source file.
#' @return Long-format data frame with decoded indicator identifiers.
#' @examples
#' \dontrun{read_data("./input/raw/exportIndicateurs.csv")}
read_data <- function(file) {
  data <- utils::read.delim(
    file, sep = ";", header = TRUE, skip = 1,
    na.strings = c("-", ""), dec = ",",
    colClasses = "character", check.names = FALSE
  )
  
  data |>
    dplyr::filter(
      !is.na(CODE), trimws(CODE) != "", CODE != "CODE",
      !is.na(LIBELLE), trimws(LIBELLE) != ""
    ) |>
    tidyr::pivot_longer(
      cols = tidyselect::matches("^X?[0-9]{4}$"),
      names_to = "year", values_to = "value"
    ) |>
    dplyr::mutate(
      year = as.numeric(sub("^X", "", year)),
      value = as.numeric(sub(",", ".", trimws(value), fixed = TRUE)),
      country_code = stringr::str_sub(CODE, 1, 3),
      domain       = stringr::str_sub(CODE, 4, 5),
      indicator    = stringr::str_sub(CODE, 6, 9),
      measure      = stringr::str_sub(CODE, 10, 13),
      indicator_id = stringr::str_sub(CODE, 4)
    )
}

# ==============================================================================
# 2. RATIOS, GROWTH AND SUMMARY STATISTICS
# ==============================================================================

#' Compute a finite ratio
#'
#' @details The aliases ratio() and share_rate() are retained for compatibility.
#'
#' @param x Numeric numerator.
#' @param y Numeric denominator.
#' @return Numeric ratios; invalid inputs or results become NA.
#' @examples
#' finite_ratio(c(20, 30), 100)
finite_ratio <- function(x, y) {
  z <- x / y
  replace(z, !is.finite(x) | !is.finite(y) | !is.finite(z), NA_real_)
}

# Backward-compatible names used by existing MACMOD scripts.
ratio <- finite_ratio
share_rate <- finite_ratio

#' Compute a strictly positive ratio
#'
#' @param x Numeric numerator.
#' @param y Numeric denominator.
#' @return Numeric ratios; nonpositive or invalid inputs become NA.
#' @examples
#' positive_ratio(c(-1, 2), 4)
positive_ratio <- function(x, y) {
  z <- finite_ratio(x, y)
  replace(z, !is.finite(x) | !is.finite(y) | x <= 0 | y <= 0, NA_real_)
}

#' Compute period-over-period growth
#'
#' @details Group and sort panel data before calling this function.
#'
#' @param x Chronologically ordered numeric vector.
#' @return Decimal growth rates, with NA for the first observation.
#' @examples
#' growth_rate(c(100, 110, 121))
growth_rate <- function(x) {
  finite_ratio(x, dplyr::lag(x)) - 1
}

#' Summarize finite observations
#'
#' @details The alias stat() is retained for compatibility.
#'
#' @param x Numeric vector.
#' @param fun Summary function.
#' @return Result of fun, or NA_real_ if no finite observations exist.
#' @examples
#' finite_stat(c(1, NA, 3), mean)
finite_stat <- function(x, fun) {
  x <- x[is.finite(x)]
  if (length(x)) fun(x) else NA_real_
}

stat <- finite_stat

#' Compute a finite weighted mean
#'
#' @param x Numeric observations.
#' @param w Numeric weights of the same length as x.
#' @return Weighted mean using finite observations and positive weights, or NA.
#' @examples
#' weighted_rate(c(1, 3), c(1, 2))
weighted_rate <- function(x, w) {
  stopifnot(length(x) == length(w))
  ok <- is.finite(x) & is.finite(w) & w > 0
  if (any(ok)) stats::weighted.mean(x[ok], w[ok]) else NA_real_
}

# ==============================================================================
# 3. TIME-SERIES TRANSFORMATIONS
# ==============================================================================

#' Construct shifted columns
#'
#' @param x Input vector.
#' @param l Number of shifts.
#' @param name Column name prefix.
#' @param default Padding value.
#' @param shift_fun Lag or lead function.
#' @return Data frame of shifted columns.
#' @keywords internal
#' @noRd
.shift_matrix <- function(x, l, name, default, shift_fun) {
  stopifnot(length(l) == 1L, is.finite(l), l >= 1, l == floor(l))
  out <- lapply(seq_len(l), function(k) shift_fun(x, n = k, default = default))
  names(out) <- paste0(name, seq_len(l))
  as.data.frame(out)
}

#' Construct lagged columns
#'
#' @param x Input vector.
#' @param l Number of lags.
#' @param name Column name prefix.
#' @param default Padding value; defaults to NA.
#' @return Data frame ordered from lag 1 to lag l.
#' @examples
#' matrix.lag(1:10, l = 3)
matrix.lag <- function(x, l = 1, name = "x", default = NA) {
  .shift_matrix(x, l, name, default, dplyr::lag)
}

#' Construct leading columns
#'
#' @param x Input vector.
#' @param l Number of leads.
#' @param name Column name prefix.
#' @param default Padding value; defaults to NA.
#' @return Data frame ordered from lead 1 to lead l.
#' @examples
#' matrix.lead(1:10, l = 3)
matrix.lead <- function(x, l = 1, name = "x", default = NA) {
  .shift_matrix(x, l, name, default, dplyr::lead)
}

# ==============================================================================
# 4. SMOOTHING FILTERS
# ==============================================================================

#' Apply a symmetric triangular smoother
#'
#' @details Available weights are renormalized. Uses future observations; suitable for retrospective smoothing only. When m = k, total interior weight is k^2.
#'
#' @param x Numeric time series.
#' @param m Weight adjustment parameter; defaults to k.
#' @param k Integer smoothing order of at least two.
#' @return Numeric vector of smoothed values.
#' @examples
#' smooth_k_by_k(1:10, k = 4)
smooth_k_by_k <- function(x, m = k, k) {
  stopifnot(length(k) == 1L, is.finite(k), k >= 2, k == floor(k),
            length(m) == 1L, is.finite(m), m > 1)
  if (!length(x)) return(numeric())
  
  dx <- (k - 1) / (m - 1) - 1
  side <- k - seq_len(k - 1L) + dx
  w <- c(side, k + dx, side)
  
  # Lag and lead matrices both order columns by increasing distance.
  z <- as.matrix(cbind(
    matrix.lag(x, k - 1L, "l"), x,
    matrix.lead(x, k - 1L, "p")
  ))
  ok <- is.finite(z)
  z[!ok] <- 0
  
  finite_ratio(as.vector(z %*% w), as.vector(ok %*% w))
}

#' Compute a trailing moving average
#'
#' @details The first window - 1 observations are NA. Recursive mode preserves the original missing-endpoint filling behaviour.
#'
#' @param x Numeric time series.
#' @param window Positive integer window length.
#' @param recursive Whether to fill missing endpoints recursively.
#' @return Numeric vector of trailing averages.
#' @examples
#' moving_average(1:10, window = 3)
moving_average <- function(x, window = 10, recursive = TRUE) {
  stopifnot(length(window) == 1L, is.finite(window),
            window >= 1, window == floor(window))
  n <- length(x)
  y <- rep(NA_real_, n)
  if (n < window) return(y)
  
  for (end in seq.int(window, n)) {
    start <- end - window + 1L
    y[end] <- finite_stat(x[start:end], mean)
    if (recursive && !is.finite(x[end])) x[end] <- y[end]
  }
  y
}


#' Reconstruct Missing Values Using Adaptive Triangular Smoothing
#'
#' @description
#' Reconstructs missing observations in a numeric time series using
#' an iterative symmetric triangular smoothing procedure. The smoothing
#' order is dynamically determined by the remaining number of missing
#' observations at each iteration.
#'
#' Original non-missing observations are preserved throughout the
#' reconstruction process. Iterations continue until all missing
#' observations are reconstructed or no further improvement is possible.
#'
#' @param x A numeric vector containing potentially missing observations,
#'   ordered chronologically.
#' @param min_order Integer specifying the minimum smoothing order.
#'   Defaults to 2.
#'
#' @return A numeric vector of the same length as `x`, with missing
#'   observations replaced by smoothed estimates where possible.
#'
#' @details
#' At each iteration, the smoothing order is defined as:
#' \deqn{k = \max(k_{min}, N_{missing})}
#'
#' The effective triangular smoothing window contains \eqn{2k-1}
#' observations. Missing values are reconstructed using `smooth_k_by_k()`.
#'
#' If all observations are missing or no additional missing values can
#' be reconstructed, the procedure terminates.
#'
#' @seealso [smooth_k_by_k()]
#'
#' @examples
#' x <- c(NA, 0.25, 0.30, NA, 0.35, 0.40, NA)
#' adaptive_triangular_smoothing(x)
#'
#' @export
adaptive_triangular_smoothing <- function(
    x,
    min_order = 2L
) {
  
  # Validate input parameters.
  stopifnot(
    is.numeric(x),
    length(min_order) == 1L,
    is.finite(min_order),
    min_order >= 2L,
    min_order == as.integer(min_order)
  )
  
  # Count initial missing observations.
  n_missing <- sum(is.na(x))
  
  while (n_missing > 0L && any(is.finite(x))) {
    
    # Determine the adaptive smoothing order.
    k <- max(min_order, n_missing)
    
    # Apply symmetric triangular smoothing.
    x_sm <- smooth_k_by_k(
      x,
      m = k,
      k = k
    )
    
    # Preserve available observations and reconstruct
    # missing observations using smoothed estimates.
    x <- dplyr::coalesce(x, x_sm)
    
    # Count remaining missing observations.
    n_remaining <- sum(is.na(x))
    
    # Stop if no further reconstruction is possible.
    if (n_remaining >= n_missing) {
      break
    }
    
    # Update the number of missing observations.
    n_missing <- n_remaining
    
  }
  
  return(x)
  
}

#' #' Construct Capital Stock Using the Perpetual Inventory Method
#' #'
#' #' @description
#' #' Constructs a capital stock series using gross investment,
#' #' time-varying depreciation rates and an initial capital stock.
#' #' Returns the opening capital stock, depreciation, net investment,
#' #' closing capital stock and capital stock growth.
#' #'
#' #' @param investment Numeric vector of annual real gross investment.
#' #' @param depreciation Numeric vector of annual depreciation rates,
#' #'   or a scalar constant depreciation rate.
#' #' @param initial_stock Numeric scalar representing the closing
#' #'   capital stock in the first reference year.
#' #'
#' #' @return A tibble containing the components of capital accumulation.
#' #'
#' #' @details
#' #' Capital accumulation follows:
#' #' \deqn{K_t = (1-\delta_t)K_{t-1}+I_t}
#' #'
#' #' The initial capital stock represents the closing stock in the
#' #' first year. Consequently, first-year investment is not added
#' #' again to the initial stock.
#' #'
#' #' Missing or inadmissible inputs interrupt capital accumulation
#' #' rather than implicitly assuming zero investment or depreciation.
#' #'
#' #' @export
#' perpetual_inventory <- function(
#'     investment,
#'     depreciation,
#'     initial_stock
#' ) {
#'   
#'   n <- length(investment)
#'   
#'   stopifnot(
#'     is.numeric(investment),
#'     is.numeric(depreciation),
#'     n > 0L,
#'     length(depreciation) %in% c(1L, n),
#'     length(initial_stock) == 1L
#'   )
#'   
#'   depreciation <- rep_len(depreciation, n)
#'   
#'   # Initialize capital accumulation components.
#'   capital_stock     <- rep(NA_real_, n)
#'   opening_stock     <- rep(NA_real_, n)
#'   depreciation_loss <- rep(NA_real_, n)
#'   net_investment    <- rep(NA_real_, n)
#'   capital_growth    <- rep(NA_real_, n)
#'   pim_gap           <- rep(NA_real_, n)
#'   
#'   # Initialize the closing capital stock.
#'   if (is.finite(initial_stock) && initial_stock >= 0) {
#'     
#'     capital_stock[1L] <- initial_stock
#'     
#'   }
#'   
#'   # Recursively construct capital stocks.
#'   if (n > 1L) {
#'     
#'     for (t in seq.int(2L, n)) {
#'       
#'       opening_stock[t] <- capital_stock[t - 1L]
#'       
#'       valid_input <-
#'         is.finite(opening_stock[t]) &&
#'         opening_stock[t] >= 0 &&
#'         is.finite(investment[t]) &&
#'         investment[t] >= 0 &&
#'         is.finite(depreciation[t]) &&
#'         depreciation[t] >= 0 &&
#'         depreciation[t] <= 1
#'       
#'       if (!valid_input) {
#'         next
#'       }
#'       
#'       # Consumption of fixed capital.
#'       depreciation_loss[t] <-
#'         depreciation[t] * opening_stock[t]
#'       
#'       # Net capital accumulation.
#'       net_investment[t] <-
#'         investment[t] - depreciation_loss[t]
#'       
#'       # Closing capital stock.
#'       capital_stock[t] <-
#'         opening_stock[t] + net_investment[t]
#'       
#'       # Capital stock growth.
#'       capital_growth[t] <- share_rate(
#'         net_investment[t],
#'         opening_stock[t]
#'       )
#'       
#'       # Capital accumulation accounting discrepancy.
#'       pim_gap[t] <- capital_stock[t] -
#'         (
#'           opening_stock[t] -
#'             depreciation_loss[t] +
#'             investment[t]
#'         )
#'       
#'     }
#'     
#'   }
#'   
#'   tibble::tibble(
#'     opening_stock = opening_stock,
#'     investment = investment,
#'     depreciation_rate = depreciation,
#'     depreciation_loss = depreciation_loss,
#'     net_investment = net_investment,
#'     capital_stock = capital_stock,
#'     capital_growth = capital_growth,
#'     pim_gap = pim_gap
#'   )
#'   
#' }


#' Accumulate annual real capital stocks and their components.
#' @param investment Annual real gross investment vector.
#' @param depreciation Annual depreciation rate vector.
#' @param initial_stock Closing capital stock in the benchmark year.
#' @return Tibble of opening/closing stocks, depreciation and net investment.
#' @details The benchmark row has no calculated flows. Invalid inputs stop
#'   recursion; no subsequent benchmark is used to restart the series.
perpetual_inventory <- function(investment, depreciation, initial_stock) {
  n <- length(investment)
  stopifnot(
    n > 0L,
    length(depreciation) == n,
    length(initial_stock) == 1L,
    is.finite(initial_stock),
    initial_stock >= 0
  )
  stock <- opening <- loss <- net <- growth <- gap <- rep(NA_real_, n)
  stock[1L] <- initial_stock
  if (n > 1L)
    for (t in seq.int(2L, n)) {
      opening[t] <- stock[t - 1L]
      if (!is.finite(opening[t]) || !is.finite(investment[t]) ||
          investment[t] < 0 || !is.finite(depreciation[t]) ||
          depreciation[t] < 0 || depreciation[t] > 1)
        next
      loss[t] <- depreciation[t] * opening[t]
      net[t] <- investment[t] - loss[t]
      stock[t] <- opening[t] + net[t]
      growth[t] <- share_rate(net[t], opening[t])
      gap[t] <- stock[t] - (opening[t] - loss[t] + investment[t])
    }
  tibble(
    opening_stock = opening,
    investment = investment,
    depreciation_rate = depreciation,
    depreciation_loss = loss,
    net_investment = net,
    capital_stock = stock,
    capital_growth = growth,
    pim_gap = gap
  )
}


# Apply the same accumulation engine to both levels of the hierarchy.
accumulate_capital <- function(data, keys) {
  data |>
    group_by(across(all_of(keys))) |>
    group_modify(\(data, key) {
      data <- arrange(data, year)
      stopifnot(all(diff(data$year) == 1L),
                first(data$year) == first(data$initial_year))
      # Missing industry anchors remain missing for the diagnostic export.
      anchor <- first(data$capital_anchor)
      if (!is.finite(anchor) || anchor < 0) {
        return(mutate(data, opening_stock = NA_real_,
                      depreciation_rate = delta, depreciation_loss = NA_real_,
                      net_investment = NA_real_, capital_stock = NA_real_,
                      capital_growth = NA_real_, pim_gap = NA_real_))
      }
      pim <- perpetual_inventory(data$investment, data$delta, anchor)
      bind_cols(data, select(pim, -investment))
    }) |>
    ungroup()
}