# ==============================================================================
# ACCOUNTING CONSISTENCY VALIDATION
# ==============================================================================

#' Check Accounting Consistency
#'
#' @description
#' Compares reported macroeconomic aggregates with values reconstructed
#' from accounting identities. Calculates absolute and relative
#' discrepancies and assigns a validation status.
#'
#' @param data Data frame containing country-year observations.
#' @param observed Expression defining the reported value.
#' @param expected Expression defining the calculated value.
#' @param identity Character string identifying the accounting identity.
#' @param account Character string identifying the macroeconomic account.
#' @param tol Maximum acceptable relative discrepancy.
#' @param abs_tol Maximum acceptable absolute discrepancy.
#'
#' @return A tibble containing reported values, calculated values,
#'   discrepancies, and validation status.

check_identity <- function(
    data,
    observed,
    expected,
    identity,
    account,
    tol = 0.001,
    abs_tol = 1e-8
) {
  
  data |>
    transmute(
      country,
      year,
      account  = .env$account,
      identity = .env$identity,
      observed = {{ observed }},
      expected = {{ expected }}
    ) |>
    mutate(
      
      # Calculate the accounting discrepancy.
      discrepancy = observed - expected,
      
      # Establish a symmetric normalization factor.
      scale = pmax(abs(observed), abs(expected)),
      
      # Calculate the relative discrepancy.
      relative_gap = case_when(
        !is.finite(observed) | !is.finite(expected) ~ NA_real_,
        scale == 0 ~ 0,
        TRUE ~ discrepancy / scale
      ),
      
      # Express the discrepancy as a percentage.
      percentage_gap = 100 * relative_gap,
      
      # Assess accounting consistency.
      status = case_when(
        is.na(observed) | is.na(expected) ~ "MISSING",
        !is.finite(observed) |
          !is.finite(expected)           ~ "INVALID",
        abs(discrepancy) <= abs_tol      ~ "OK",
        abs(relative_gap) <= tol         ~ "OK",
        TRUE                            ~ "INCONSISTENT"
      )
    ) |>
    select(-scale)
}


#' Correct Accounting Sign Inconsistencies
#'
#' @description
#' Corrects potential sign inconsistencies by comparing a reported
#' accounting aggregate with its reconstructed value. The sign is
#' reversed only when the original value is inconsistent and the
#' reversed value satisfies the accounting identity.
#'
#' @param observed Numeric vector of reported values.
#' @param expected Numeric vector of reconstructed values.
#' @param tol Maximum acceptable relative discrepancy.
#' @param abs_tol Maximum acceptable absolute discrepancy.
#'
#' @return Numeric vector of sign-adjusted values.

correct_sign <- function(
    observed,
    expected,
    tol = 0.001,
    abs_tol = 1e-8
) {
  
  # Establish a symmetric normalization factor.
  scale <- pmax(abs(observed), abs(expected))
  
  # Establish the acceptable accounting discrepancy.
  threshold <- pmax(abs_tol, tol * scale)
  
  # Calculate discrepancies under both sign conventions.
  original_gap <- abs(observed - expected)
  reversed_gap <- abs(observed + expected)
  
  # Identify observations requiring sign correction.
  sign_problem <- is.finite(observed) &
    is.finite(expected) &
    original_gap > threshold &
    reversed_gap <= threshold
  
  # Reverse the sign only when supported by the accounting identity.
  if_else(
    sign_problem,
    -observed,
    observed,
    missing = observed
  )
}


#' Correct Accounting Inconsistencies
#'
#' @description
#' Replaces observed values with expected values whenever the
#' accounting discrepancy exceeds the specified tolerance.
#' Preserves observed values when expected values are missing
#' or non-finite.
#'
#' @param observed Numeric vector of reported values.
#' @param expected Numeric vector of reconstructed values.
#' @param tol Relative tolerance. Defaults to zero.
#' @param abs_tol Absolute tolerance for numerical precision.
#'
#' @return Numeric vector of corrected accounting values.

correct_accounting <- function(
    observed,
    expected,
    tol = 0,
    abs_tol = 1e-8
) {
  
  # Calculate the accounting discrepancy.
  gap <- abs(observed - expected)
  
  # Determine the acceptable discrepancy.
  scale <- pmax(abs(observed), abs(expected))
  threshold <- pmax(abs_tol, tol * scale)
  
  # Identify inconsistent observations.
  inconsistent <- is.finite(observed) &
    is.finite(expected) &
    gap > threshold
  
  # Replace inconsistent observations with expected values.
  if_else(
    inconsistent,
    expected,
    observed,
    missing = observed
  )
}
