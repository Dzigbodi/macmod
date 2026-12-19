# ==============================================================================
# MACMOD | 08a. IMF CAPITAL STOCK AND DEPRECIATION CALIBRATION
# ==============================================================================
#
# Objective:
#   Construct country- and ownership-specific depreciation parameters
#   using the IMF Investment and Capital Stock Dataset for subsequent
#   sectoral capital stock estimation within the MACMOD framework.
#
# Description:
#   The script recovers annual implied depreciation rates from observed
#   investment flows and capital stocks under an end-of-year perpetual
#   inventory method (PIM) convention.
#
#   Economically inadmissible depreciation observations are excluded
#   from the calibration while preserving the original implied rates
#   for diagnostic purposes.
#
# Methodology:
#   1. Import, standardize and validate IMF investment and capital
#      stock data.
#
#   2. Recover annual implied depreciation rates using:
#
#        delta[t] = (K[t-1] + I[t] - K[t]) / K[t-1]
#
#   3. Screen annual depreciation rates against configurable
#      admissibility bounds.
#
#   4. Estimate constant depreciation parameters using the median
#      of admissible annual rates over the calibration period.
#      Arithmetic and capital-weighted means are retained as
#      alternative calibration statistics.
#
#   5. Estimate time-varying structural depreciation using a
#      symmetric k-by-k triangular smoothing filter, where:
#
#        k = extended_year - calibration_end + 1L
#
#      The effective smoothing window contains 2*k - 1 observations.
#      Missing observations are excluded and available weights
#      are renormalized.
#
#   6. Reconstruct missing historical depreciation observations
#      using the smoothed structural estimates, while preserving
#      admissible annual implied rates.
#
#   7. Extend depreciation rates beyond historical IMF coverage
#      using a mean-reverting process:
#
#        delta[T+h] = delta_longrun +
#                     rho^h * (delta[T] - delta_longrun)
#
#   8. Consolidate historical and extrapolated depreciation series.
#
#   9. Evaluate alternative depreciation specifications through
#      graphical analysis, coverage diagnostics, admissibility
#      checks and convergence validation.
#
#  10. Export calibrated parameters, annual specifications, IMF
#      benchmarks and validation reports for downstream use.
#
# Depreciation specifications:
#   S0 - Constant depreciation:
#        Median admissible depreciation over the calibration period.
#
#   S1 - Adjusted annual depreciation:
#        Admissible annual rates supplemented by smoothed estimates.
#
#   S2 - Smoothed structural depreciation:
#        Time-varying depreciation obtained from triangular smoothing
#        and mean-reversion extrapolation.
#
# Ownership categories:
#   g   - Public capital
#   p   - Private capital
#   ppp - Public-private partnership capital
#
# Main objects:
#   imf                     - Standardized IMF capital stock data
#   annual                  - Annual implied depreciation rates
#   depreciation_parameters - Constant depreciation calibration
#   annual_historical       - Historical depreciation estimates
#   depreciation_reference  - Extrapolation reference parameters
#   depreciation_forecast   - Extended depreciation estimates
#   annual_ext              - Consolidated depreciation database
#   depreciation_validation - Coverage and admissibility diagnostics
#   depreciation_convergence - Mean-reversion diagnostics
#   plt_depreciation        - Comparative depreciation visualization
#
# Methodological considerations:
#   - Implied depreciation may capture other changes in capital stocks
#     in addition to physical capital deterioration.
#   - Symmetric smoothing uses past and future historical observations
#     and is intended for retrospective structural calibration.
#   - Changing the extension horizon changes the historical smoothing
#     order and may revise historical depreciation estimates.
#   - PPP capital is retained separately from public and private capital.
#   - Final coverage and convergence diagnostics focus on public and
#     private capital.
#
# Downstream application:
#   08b_sectoral_capital_stock.R
#
# ==============================================================================


# ==============================================================================
# 0. ENVIRONMENT AND CONFIGURATION
# ==============================================================================

rm(list = ls())

source("./script/00_dependencies.R")
source("./utilities/general_helper.R")
source("./input/metadata/country_metadata.R")
source("./input/metadata/imf_metadata.R")

readRenviron("./setting/general.Renviron")
readRenviron("./setting/imf.Renviron")


# ------------------------------------------------------------------------------
# 0.1. File locations
# ------------------------------------------------------------------------------

raw_path        <- read_env_var("raw_path")
processed_path  <- read_env_var("processed_path")
validation_path <- read_env_var("validation_path")

for (path in c(processed_path, validation_path)) {
  dir.create(
    path,
    recursive = TRUE,
    showWarnings = FALSE
  )
}


# ------------------------------------------------------------------------------
# 0.2. Calibration parameters
# ------------------------------------------------------------------------------

calibration_start <- read_env_var(
  "calibration_start", type_fun = as.integer
)

calibration_end <- read_env_var(
  "calibration_end", type_fun = as.integer
)

min_calibration_obs <- read_env_var(
  "min_calibration_obs", type_fun = as.integer
)

delta_min <- read_env_var(
  "delta_min", type_fun = as.numeric
)

delta_max <- read_env_var(
  "delta_max", type_fun = as.numeric
)

extended_year <- read_env_var(
  "extended_year", type_fun = as.integer
)

validation_start <- read_env_var(
  "validation_start", type_fun = as.integer
)
# ------------------------------------------------------------------------------
# 0.3. Smoothing and extrapolation parameters
# ------------------------------------------------------------------------------

smoothing_order <- extended_year - calibration_end + 1L
depreciation_persistence = read_env_var("depreciation_persistence", type_fun = as.numeric)

stopifnot(
  calibration_start <= calibration_end,
  extended_year > calibration_end,
  validation_start <= extended_year,
  min_calibration_obs >= 1L,
  delta_min >= 0,
  delta_max > delta_min,
  delta_max <= 1,
  smoothing_order >= 2L,
  between(depreciation_persistence, 0, 1)
)


# ==============================================================================
# 1. IMPORT AND VALIDATE IMF CAPITAL STOCK DATA
# ==============================================================================

imf_file <- file.path(
  raw_path,
  "IMFInvestmentandCapitalStockDataset2021.xlsx"
)

imf_raw <- openxlsx::read.xlsx(
  imf_file,
  sheet = "Dataset",
  na.strings = c("NA", "-", "")
)

countries <- unique(
  as.character(country_mapping$Country)
)

stopifnot(
  all(required %in% names(imf_raw)),
  length(countries) > 0L,
  !anyNA(countries)
)


# ------------------------------------------------------------------------------
# 1.1. Standardize IMF variables
# ------------------------------------------------------------------------------

imf <- imf_raw |>
  filter(isocode %in% countries) |>
  transmute(
    country = isocode,
    year    = as.integer(year),
    
    # Real investment
    ri_g   = igov_rppp,
    ri_p   = ipriv_rppp,
    ri_ppp = ippp_rppp,
    
    # Real capital stocks
    rk_g   = kgov_rppp,
    rk_p   = kpriv_rppp,
    rk_ppp = kppp_rppp,
    
    # Real GDP
    rgdp = GDP_rppp,
    
    # Nominal investment and GDP
    ni_g = igov_n,
    ni_p = ipriv_n,
    ngdp = GDP_n
  ) |>
  mutate(
    across(-c(country, year), as.numeric)
  ) |>
  arrange(country, year)


# ------------------------------------------------------------------------------
# 1.2. Validate country-year structure
# ------------------------------------------------------------------------------

stopifnot(
  nrow(imf) > 0L,
  !anyNA(imf[c("country", "year")]),
  !anyDuplicated(imf[c("country", "year")])
)

missing_countries <- setdiff(
  countries,
  imf$country
)

if (length(missing_countries)) {
  warning(
    "Missing IMF countries: ",
    paste(missing_countries, collapse = ", ")
  )
}


# ==============================================================================
# 2. ESTIMATE ANNUAL IMPLIED DEPRECIATION
# ==============================================================================

annual <- imf |>
  select(
    country,
    year,
    ri_g, ri_p, ri_ppp,
    rk_g, rk_p, rk_ppp
  ) |>
  pivot_longer(
    cols = -c(country, year),
    names_to = c(".value", "ownership"),
    names_sep = "_"
  ) |>
  group_by(country, ownership) |>
  arrange(year, .by_group = TRUE) |>
  mutate(
    
    lag_rk = lag(rk),
    
    consecutive = coalesce(
      year - lag(year) == 1L,
      FALSE
    ),
    
    valid_input =
      consecutive &
      is.finite(ri) & ri >= 0 &
      is.finite(rk) & rk >= 0 &
      is.finite(lag_rk) & lag_rk > 0,
    
    # Implied annual depreciation
    delta = if_else(
      valid_input,
      finite_ratio(
        lag_rk + ri - rk,
        lag_rk
      ),
      NA_real_
    ),
    
    # Admissibility screening
    admissible =
      is.finite(delta) &
      between(delta, delta_min, delta_max),
    
    delta_a = if_else(
      admissible,
      delta,
      NA_real_
    ),
    
    annual_status = case_when(
      !consecutive       ~ "NO_CONSECUTIVE_LAG",
      !is.finite(delta)  ~ "INVALID_OR_MISSING_INPUT",
      delta < delta_min  ~ "BELOW_MINIMUM",
      delta > delta_max  ~ "ABOVE_MAXIMUM",
      TRUE               ~ "OK"
    )
    
  ) |>
  ungroup()


# ==============================================================================
# 3. CALIBRATE CONSTANT DEPRECIATION PARAMETERS
# ==============================================================================

depreciation_parameters <- annual |>
  filter(
    between(
      year,
      calibration_start,
      calibration_end
    )
  ) |>
  summarise(
    
    n_obs = sum(is.finite(delta)),
    n_valid = sum(admissible),
    
    delta_median = finite_stat(
      delta_a, median
    ),
    
    delta_mean = finite_stat(
      delta_a, mean
    ),
    
    delta_weighted = weighted_rate(
      delta_a, lag_rk
    ),
    
    .by = c(country, ownership)
    
  ) |>
  mutate(
    
    delta_constant = if_else(
      n_valid >= min_calibration_obs,
      delta_median,
      NA_real_
    ),
    
    calibration_status = if_else(
      is.finite(delta_constant),
      "OK",
      "INSUFFICIENT_OBSERVATIONS"
    )
    
  )


# ==============================================================================
# 4. SMOOTH HISTORICAL DEPRECIATION
# ==============================================================================

annual_historical <- annual |>
  
  # Complete the historical annual time series.
  group_by(country, ownership) |>
  complete(
    year = seq.int(min(year), max(year))
  ) |>
  arrange(year, .by_group = TRUE) |>
  
  mutate(
    
    # Symmetric triangular smoothing
    delta_sm = smooth_k_by_k(
      x = delta_a,
      m = smoothing_order,
      k = smoothing_order
    ),
    
    # Retain admissible annual observations.
    delta_adj = coalesce(
      delta_a,
      delta_sm
    ),
    
    delta_source = case_when(
      is.finite(delta_a)  ~ "OBSERVED_IMPLIED",
      is.finite(delta_sm) ~ "SMOOTHED_IMPUTATION",
      TRUE                ~ "MISSING"
    )
    
  ) |>
  ungroup()


# ==============================================================================
# 5. EXTEND DEPRECIATION BEYOND IMF COVERAGE
# ==============================================================================

# ------------------------------------------------------------------------------
# 5.1. Establish extrapolation reference parameters
# ------------------------------------------------------------------------------

depreciation_reference <- annual_historical |>
  filter(
    is.finite(delta_sm)
  ) |>
  arrange(country, ownership, year) |>
  summarise(
    
    last_year = last(year),
    
    delta_last = last(delta_sm),
    
    .by = c(country, ownership)
    
  ) |>
  left_join(
    depreciation_parameters |>
      select(
        country,
        ownership,
        delta_constant
      ),
    by = c("country", "ownership"),
    relationship = "one-to-one"
  ) |>
  mutate(
    delta_longrun = coalesce(
      delta_constant,
      delta_last
    )
  )


# ------------------------------------------------------------------------------
# 5.2. Mean-reversion extrapolation
# ------------------------------------------------------------------------------

depreciation_forecast <- depreciation_reference |>
  filter(last_year < extended_year) |>
  reframe(
    
    year = seq.int(
      last_year + 1L,
      extended_year
    ),
    
    delta_last = delta_last,
    delta_longrun = delta_longrun,
    last_year = last_year,
    
    .by = c(country, ownership)
    
  ) |>
  mutate(
    
    horizon = year - last_year,
    
    delta_sm =
      delta_longrun +
      depreciation_persistence^horizon *
      (delta_last - delta_longrun),
    
    delta_adj = delta_sm,
    
    delta_source = "MEAN_REVERSION"
    
  ) |>
  select(
    country,
    ownership,
    year,
    delta_sm,
    delta_adj,
    delta_source
  )


# ==============================================================================
# 6. CONSOLIDATE HISTORICAL AND EXTENDED DEPRECIATION
# ==============================================================================

annual_ext <- annual_historical |>
  full_join(
    depreciation_forecast,
    by = c("country", "ownership", "year"),
    suffix = c("", "_forecast"),
    relationship = "one-to-one"
  ) |>
  mutate(
    
    delta_sm = coalesce(
      delta_sm,
      delta_sm_forecast
    ),
    
    delta_adj = coalesce(
      delta_adj,
      delta_adj_forecast
    ),
    
    # Provenance of the structural and adjusted annual series.
    delta_sm_source = case_when(
      is.finite(delta_sm_forecast) ~ "MEAN_REVERSION",
      is.finite(delta_sm) ~ "TRIANGULAR_SMOOTHING",
      TRUE ~ "MISSING"
    ),
    delta_source = case_when(
      is.finite(delta_a) ~ "OBSERVED_IMPLIED",
      is.finite(delta_adj_forecast) ~ "MEAN_REVERSION",
      is.finite(delta_sm) ~ "SMOOTHED_IMPUTATION",
      TRUE ~ "MISSING"
    )
    
  ) |>
  select(-ends_with("_forecast")) |>
  left_join(
    depreciation_parameters |>
      select(
        country,
        ownership,
        delta_constant
      ),
    by = c("country", "ownership"),
    relationship = "many-to-one"
  ) |>
  arrange(country, ownership, year)


# ==============================================================================
# 7. VISUALIZE ALTERNATIVE DEPRECIATION SPECIFICATIONS
# ==============================================================================

plt_depreciation <- annual_ext |>
  filter(
    ownership %in% c("g", "p"),
    year >= calibration_start
  ) |>
  select(
    country,
    year,
    ownership,
    delta_a,
    delta_sm,
    delta_adj,
    delta_constant
  ) |>
  pivot_longer(
    cols = starts_with("delta_"),
    names_to = "method",
    values_to = "depreciation"
  ) |>
  ggplot(
    aes(
      x = year,
      y = 100 * depreciation,
      colour = method
    )
  ) +
  geom_line(linewidth = 0.6) +
  geom_vline(
    xintercept = calibration_end,
    linetype = "dashed"
  ) +
  facet_grid(
    country ~ ownership,
    scales = "free_y"
  ) +
  scale_colour_manual(
    values = c(
      delta_a = "grey65",
      delta_sm = "steelblue",
      delta_adj = "darkgreen",
      delta_constant = "firebrick"
    ),
    labels = c(
      delta_a = "Admissible annual",
      delta_sm = "Smoothed structural",
      delta_adj = "Adjusted annual",
      delta_constant = "Constant"
    )
  ) +
  labs(
    title = "Alternative depreciation specifications",
    subtitle = "IMF Investment and Capital Stock Dataset",
    x = NULL,
    y = "Depreciation rate (%)",
    colour = "Method"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom"
  )

print(plt_depreciation)

# ==============================================================================
# 8. VALIDATE DEPRECIATION CALIBRATION
# ==============================================================================

depreciation_validation <- annual_ext |>
  filter(
    ownership %in% c("g", "p"),
    between(year, validation_start, extended_year)
  ) |>
  summarise(
    first_year = min(year),
    last_year  = max(year),
    
    n_years = n_distinct(year),
    
    n_expected = extended_year - validation_start + 1L,
    
    n_admissible = sum(is.finite(delta_a)),
    n_smoothed   = sum(is.finite(delta_sm)),
    n_adjusted   = sum(is.finite(delta_adj)),
    
    n_missing = sum(!is.finite(delta_sm)),
    
    n_invalid = sum(
      is.finite(delta_sm) &
        !between(delta_sm, delta_min, delta_max)
    ),
    
    min_rate  = finite_stat(delta_sm, min),
    max_rate  = finite_stat(delta_sm, max),
    mean_rate = finite_stat(delta_sm, mean),
    sd_rate   = finite_stat(delta_sm, sd),
    
    .by = c(country, ownership)
  ) |>
  mutate(
    coverage = 100 * finite_ratio(n_smoothed, n_expected),
    
    cv = 100 * finite_ratio(sd_rate, mean_rate),
    
    status = case_when(
      n_years != n_expected ~ "INCOMPLETE_PERIOD",
      n_missing > 0         ~ "MISSING_DEPRECIATION",
      n_invalid > 0         ~ "INVALID_DEPRECIATION",
      TRUE                  ~ "OK"
    )
  ) |>
  arrange(country, ownership)

print(depreciation_validation, n = Inf)

# ------------------------------------------------------------------------------
# 8.2. Validate extrapolation against the actual reference year and target
# ------------------------------------------------------------------------------

depreciation_convergence <- depreciation_reference |>
  filter(ownership %in% c("g", "p")) |>
  transmute(country, ownership, last_year,
            delta_initial = delta_last, delta_longrun) |>
  left_join(
    annual_ext |>
      filter(year == extended_year) |>
      select(country, ownership, delta_terminal = delta_sm),
    by = c("country", "ownership"),
    relationship = "one-to-one"
  ) |>
  mutate(
    horizon = extended_year - last_year,
    initial_gap = abs(delta_initial - delta_longrun),
    terminal_gap = abs(delta_terminal - delta_longrun),
    expected_terminal_gap = initial_gap * depreciation_persistence^horizon,
    expected_terminal = delta_longrun +
      depreciation_persistence^horizon * (delta_initial - delta_longrun),
    convergence_rate = if_else(
      initial_gap > 1e-8,
      100 * (1 - finite_ratio(terminal_gap, initial_gap)), NA_real_
    ),
    expected_convergence = 100 * (1 - depreciation_persistence^horizon),
    convergence_error = delta_terminal - expected_terminal,
    status = case_when(
      horizon < 0L ~ "INVALID_HORIZON",
      !is.finite(convergence_error) ~ "MISSING",
      abs(convergence_error) <= 1e-8 ~ "OK",
      TRUE ~ "INCONSISTENT_CONVERGENCE"
    )
  )

print(depreciation_convergence, n = Inf)

# ==============================================================================
# 9. PREPARE FINAL OUTPUT DATABASES
# ==============================================================================

# 9.1. Dimensionless IMF benchmarks for investment allocation and PIM anchors.
# PPP is retained separately and excluded from the two-way ownership shares.
imf <- imf |>
  mutate(
    cor_g = if_else(rgdp > 0 & rk_g >= 0, finite_ratio(rk_g, rgdp), NA_real_),
    cor_p = if_else(rgdp > 0 & rk_p >= 0, finite_ratio(rk_p, rgdp), NA_real_),
    cor_total = cor_g + cor_p,
    sh_inv_g = if_else(ri_g >= 0 & ri_p >= 0,
                       finite_ratio(ri_g, ri_g + ri_p), NA_real_),
    sh_inv_p = 1 - sh_inv_g,
    sh_inv_g_nominal = if_else(ni_g >= 0 & ni_p >= 0,
                               finite_ratio(ni_g, ni_g + ni_p), NA_real_),
    sh_inv_p_nominal = 1 - sh_inv_g_nominal
  )

# 9.2. Constant parameters in the existing Step 08b country-wide format.
depreciation_parameters_wide <- depreciation_parameters |>
  filter(ownership %in% c("g", "p")) |>
  select(country, ownership, delta_constant) |>
  pivot_wider(names_from = ownership, values_from = delta_constant,
              names_prefix = "delta_")

# 9.3. Annual specifications with explicit method-specific provenance.
# Retain all available historical years for capital stock initialization.
depreciation_calibration <- annual_ext |>
  filter(ownership %in% c("g", "p"), year <= extended_year) |>
  select(country, year, ownership, delta_constant, delta_adj, delta_sm,
         delta_source, delta_sm_source) |>
  pivot_longer(c(delta_constant, delta_adj, delta_sm),
               names_to = "method", values_to = "delta") |>
  mutate(
    specification = recode(method, delta_constant = "S0",
                           delta_adj = "S1", delta_sm = "S2"),
    source = case_when(
      !is.finite(delta) ~ "MISSING",
      specification == "S0" ~ "CALIBRATED_MEDIAN",
      specification == "S1" ~ delta_source,
      TRUE ~ delta_sm_source
    ),
    method = recode(method, delta_constant = "constant",
                    delta_adj = "adjusted_annual", delta_sm = "smoothed_structural"),
    baseline = specification == "S2"
  ) |>
  select(country, year, ownership, specification, method, delta, source, baseline) |>
  arrange(country, ownership, specification, year)

# 9.4. Validate all three specifications on the expected country-year grid.
calibration_grid <- tidyr::expand_grid(
  country = countries, ownership = c("g", "p"),
  year = seq.int(validation_start, extended_year),
  specification = c("S0", "S1", "S2")
)

specification_validation <- calibration_grid |>
  left_join(depreciation_calibration,
            by = c("country", "ownership", "year", "specification"),
            relationship = "one-to-one") |>
  summarise(
    n_expected = n(),
    n_valid = sum(is.finite(delta) & between(delta, delta_min, delta_max)),
    n_missing = sum(!is.finite(delta)),
    n_invalid = sum(is.finite(delta) & !between(delta, delta_min, delta_max)),
    .by = c(country, ownership, specification)
  ) |>
  mutate(coverage = 100 * finite_ratio(n_valid, n_expected),
         status = if_else(n_valid == n_expected, "OK", "INCOMPLETE_OR_INVALID"))

# 9.5. Record the configuration for reproducibility.
calibration_config <- tibble(
  calibration_start, calibration_end, validation_start, extended_year,
  min_calibration_obs, delta_min, delta_max, smoothing_order,
  smoothing_window = 2L * smoothing_order - 1L,
  depreciation_persistence, baseline = "S2"
)

# ==============================================================================
# 10. EXPORT VALIDATION REPORTS AND FINAL DATABASES
# ==============================================================================

# Export diagnostics before enforcing the final gate so failures remain auditable.
openxlsx::write.xlsx(
  list(IMF_capital = imf, Annual_implied = annual,
       Constant_parameters = depreciation_parameters,
       Reference = depreciation_reference, Forecast = depreciation_forecast,
       Annual_extended = annual_ext, Calibration = depreciation_calibration,
       Coverage = depreciation_validation, Specifications = specification_validation,
       Convergence = depreciation_convergence, Configuration = calibration_config),
  file.path(validation_path, "imf_depreciation_validation.xlsx"),
  overwrite = TRUE
)

ggsave(file.path(validation_path, "imf_depreciation_specifications.png"),
       plot = plt_depreciation, width = 12, height = 16, dpi = 300)

stopifnot(
  !anyDuplicated(annual_ext[c("country", "ownership", "year")]),
  nrow(depreciation_validation) == length(countries) * 2L,
  nrow(depreciation_convergence) == length(countries) * 2L,
  all(depreciation_validation$status == "OK"),
  all(depreciation_convergence$status == "OK"),
  all(specification_validation$status == "OK")
)

arrow::write_parquet(imf, file.path(processed_path, "imf_capital_stock.parquet"))
arrow::write_parquet(depreciation_parameters_wide,
                     file.path(processed_path, "imf_depreciation_parameters.parquet"))
arrow::write_parquet(depreciation_parameters,
                     file.path(processed_path, "imf_depreciation_parameters_long.parquet"))
arrow::write_parquet(annual_ext,
                     file.path(processed_path, "imf_depreciation_annual.parquet"))
arrow::write_parquet(depreciation_calibration,
                     file.path(processed_path, "imf_depreciation_calibration.parquet"))
arrow::write_parquet(calibration_config,
                     file.path(processed_path, "imf_depreciation_config.parquet"))

message("Step 08a completed: depreciation calibration and IMF benchmarks exported.")
