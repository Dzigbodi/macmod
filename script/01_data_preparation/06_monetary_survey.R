# ==============================================================================
# MONETARY SURVEY — DATA PREPARATION AND VALIDATION
# ==============================================================================

# 1. INITIALIZE PROCESSING ENVIRONMENT

rm(list = ls())
gc()

source("./script/00_dependencies.R")
source("./utilities/general_helper.R")
source("./utilities/accounting_helper.R")
source("./input/metadata/country_metadata.R")
source("./input/metadata/monetary_metadata.R")

readRenviron("./setting/general.Renviron")

# ==============================================================================
# 2. CONFIGURATION
# ==============================================================================

raw_path        <- read_env_var("raw_path")
processed_path  <- read_env_var("processed_path")
validation_path <- read_env_var("validation_path")

nat_account_file <- file.path(
  processed_path,
  read_env_var("nat_account")
)

monetary_files <- list.files(
  raw_path,
  pattern = "^monetary_.*\\.csv$",
  full.names = TRUE,
  ignore.case = TRUE
)

stopifnot(length(monetary_files) > 0L)

id_vars <- c("country", "year")

# Historical units are assumed to be millions; confirm with source metadata.
historical_conversion_factor <- 1 / 1000
modern_conversion_factor <- 1

# ------------------------------------------------------------------------------
# 2.1. Local validation helpers
# ------------------------------------------------------------------------------

finite_ratio <- function(x, y) {
  z <- x / y
  replace(z, !is.finite(z), NA_real_)
}

finite_stat <- function(x, fun) {
  x <- x[is.finite(x)]
  if (length(x)) fun(x) else NA_real_
}

summarise_accounting <- function(data, by = c("country", "account", "identity")) {
  data |>
    summarise(
      n_obs = n(),
      n_valid = sum(status == "OK"),
      n_inconsistent = sum(status == "INCONSISTENT"),
      n_missing = sum(status == "MISSING"),
      n_invalid = sum(status == "INVALID"),
      n_tested = n_valid + n_inconsistent,
      consistency_rate = 100 * finite_ratio(n_valid, n_tested),
      coverage_rate = 100 * finite_ratio(n_tested, n_obs),
      .by = all_of(by)
    ) |>
    arrange(country, account, desc(consistency_rate))
}

# ==============================================================================
# 3. IMPORT AND MAP MONETARY STATISTICS
# ==============================================================================

monetary_raw <- purrr::map_dfr(
  monetary_files,
  \(file) read_data(file) |>
    mutate(
      source_file = basename(file)
    )
) |>
  mutate(
    indicator_id = str_to_upper(str_trim(indicator_id))
  )

# ------------------------------------------------------------------------------
# 3.1. Generate supplementary metadata
# ------------------------------------------------------------------------------

monetary_supplementary_mapping <-
  build_monetary_supplementary_mapping(monetary_raw) |>
  mutate(
    methodology = "MSMF2000_BLOCK"
  )

monetary_indicator_mapping <- bind_rows(
  monetary_indicator_mapping,
  monetary_supplementary_mapping
)

stopifnot(
  !anyDuplicated(monetary_indicator_mapping$indicator_id),
  !anyDuplicated(monetary_indicator_mapping$variable)
)

# ------------------------------------------------------------------------------
# 3.2. Map country and indicator identifiers
# ------------------------------------------------------------------------------

monetary_long <- monetary_raw |>
  left_join(
    country_mapping |>
      select(-country_name),
    by = "country_code",
    relationship = "many-to-one"
  ) |>
  left_join(
    monetary_indicator_mapping |>
      select(-description),
    by = "indicator_id",
    relationship = "many-to-one"
  ) |>
  rename_with(tolower) |>
  filter(!is.na(year))

if (anyNA(monetary_long$country)) {
  stop("Unmapped monetary reporting countries.")
}

# ------------------------------------------------------------------------------
# 3.3. Retain unmapped historical indicators
# ------------------------------------------------------------------------------

monetary_unmapped <- monetary_long |>
  filter(is.na(variable))

monetary_long <- monetary_long |>
  filter(!is.na(variable))

# ------------------------------------------------------------------------------
# 3.4. Validate duplicate observations
# ------------------------------------------------------------------------------

monetary_duplicate_check <- monetary_long |>
  summarise(
    
    n_obs = n(),
    
    n_values = n_distinct(
      value,
      na.rm = TRUE
    ),
    
    .by = c(country, year, variable)
  ) |>
  filter(n_obs > 1L)

monetary_conflicting_check <- monetary_duplicate_check |>
  filter(n_values > 1L)

if (nrow(monetary_conflicting_check) > 0L) {
  
  print(monetary_conflicting_check, n = Inf)
  
  stop("Conflicting monetary observations detected.")
}

# ------------------------------------------------------------------------------
# 3.5. Consolidate identical and complementary observations
# ------------------------------------------------------------------------------

monetary_long <- monetary_long |>
  summarise(
    
    value = first(
      value[!is.na(value)],
      default = NA_real_
    ),
    
    source_file = paste(
      unique(source_file),
      collapse = "; "
    ),
    
    .by = c(
      country,
      year,
      indicator_id,
      variable,
      account,
      methodology
    )
  ) |>
  arrange(country, year, variable)
# ==============================================================================
# 4. CONSTRUCT MONETARY DATABASE
# ==============================================================================

# ------------------------------------------------------------------------------
# 4.1. Standardize monetary units to billions of CFA francs
# ------------------------------------------------------------------------------

monetary_long <- monetary_long |>
  mutate(
    value_raw = value,
    unit_raw = case_when(
      account == "derived" ~ "percent",
      methodology == "HISTORICAL" ~ "million CFA francs (assumed)",
      methodology == "MSMF2000" ~ "billion CFA francs",
      TRUE ~ "unconfirmed"
    ),
    conversion_factor = case_when(
      account == "derived" ~ 1,
      methodology == "HISTORICAL" ~ historical_conversion_factor,
      methodology == "MSMF2000" ~ modern_conversion_factor,
      TRUE ~ 1
    ),
    value = value_raw * conversion_factor,
    unit = case_when(
      account == "derived" ~ "percent",
      methodology == "HISTORICAL" ~ "billion CFA francs (assumed)",
      methodology == "MSMF2000" ~ "billion CFA francs",
      TRUE ~ "unconfirmed"
    )
  )

monetary <- monetary_long |>
  select(
    country,
    year,
    variable,
    value
  ) |>
  pivot_wider(
    id_cols = c(country, year),
    names_from = variable,
    values_from = value
  ) |>
  arrange(country, year)

# ------------------------------------------------------------------------------
# 4.2. Initialize unavailable indicators
# ------------------------------------------------------------------------------

expected_vars <- monetary_indicator_mapping$variable

missing_vars <- setdiff(
  expected_vars,
  names(monetary)
)

for (var in missing_vars) {
  monetary[[var]] <- rep(
    NA_real_,
    nrow(monetary)
  )
}

monetary <- monetary |>
  select(
    all_of(id_vars),
    all_of(expected_vars)
  )

stopifnot(
  !anyDuplicated(
    monetary |>
      select(all_of(id_vars))
  )
)

monetary_original <- monetary

# ==============================================================================
# 5. HISTORICAL COVERAGE AND METHODOLOGICAL COMPARISON
# ==============================================================================

# ------------------------------------------------------------------------------
# 5.1. Historical coverage
# ------------------------------------------------------------------------------

monetary_coverage <- monetary_long |>
  filter(is.finite(value)) |>
  summarise(
    n_indicators = n_distinct(indicator_id),
    .by = c(country, year, methodology)
  )

monetary_coverage_plot <- monetary_coverage |>
  ggplot(
    aes(
      x = year,
      y = n_indicators,
      colour = methodology
    )
  ) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ country) +
  labs(
    title = "Monetary Statistics — Historical Coverage",
    x = NULL,
    y = "Number of available mapped indicators",
    colour = "Methodology"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom"
  )

print(monetary_coverage_plot)

# ------------------------------------------------------------------------------
# 5.2. Historical and modern monetary aggregates
# ------------------------------------------------------------------------------

monetary_comparison_mapping <- tibble::tribble(
  ~variable, ~historical, ~modern,
  "nm2",  "nm2_hist",  "nm2",
  "nfa",  "nfa_hist",  "nfa",
  "ndc",  "ndc_hist",  "ndc",
  "ncg",  "ncg_hist",  "ncg",
  "ncos", "ncos_hist", "ncos",
  "nmb",  "nmb_hist",  "nmb",
  "ncur", "ncur_hist", "ncur",
  "nm1",  "nm1_hist",  "nm1"
)

stopifnot(all(c(monetary_comparison_mapping$historical,
                monetary_comparison_mapping$modern) %in% names(monetary)))

monetary_comparison <- purrr::pmap_dfr(
  monetary_comparison_mapping,
  function(variable, historical, modern) {
    monetary |>
      transmute(
        country, year,
        variable = .env$variable,
        historical = .data[[historical]],
        modern = .data[[modern]]
      )
  }
) |>
  arrange(country, variable, year)

monetary_comparison_plot <- monetary_comparison |>
  pivot_longer(c(historical, modern), names_to = "methodology",
               values_to = "value") |>
  ggplot(aes(year, value, colour = methodology)) +
  geom_line(linewidth = 0.8, na.rm = TRUE) +
  facet_wrap(vars(variable, country), scales = "free_y", ncol = 8) +
  labs(title = "Historical and Modern Monetary Statistics",
       x = NULL, y = "Billions of CFA francs (historical units assumed)",
       colour = "Methodology") +
  theme_minimal() +
  theme(legend.position = "bottom")

print(monetary_comparison_plot)

# ------------------------------------------------------------------------------
# 5.3. Overlap diagnostics
# ------------------------------------------------------------------------------

monetary_overlap <- monetary_comparison |>
  filter(is.finite(historical), is.finite(modern)) |>
  arrange(country, variable, year) |>
  mutate(
    gap = modern - historical,
    relative_gap = if_else(
      modern == 0 & historical == 0, 0,
      finite_ratio(gap, pmax(abs(modern), abs(historical)))
    ),
    ratio = finite_ratio(modern, historical),
    same_sign = sign(modern) == sign(historical),
    gr_historical = if_else(
      year - lag(year) == 1L & historical > 0 & lag(historical) > 0,
      finite_ratio(historical, lag(historical)) - 1, NA_real_
    ),
    gr_modern = if_else(
      year - lag(year) == 1L & modern > 0 & lag(modern) > 0,
      finite_ratio(modern, lag(modern)) - 1, NA_real_
    ),
    growth_gap = gr_modern - gr_historical,
    .by = c(country, variable)
  )

monetary_comparison_summary <- monetary_overlap |>
  summarise(
    first_year = min(year),
    last_year = max(year),
    n_overlap = n(),
    n_ratio = sum(is.finite(ratio)),
    n_growth_overlap = sum(is.finite(growth_gap)),
    median_ratio = finite_stat(ratio, median),
    sd_ratio = finite_stat(ratio, sd),
    mean_abs_gap = 100 * finite_stat(abs(relative_gap), mean),
    median_abs_gap = 100 * finite_stat(abs(relative_gap), median),
    mean_abs_growth_gap = 100 * finite_stat(abs(growth_gap), mean),
    sign_consistency = 100 * mean(same_sign),
    correlation = if (n() >= 3L && sd(historical) > 0 && sd(modern) > 0) {
      cor(historical, modern)
    } else {
      NA_real_
    },
    .by = c(country, variable)
  ) |>
  arrange(variable, country)

print(monetary_comparison_summary, n = Inf)

# ==============================================================================
# 6. MONETARY ACCOUNTING VALIDATION
# ==============================================================================

# ------------------------------------------------------------------------------
# 6.1. Money supply
# ------------------------------------------------------------------------------

money_supply_check <- bind_rows(
  
  check_identity(
    monetary,
    ntd,
    ntd_cb + ntd_odc + ntd_ccp_cne,
    "Transferable deposits",
    "Money supply"
  ),
  
  check_identity(
    monetary,
    nod,
    nod_cb + nod_odc,
    "Other monetary deposits",
    "Money supply"
  ),
  
  check_identity(
    monetary,
    nm1,
    ncur + ntd,
    "Narrow money M1",
    "Money supply"
  ),
  
  check_identity(
    monetary,
    nm2,
    nm1 + nod,
    "Broad money M2",
    "Money supply"
  )
)

# ------------------------------------------------------------------------------
# 6.2. Domestic claims
# ------------------------------------------------------------------------------

domestic_claims_check <- bind_rows(
  
  check_identity(
    monetary,
    ndc,
    ncg + ncos,
    "Domestic claims",
    "Domestic credit"
  ),
  
  check_identity(
    monetary,
    ncg,
    cb_ncg + odc_ncg,
    "Consolidated government claims",
    "Domestic credit"
  ),
  
  check_identity(
    monetary,
    ncos,
    cb_ncos + odc_ncos,
    "Consolidated other-sector claims",
    "Domestic credit"
  )
)

# ------------------------------------------------------------------------------
# 6.3. Net foreign assets
# ------------------------------------------------------------------------------

foreign_assets_check <- bind_rows(
  check_identity(monetary, nfa, nfa_cb + nfa_odc,
                 "Total net foreign assets", "External position"),
  check_identity(monetary, nfa_cb, cb_nfa,
                 "Central bank net foreign assets", "External position"),
  check_identity(monetary, nfa_odc, odc_nfa,
                 "ODC net foreign assets", "External position")
)

# ------------------------------------------------------------------------------
# 6.4. Alternative sign conventions
# ------------------------------------------------------------------------------

monetary_sign_check <- bind_rows(
  
  check_identity(
    monetary,
    cb_nfa,
    cb_gfa - cb_fl,
    "Central bank NFA: subtract liabilities",
    "Sign convention"
  ),
  
  check_identity(
    monetary,
    cb_nfa,
    cb_gfa + cb_fl,
    "Central bank NFA: add liabilities",
    "Sign convention"
  ),
  
  check_identity(
    monetary,
    odc_nfa,
    odc_gfa - odc_fl,
    "ODC NFA: subtract liabilities",
    "Sign convention"
  ),
  
  check_identity(
    monetary,
    odc_nfa,
    odc_gfa + odc_fl,
    "ODC NFA: add liabilities",
    "Sign convention"
  ),
  
  check_identity(
    monetary,
    ncur,
    ncur_issued - ncur_bank - ncur_gov,
    "Currency: subtract holdings",
    "Sign convention"
  ),
  
  check_identity(
    monetary,
    ncur,
    ncur_issued + ncur_bank + ncur_gov,
    "Currency: add signed holdings",
    "Sign convention"
  )
)

# ------------------------------------------------------------------------------
# 6.5. Monetary closure
# ------------------------------------------------------------------------------

monetary_closure_check <- bind_rows(
  
  check_identity(
    monetary,
    nm2,
    nm2_cp,
    "Money supply and counterparts",
    "Monetary closure"
  ),
  
  check_identity(
    monetary,
    nm2_cp,
    nfa + ndc - nnml + noin,
    "Counterparts: NFA + DC - NML + OIN",
    "Monetary closure"
  ),
  
  check_identity(
    monetary,
    nm2_cp,
    nfa + ndc - nnml - noin,
    "Counterparts: NFA + DC - NML - OIN",
    "Monetary closure"
  ),
  
  check_identity(
    monetary,
    nm2_cp,
    nfa + ndc + nnml + noin,
    "Counterparts: NFA + DC + NML + OIN",
    "Monetary closure"
  ),
  
  check_identity(
    monetary,
    nm2_cp,
    nfa + ndc + nnml - noin,
    "Counterparts: NFA + DC + NML - OIN",
    "Monetary closure"
  )
)

# ------------------------------------------------------------------------------
# 6.6. Separate identities from competing diagnostic specifications
# ------------------------------------------------------------------------------

monetary_accounting_check <- bind_rows(
  money_supply_check,
  domestic_claims_check,
  foreign_assets_check,
  monetary_closure_check |> filter(identity == "Money supply and counterparts")
)

monetary_diagnostic_check <- bind_rows(
  monetary_sign_check,
  monetary_closure_check |> filter(identity != "Money supply and counterparts")
)
monetary_accounting_summary <- summarise_accounting(monetary_accounting_check)
monetary_diagnostic_summary <- summarise_accounting(monetary_diagnostic_check)

# ==============================================================================
# 7. HISTORICAL MONETARY HARMONIZATION
# ==============================================================================

# ------------------------------------------------------------------------------
# 7.1. Select monetary aggregates for historical harmonization
# ------------------------------------------------------------------------------

# Exclude the monetary base (nmb) pending further investigation.

monetary_harmonization_vars <- c(
  "ncg",
  "ncos",
  "ncur",
  "ndc",
  "nfa",
  "nm1",
  "nm2"
)

# ------------------------------------------------------------------------------
# 7.2. Harmonize historical and modern monetary statistics
# ------------------------------------------------------------------------------

# Prioritize MSMF 2000 observations and use historical observations
# when modern statistics are unavailable.

monetary_harmonized_long <- monetary_comparison |>
  filter(variable %in% monetary_harmonization_vars) |>
  mutate(
    value = case_when(
      is.finite(modern)     ~ modern,
      is.finite(historical) ~ historical,
      TRUE                 ~ NA_real_
    ),
    
    source = case_when(
      is.finite(modern)     ~ "MSMF2000",
      is.finite(historical) ~ "HISTORICAL",
      TRUE                 ~ "MISSING"
    )
  ) |>
  arrange(country, variable, year)

# ------------------------------------------------------------------------------
# 7.2.1. Correct invalid historical monetary observations
# ------------------------------------------------------------------------------

# Niger (1974):
# Reported M1 and M2 are zero despite positive currency in circulation.
# Replace these invalid observations using geometric interpolation.

monetary_harmonized_long <- monetary_harmonized_long |>
  arrange(country, variable, year) |>
  mutate(
    
    # Preserve values and statistical sources before imputation.
    value_original = value,
    source_original = source,
    
    # Identify invalid observations.
    invalid_zero = country == "NER" &
      year == 1974 &
      variable %in% c("nm1", "nm2") &
      source == "HISTORICAL" &
      !is.na(value) & value == 0,
    
    # Verify the availability of adjacent observations.
    can_impute = coalesce(
      invalid_zero &
        year - lag(year) == 1L &
        lead(year) - year == 1L &
        is.finite(lag(value)) &
        is.finite(lead(value)) &
        lag(value) > 0 &
        lead(value) > 0,
      FALSE
    ),
    
    # Apply geometric interpolation.
    value = case_when(
      can_impute ~ sqrt(pmax(lag(value), 0) * pmax(lead(value), 0)),
      invalid_zero ~ NA_real_,
      TRUE ~ value
    ),
    
    # Record the imputation method.
    source = case_when(
      can_impute ~ "IMPUTED_GEOMETRIC",
      invalid_zero ~ "INVALID_ZERO",
      TRUE ~ source
    ),
    
    .by = c(country, variable)
  ) |>
  select(-can_impute)
monetary_imputation_report <- monetary_harmonized_long |>
  filter(invalid_zero) |>
  transmute(
    country,
    year,
    variable,
    original_value = value_original,
    imputed_value = value,
    original_source = source_original,
    imputation_method = source
  )

print(monetary_imputation_report)

# ------------------------------------------------------------------------------
# 7.3. Construct harmonized monetary database
# ------------------------------------------------------------------------------

monetary_harmonized <- monetary_harmonized_long |>
  select(country, year, variable, value) |>
  pivot_wider(
    id_cols = c(country, year),
    names_from = variable,
    values_from = value
  ) |>
  arrange(country, year)

# Preserve harmonized values before accounting reconciliation.

monetary_harmonized_original <- monetary_harmonized

# ------------------------------------------------------------------------------
# 7.4. Validate harmonized monetary aggregates
# ------------------------------------------------------------------------------

monetary_harmonized_check_before <- bind_rows(
  
  check_identity(
    monetary_harmonized,
    ndc,
    ncg + ncos,
    "Domestic claims",
    "Harmonized monetary survey"
  )
)

# ------------------------------------------------------------------------------
# 7.5. Reconcile monetary accounting identities
# ------------------------------------------------------------------------------

monetary_harmonized <- monetary_harmonized |>
  mutate(
    
    # Preserve reported domestic claims.
    ndc_reported = ndc,
    
    # Reconcile domestic claims.
    ndc = correct_accounting(ndc, ncg + ncos),
    
    # Derive transferable deposits.
    ntd = nm1 - ncur,
    
    # Derive other monetary deposits.
    nod = nm2 - nm1,
    
    # Derive signed residual monetary counterparts.
    noin_res = nm2 - nfa - ndc,
    
    # Record accounting adjustments.
    ndc_adjustment = ndc - ndc_reported
  )

# ------------------------------------------------------------------------------
# 7.6. Validate reconciled monetary aggregates
# ------------------------------------------------------------------------------

monetary_harmonized_check_after <- bind_rows(
  
  check_identity(
    monetary_harmonized,
    ndc,
    ncg + ncos,
    "Domestic claims",
    "Harmonized monetary survey"
  ),
  
  check_identity(
    monetary_harmonized,
    nm1,
    ncur + ntd,
    "Narrow money M1",
    "Harmonized monetary survey"
  ),
  
  check_identity(
    monetary_harmonized,
    nm2,
    nm1 + nod,
    "Broad money M2",
    "Harmonized monetary survey"
  ),
  
  check_identity(
    monetary_harmonized,
    nm2,
    nfa + ndc + noin_res,
    "Monetary closure",
    "Harmonized monetary survey"
  )
)

# ------------------------------------------------------------------------------
# 7.7. Summarize accounting reconciliation
# ------------------------------------------------------------------------------

monetary_harmonized_check <- bind_rows(
  
  monetary_harmonized_check_before |>
    mutate(version = "BEFORE"),
  
  monetary_harmonized_check_after |>
    mutate(version = "AFTER")
)
monetary_harmonized_summary <- summarise_accounting(
  monetary_harmonized_check,
  by = c("country", "version", "account", "identity")
)

# ------------------------------------------------------------------------------
# 7.8. Summarize harmonized historical coverage
# ------------------------------------------------------------------------------

monetary_harmonized_coverage <- monetary_harmonized_long |>
  filter(is.finite(value)) |>
  summarise(
    first_year = min(year),
    last_year = max(year),
    
    n_obs = n(),
    n_expected = last_year - first_year + 1L,
    n_missing = n_expected - n_obs,
    
    n_modern = sum(source == "MSMF2000"),
    n_historical = sum(source == "HISTORICAL"),
    n_imputed = sum(source == "IMPUTED_GEOMETRIC"),
    coverage_rate = 100 * finite_ratio(n_obs, n_expected),
    
    
    .by = c(country, variable)
  ) |>
  arrange(variable, country)

# ------------------------------------------------------------------------------
# 7.9. Methodological transition diagnostics
# ------------------------------------------------------------------------------

monetary_transition_check <- monetary_harmonized_long |>
  arrange(country, variable, year) |>
  mutate(
    previous_source = lag(source),
    previous_value = lag(value),
    
    transition = source == "MSMF2000" &
      previous_source == "HISTORICAL" &
      year - lag(year) == 1L,
    
    relative_change = finite_ratio(
      value - previous_value,
      pmax(abs(value), abs(previous_value))
    ),
    
    .by = c(country, variable)
  ) |>
  filter(transition) |>
  select(
    country, variable, year,
    previous_value, value, relative_change
  ) |>
  arrange(desc(abs(relative_change)))

print(monetary_transition_check, n = Inf)

monetary_transition_decomposition <- monetary_comparison |>
  arrange(country, variable, year) |>
  mutate(
    historical_lag = lag(historical),
    
    consecutive_year = year - lag(year) == 1L,
    
    .by = c(country, variable)
  ) |>
  filter(
    consecutive_year,
    is.finite(historical_lag),
    is.finite(historical),
    is.finite(modern)
  ) |>
  semi_join(monetary_transition_check, by = c("country", "variable", "year")) |>
  mutate(
    # Observed change across methodologies.
    total_change = modern - historical_lag,
    
    # Change under the historical methodology.
    economic_change = historical - historical_lag,
    
    # Same-year difference between reported methodologies.
    methodology_change = modern - historical,
    
    # Symmetric relative methodological discrepancy.
    methodology_gap = case_when(
      modern == 0 & historical == 0 ~ 0,
      TRUE ~ finite_ratio(
        methodology_change,
        pmax(abs(modern), abs(historical))
      )
    )
  ) |>
  select(
    country,
    variable,
    year,
    historical_lag,
    historical,
    modern,
    total_change,
    economic_change,
    methodology_change,
    methodology_gap
  ) |>
  arrange(desc(abs(methodology_gap)))

print(monetary_transition_decomposition, n = Inf)

# ------------------------------------------------------------------------------
# 7.10. Component and adjustment diagnostics
# ------------------------------------------------------------------------------

monetary_component_check <- monetary_harmonized |>
  filter(
    ntd < 0 |
      nod < 0 |
      nm1 < 0 |
      nm2 < 0 |
      ncur < 0
  ) |>
  select(
    country, year,
    ncur, ntd, nod, nm1, nm2
  )

print(monetary_component_check, n = Inf)

monetary_adjustment_summary <- monetary_harmonized |>
  mutate(
    relative_adjustment = case_when(
      ndc == 0 & ndc_reported == 0 ~ 0,
      TRUE ~ finite_ratio(
        ndc_adjustment,
        pmax(abs(ndc), abs(ndc_reported))
      )
    )
  ) |>
  summarise(
    n_tested = sum(is.finite(ndc_adjustment)),
    
    n_adjusted = sum(
      abs(ndc_adjustment) > 1e-8,
      na.rm = TRUE
    ),
    
    adjustment_rate = 100 * finite_ratio(
      n_adjusted,
      n_tested
    ),
    
    mean_abs_adjustment = finite_stat(
      abs(ndc_adjustment), mean
    ),
    
    max_abs_adjustment = finite_stat(
      abs(ndc_adjustment), max
    ),
    
    mean_relative_adjustment = 100 * finite_stat(
      abs(relative_adjustment), mean
    ),
    
    max_relative_adjustment = 100 * finite_stat(
      abs(relative_adjustment), max
    ),
    
    .by = country
  )

print(monetary_adjustment_summary)

# ------------------------------------------------------------------------------
# 7.11. Visualize harmonized monetary statistics
# ------------------------------------------------------------------------------

monetary_harmonized_plot <- monetary_harmonized_long |>
  ggplot(
    aes(
      x = year,
      y = value,
      colour = source
    )
  ) +
  geom_line(
    aes(group = 1),
    linewidth = 0.7
  ) +
  geom_point(data = function(x) filter(x, source == "IMPUTED_GEOMETRIC"), size = 1.8) +
  facet_wrap(
    vars(variable, country),
    scales = "free_y",
    ncol = 8
  ) +
  labs(
    title = "Harmonized Monetary Statistics",
    subtitle = "Spliced series before accounting reconciliation",
    x = NULL,
    y = "Billions of CFA francs",
    colour = "Statistical methodology"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    strip.text = element_text(size = 8)
  )

print(monetary_harmonized_plot)

# ==============================================================================
# 8. EXPORT DATABASES AND VALIDATION REPORTS
# ==============================================================================

dir.create(
  processed_path,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  validation_path,
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------------------------
# 8.1. Export monetary databases
# ------------------------------------------------------------------------------

monetary_outputs <- list(
  
  # Original monetary statistics.
  monetary_original = monetary_original,
  monetary_long = monetary_long,
  monetary_unmapped = monetary_unmapped,
  
  # Methodological comparison.
  monetary_comparison = monetary_comparison,
  monetary_overlap = monetary_overlap,
  monetary_comparison_summary = monetary_comparison_summary,
  monetary_imputation_report = monetary_imputation_report,
  # Harmonized monetary statistics.
  monetary_harmonized_long = monetary_harmonized_long,
  monetary_harmonized_original = monetary_harmonized_original,
  monetary_harmonized = monetary_harmonized
)

purrr::iwalk(
  monetary_outputs,
  function(data, name) {
    
    arrow::write_parquet(
      data,
      file.path(
        processed_path,
        paste0(name, ".parquet")
      )
    )
    
  }
)

# ------------------------------------------------------------------------------
# 8.2. Export validation reports
# ------------------------------------------------------------------------------

openxlsx::write.xlsx(
  list(
    
    # Metadata and historical coverage.
    Indicator_mapping = monetary_indicator_mapping,
    Historical_coverage = monetary_coverage,
    
    # Methodological comparison.
    Comparison_summary = monetary_comparison_summary,
    Comparison_details = monetary_overlap,
    
    # Original accounting validation.
    Accounting_summary = monetary_accounting_summary,
    Accounting_details = monetary_accounting_check,
    
    # Sign convention diagnostics.
    Diagnostic_summary = monetary_diagnostic_summary,
    Diagnostic_details = monetary_diagnostic_check,
    
    # Duplicate observations.
    Duplicate_observations = monetary_duplicate_check,
    
    # Harmonization and reconciliation.
    Harmonized_coverage = monetary_harmonized_coverage,
    Harmonized_summary = monetary_harmonized_summary,
    Harmonized_details = monetary_harmonized_check,
    
    Transition_check = monetary_transition_check,
    Transition_decomposition = monetary_transition_decomposition,
    Component_check = monetary_component_check,
    Adjustment_summary = monetary_adjustment_summary,
    Monetary_imputation = monetary_imputation_report,
    
    # Accounting adjustments.
    Accounting_adjustments = monetary_harmonized |>
      select(
        country,
        year,
        ndc_reported,
        ndc,
        ndc_adjustment
      ) |>
      filter(
        is.finite(ndc_adjustment),
        ndc_adjustment != 0
      )
    
  ),
  
  file = file.path(
    validation_path,
    "monetary_validation.xlsx"
  ),
  
  overwrite = TRUE
)

# ------------------------------------------------------------------------------
# 8.3. Export figures
# ------------------------------------------------------------------------------

ggsave(
  file.path(validation_path, "monetary_coverage.png"),
  monetary_coverage_plot,
  width = 14,
  height = 9,
  dpi = 300
)

ggsave(
  file.path(validation_path, "monetary_comparison.png"),
  monetary_comparison_plot,
  width = 20,
  height = 16,
  dpi = 300
)

ggsave(
  file.path(validation_path, "monetary_harmonized.png"),
  monetary_harmonized_plot,
  width = 20,
  height = 16,
  dpi = 300
)
