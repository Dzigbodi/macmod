# ==============================================================================
# FOREIGN DIRECT INVESTMENT — DATA PREPARATION AND VALIDATION
# ==============================================================================
#
# Description:
#   Construct a harmonized country-year database of inward foreign
#   direct investment (FDI) flows and stocks, disaggregated by
#   economic activity and geographical origin.
#
# Methodology:
#   1. Import and harmonize FDI statistics.
#   2. Map country and indicator identifiers.
#   3. Validate and consolidate duplicate observations.
#   4. Construct the country-year panel.
#   5. Examine historical data coverage.
#   6. Validate sectoral and geographical accounting identities.
#   7. Examine stock-flow consistency.
#   8. Construct individual FDI accounts.
#   9. Integrate FDI statistics with national accounts.
#  10. Export processed data and validation reports.
#
# ==============================================================================


# ==============================================================================
# 1. INITIALIZE PROCESSING ENVIRONMENT
# ==============================================================================

rm(list = ls())
gc()


# ------------------------------------------------------------------------------
# 1.1. Load dependencies and supporting functions
# ------------------------------------------------------------------------------

source("./script/00_dependencies.R")
source("./utilities/general_helper.R")
source("./utilities/accounting_helper.R")


# ------------------------------------------------------------------------------
# 1.2. Load country and indicator metadata
# ------------------------------------------------------------------------------

source("./input/metadata/country_metadata.R")
source("./input/metadata/fdi_metadata.R")


# ------------------------------------------------------------------------------
# 1.3. Load environment-specific configuration
# ------------------------------------------------------------------------------

readRenviron("./setting/general.Renviron")


# ==============================================================================
# 2. CONFIGURATION AND FILE LOCATIONS
# ==============================================================================

raw_path        <- read_env_var("raw_path")
processed_path  <- read_env_var("processed_path")
validation_path <- read_env_var("validation_path")

id_vars <- c("country", "year")


# ------------------------------------------------------------------------------
# 2.1. Input files
# ------------------------------------------------------------------------------

nat_account_file <- file.path(
  processed_path,
  read_env_var("nat_account")
)

fdi_files <- list.files(
  path = raw_path,
  pattern = "^fdi.*\\.csv$",
  full.names = TRUE,
  ignore.case = TRUE
)

if (length(fdi_files) == 0L) {
  stop("No foreign direct investment input files detected.")
}


# ------------------------------------------------------------------------------
# 2.2. Processing parameters
# ------------------------------------------------------------------------------

# Conversion factor required to express FDI in billions of CFA francs.
# Set to 1/1000 if the original data are expressed in millions.

fdi_conversion_factor <- 1

# Enable accounting reconciliation only after reviewing validation results.
apply_reconciliation <- FALSE


# ==============================================================================
# 3. IMPORT AND HARMONIZE FDI STATISTICS
# ==============================================================================

# ------------------------------------------------------------------------------
# 3.1. Import original FDI statistics
# ------------------------------------------------------------------------------

fdi_raw <- purrr::map_dfr(
  fdi_files,
  \(file) read_data(file) |>
    mutate(
      source_file = basename(file)
    )
)


# ------------------------------------------------------------------------------
# 3.2. Map country and indicator identifiers
# ------------------------------------------------------------------------------

fdi_long <- fdi_raw |>
  mutate(
    indicator_id = str_to_upper(str_trim(indicator_id))
  ) |>
  left_join(
    fdi_indicator_mapping |>
      select(-description),
    by = "indicator_id",
    relationship = "many-to-one"
  ) |>
  left_join(
    country_mapping |>
      select(-country_name),
    by = "country_code",
    relationship = "many-to-one"
  ) |>
  rename_with(tolower) |>
  filter(!is.na(year))


# ------------------------------------------------------------------------------
# 3.3. Check unmapped observations
# ------------------------------------------------------------------------------

unmapped_check <- fdi_long |>
  filter(
    is.na(country) |
      is.na(variable)
  ) |>
  distinct(
    country_code,
    indicator_id,
    country,
    variable
  )

if (nrow(unmapped_check) > 0L) {
  
  print(unmapped_check)
  
  stop("Unmapped FDI indicators or countries detected.")
}


# ------------------------------------------------------------------------------
# 3.4. Harmonize monetary units
# ------------------------------------------------------------------------------

fdi_long <- fdi_long |>
  mutate(
    value_raw = value,
    value = value_raw * fdi_conversion_factor
  )


# ------------------------------------------------------------------------------
# 3.5. Identify duplicate observations
# ------------------------------------------------------------------------------

duplicate_check <- fdi_long |>
  summarise(
    
    n_obs = n(),
    
    n_values = n_distinct(
      value,
      na.rm = TRUE
    ),
    
    source_files = paste(
      unique(source_file),
      collapse = "; "
    ),
    
    .by = c(country, year, variable)
  ) |>
  filter(n_obs > 1L)


conflicting_duplicates <- duplicate_check |>
  filter(n_values > 1L)

if (nrow(conflicting_duplicates) > 0L) {
  
  print(conflicting_duplicates)
  
  stop("Conflicting FDI observations detected.")
}


# ------------------------------------------------------------------------------
# 3.6. Consolidate identical and complementary observations
# ------------------------------------------------------------------------------

fdi_long <- fdi_long |>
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
      account
    )
  ) |>
  arrange(country, variable, year)


# ==============================================================================
# 4. CONSTRUCT COUNTRY-YEAR PANEL
# ==============================================================================

fdi <- fdi_long |>
  select(
    country,
    year,
    variable,
    value
  ) |>
  pivot_wider(
    names_from = variable,
    values_from = value
  ) |>
  arrange(country, year)


# ------------------------------------------------------------------------------
# 4.1. Identify unavailable indicators
# ------------------------------------------------------------------------------

unavailable_indicator_check <- fdi_indicator_mapping |>
  anti_join(
    fdi_long |>
      filter(is.finite(value)) |>
      distinct(indicator_id),
    by = "indicator_id"
  )


# ------------------------------------------------------------------------------
# 4.2. Initialize unavailable variables
# ------------------------------------------------------------------------------

expected_vars <- unique(
  fdi_indicator_mapping$variable
)

missing_vars <- setdiff(
  expected_vars,
  names(fdi)
)

for (var in missing_vars) {
  
  fdi[[var]] <- rep(
    NA_real_,
    nrow(fdi)
  )
  
}

fdi <- fdi |>
  select(
    all_of(id_vars),
    all_of(expected_vars)
  )


# ------------------------------------------------------------------------------
# 4.3. Preserve original country-year panel
# ------------------------------------------------------------------------------

fdi_original <- fdi


# ==============================================================================
# 5. HISTORICAL DATA COVERAGE
# ==============================================================================

# ------------------------------------------------------------------------------
# 5.1. Indicator-specific historical coverage
# ------------------------------------------------------------------------------

fdi_coverage <- fdi |>
  pivot_longer(
    cols = -all_of(id_vars),
    names_to = "variable",
    values_to = "value"
  ) |>
  summarise(
    
    year_from = if (any(is.finite(value))) {
      min(year[is.finite(value)])
    } else {
      NA_integer_
    },
    
    year_to = if (any(is.finite(value))) {
      max(year[is.finite(value)])
    } else {
      NA_integer_
    },
    
    n_available = sum(is.finite(value)),
    
    .by = c(country, variable)
  ) |>
  mutate(
    
    n_expected = year_to - year_from + 1L,
    
    n_missing = n_expected - n_available,
    
    coverage_rate = share_rate(
      n_available,
      n_expected
    ),
    
    status = case_when(
      n_available == 0L ~ "UNAVAILABLE",
      n_missing == 0L   ~ "COMPLETE",
      TRUE              ~ "INCOMPLETE"
    )
  ) |>
  left_join(
    fdi_indicator_mapping |>
      select(variable, account),
    by = "variable",
    relationship = "many-to-one"
  ) |>
  arrange(country, account, variable)


# ------------------------------------------------------------------------------
# 5.2. Summarize historical coverage
# ------------------------------------------------------------------------------

fdi_coverage_summary <- fdi_coverage |>
  summarise(
    
    n_indicators = n(),
    
    n_complete = sum(
      status == "COMPLETE"
    ),
    
    n_incomplete = sum(
      status == "INCOMPLETE"
    ),
    
    n_unavailable = sum(
      status == "UNAVAILABLE"
    ),
    
    .by = c(country, account)
  ) |>
  arrange(country, account)


# ------------------------------------------------------------------------------
# 5.3. Visualize historical coverage
# ------------------------------------------------------------------------------

fdi_coverage_plot <- fdi_long |>
  filter(is.finite(value)) |>
  summarise(
    n_indicators = n_distinct(variable),
    .by = c(country, year, account)
  ) |>
  ggplot(
    aes(
      x = year,
      y = n_indicators,
      colour = account
    )
  ) +
  geom_line(linewidth = 0.8) +
  facet_wrap(
    ~ country,
    scales = "free_y"
  ) +
  labs(
    title = "Foreign Direct Investment — Historical Data Coverage",
    subtitle = "Availability of indicators by FDI account",
    x = NULL,
    y = "Number of available indicators",
    colour = "Account"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom"
  )


# ==============================================================================
# 6. FOREIGN DIRECT INVESTMENT ACCOUNTING VALIDATION
# ==============================================================================

# ------------------------------------------------------------------------------
# 6.1. Identify sectoral components
# ------------------------------------------------------------------------------

sector_flow_vars <- setdiff(
  fdi_accounts_vars$sector_flow,
  "nfdi_in_sec_tot"
)

sector_stock_vars <- setdiff(
  fdi_accounts_vars$sector_stock,
  "nfdi_stock_sec_tot"
)


# ------------------------------------------------------------------------------
# 6.2. Identify geographical components
# ------------------------------------------------------------------------------

geo_flow_vars <- c(
  "nfdi_in_geo_afr",
  "nfdi_in_geo_eur",
  "nfdi_in_geo_ame",
  "nfdi_in_geo_asi",
  "nfdi_in_geo_oce",
  "nfdi_in_geo_int",
  "nfdi_in_geo_oth"
)


# ------------------------------------------------------------------------------
# 6.3. Reconstruct sectoral and geographical aggregates
# ------------------------------------------------------------------------------

fdi <- fdi |>
  mutate(
    
    nfdi_in_sec_calc = rowSums(
      pick(all_of(sector_flow_vars)),
      na.rm = FALSE
    ),
    
    nfdi_stock_sec_calc = rowSums(
      pick(all_of(sector_stock_vars)),
      na.rm = FALSE
    ),
    
    nfdi_in_geo_calc = rowSums(
      pick(all_of(geo_flow_vars)),
      na.rm = FALSE
    )
  )


# ------------------------------------------------------------------------------
# 6.4. Sectoral accounting validation
# ------------------------------------------------------------------------------

fdi_sector_check <- bind_rows(
  
  check_identity(
    fdi,
    nfdi_in_sec_tot,
    nfdi_in_sec_calc,
    "Total inward FDI flows by sector",
    "Sectoral flows"
  ),
  
  check_identity(
    fdi,
    nfdi_stock_sec_tot,
    nfdi_stock_sec_calc,
    "Total inward FDI stocks by sector",
    "Sectoral stocks"
  )
)


# ------------------------------------------------------------------------------
# 6.5. Geographical flow validation
# ------------------------------------------------------------------------------

fdi_geo_flow_check <- bind_rows(
  
  check_identity(
    fdi,
    nfdi_in_geo_afr,
    nfdi_in_geo_waemu +
      nfdi_in_geo_ecowas +
      nfdi_in_geo_cemac +
      nfdi_in_geo_afr_oth,
    "African inward FDI flows",
    "Geographical flows"
  ),
  
  check_identity(
    fdi,
    nfdi_in_geo_eur,
    nfdi_in_geo_eu +
      nfdi_in_geo_eur_xeu,
    "European inward FDI flows",
    "Geographical flows"
  ),
  
  check_identity(
    fdi,
    nfdi_in_geo_eu,
    nfdi_in_geo_ez +
      nfdi_in_geo_eu_xez,
    "European Union inward FDI flows",
    "Geographical flows"
  )
)


# ------------------------------------------------------------------------------
# 6.6. Geographical stock validation
# ------------------------------------------------------------------------------

fdi_geo_stock_check <- bind_rows(
  
  check_identity(
    fdi,
    nfdi_stock_geo_afr,
    nfdi_stock_geo_waemu +
      nfdi_stock_geo_ecowas +
      nfdi_stock_geo_cemac +
      nfdi_stock_geo_afr_oth,
    "African inward FDI stocks",
    "Geographical stocks"
  ),
  
  check_identity(
    fdi,
    nfdi_stock_geo_eur,
    nfdi_stock_geo_eu +
      nfdi_stock_geo_eur_xeu,
    "European inward FDI stocks",
    "Geographical stocks"
  ),
  
  check_identity(
    fdi,
    nfdi_stock_geo_eu,
    nfdi_stock_geo_ez +
      nfdi_stock_geo_eu_xez,
    "European Union inward FDI stocks",
    "Geographical stocks"
  )
)


# ------------------------------------------------------------------------------
# 6.7. Cross-account validation
# ------------------------------------------------------------------------------

fdi_cross_check <- bind_rows(
  
  check_identity(
    fdi,
    nfdi_in_sec_tot,
    nfdi_in_geo_calc,
    "Sectoral and geographical FDI flows",
    "Cross-account"
  ),
  
  check_identity(
    fdi,
    nfdi_stock_sec_tot,
    nfdi_stock_geo_tot,
    "Sectoral and geographical FDI stocks",
    "Cross-account"
  )
)


# ------------------------------------------------------------------------------
# 6.8. Consolidate accounting validation
# ------------------------------------------------------------------------------

fdi_accounting_check <- bind_rows(
  fdi_sector_check,
  fdi_geo_flow_check,
  fdi_geo_stock_check,
  fdi_cross_check
) |>
  arrange(country, account, identity, year)


# ------------------------------------------------------------------------------
# 6.9. Summarize accounting consistency
# ------------------------------------------------------------------------------

fdi_accounting_summary <- fdi_accounting_check |>
  summarise(
    
    n_obs = n(),
    
    n_valid = sum(status == "OK"),
    
    n_inconsistent = sum(
      status == "INCONSISTENT"
    ),
    
    n_missing = sum(
      status == "MISSING"
    ),
    
    n_invalid = sum(
      status == "INVALID"
    ),
    
    n_tested = n_valid + n_inconsistent,
    
    consistency_rate = 100 * share_rate(
      n_valid,
      n_tested
    ),
    
    coverage_rate = 100 * share_rate(
      n_tested,
      n_obs
    ),
    
    .by = c(country, account, identity)
  ) |>
  arrange(country, account, consistency_rate)


fdi_inconsistent_obs <- fdi_accounting_check |>
  filter(status == "INCONSISTENT") |>
  arrange(desc(abs(percentage_gap)))


# ==============================================================================
# 7. ACCOUNTING RECONCILIATION
# ==============================================================================

# Reconciliation is optional because the detailed components may not
# fully cover the reported aggregates.

if (apply_reconciliation) {
  
  fdi <- fdi |>
    mutate(
      
      nfdi_in_sec_tot = correct_accounting(
        nfdi_in_sec_tot,
        nfdi_in_sec_calc
      ),
      
      nfdi_stock_sec_tot = correct_accounting(
        nfdi_stock_sec_tot,
        nfdi_stock_sec_calc
      )
    )
  
}


# ------------------------------------------------------------------------------
# 7.1. Calculate remaining accounting discrepancies
# ------------------------------------------------------------------------------

fdi <- fdi |>
  mutate(
    
    nfdi_in_sec_res =
      nfdi_in_sec_tot - nfdi_in_sec_calc,
    
    nfdi_stock_sec_res =
      nfdi_stock_sec_tot - nfdi_stock_sec_calc,
    
    nfdi_in_geo_res =
      nfdi_in_sec_tot - nfdi_in_geo_calc,
    
    nfdi_stock_geo_res =
      nfdi_stock_sec_tot - nfdi_stock_geo_tot
  )


# ------------------------------------------------------------------------------
# 7.2. Construct accounting adjustment report
# ------------------------------------------------------------------------------

fdi_correction_report <- fdi_original |>
  pivot_longer(
    cols = -all_of(id_vars),
    names_to = "variable",
    values_to = "observed"
  ) |>
  left_join(
    fdi |>
      select(
        all_of(id_vars),
        all_of(expected_vars)
      ) |>
      pivot_longer(
        cols = -all_of(id_vars),
        names_to = "variable",
        values_to = "corrected"
      ),
    by = c("country", "year", "variable"),
    relationship = "one-to-one"
  ) |>
  mutate(
    adjustment = corrected - observed
  ) |>
  filter(
    coalesce(abs(adjustment) > 1e-8, FALSE) |
      xor(is.na(observed), is.na(corrected))
  ) |>
  arrange(desc(abs(adjustment)))


# ==============================================================================
# 8. FDI STOCK-FLOW CONSISTENCY
# ==============================================================================

# ------------------------------------------------------------------------------
# 8.1. Aggregate stock-flow adjustments
# ------------------------------------------------------------------------------

fdi <- fdi |>
  arrange(country, year) |>
  mutate(
    
    dn_fdi_stock = if_else(
      year - lag(year) == 1L,
      nfdi_stock_sec_tot -
        lag(nfdi_stock_sec_tot),
      NA_real_
    ),
    
    nfdi_stock_adj =
      dn_fdi_stock - nfdi_in_sec_tot,
    
    .by = country
  )


# ------------------------------------------------------------------------------
# 8.2. Sectoral stock-flow adjustments
# ------------------------------------------------------------------------------

fdi_sector_stock_flow <- fdi |>
  select(
    all_of(id_vars),
    all_of(sector_flow_vars),
    all_of(sector_stock_vars)
  ) |>
  pivot_longer(
    cols = -all_of(id_vars),
    names_to = c("type", "sector"),
    names_pattern = "^nfdi_(in|stock)_sec_(.*)$",
    values_to = "value"
  ) |>
  pivot_wider(
    names_from = type,
    values_from = value
  ) |>
  rename(
    flow = `in`
  ) |>
  arrange(country, sector, year) |>
  mutate(
    
    lag_stock = if_else(
      year - lag(year) == 1L,
      lag(stock),
      NA_real_
    ),
    
    dn_stock = stock - lag_stock,
    
    stock_adjustment = dn_stock - flow,
    
    .by = c(country, sector)
  )


# ==============================================================================
# 9. INTEGRATION WITH NATIONAL ACCOUNTS
# ==============================================================================

if (!file.exists(nat_account_file)) {
  stop("National accounts database not found.")
}

gdp <- arrow::read_parquet(
  nat_account_file
)


# ------------------------------------------------------------------------------
# 9.1. Merge FDI and national accounts
# ------------------------------------------------------------------------------

fdi_macro <- fdi |>
  left_join(
    gdp |>
      select(
        country,
        year,
        ngdp,
        ni,
        npi,
        ngi,
        ngva_pri,
        ngva_sec,
        ngva_ter
      ),
    by = c("country", "year"),
    relationship = "one-to-one"
  )


# ------------------------------------------------------------------------------
# 9.2. Construct macroeconomic FDI indicators
# ------------------------------------------------------------------------------

fdi_macro <- fdi_macro |>
  mutate(
    
    # Inward FDI flows relative to nominal GDP.
    sh_fdi_gdp = 100 * share_rate(
      nfdi_in_sec_tot,
      ngdp
    ),
    
    # Inward FDI stocks relative to nominal GDP.
    sh_fdi_stock_gdp = 100 * share_rate(
      nfdi_stock_sec_tot,
      ngdp
    ),
    
    # FDI flows relative to total fixed investment.
    sh_fdi_inv = 100 * share_rate(
      nfdi_in_sec_tot,
      ni
    ),
    
    # FDI flows relative to private fixed investment.
    sh_fdi_pinv = 100 * share_rate(
      nfdi_in_sec_tot,
      npi
    ),
    
    # FDI flows originating from WAEMU.
    sh_fdi_waemu = 100 * share_rate(
      nfdi_in_geo_waemu,
      nfdi_in_sec_tot
    ),
    
    # FDI flows originating from Africa.
    sh_fdi_afr = 100 * share_rate(
      nfdi_in_geo_afr,
      nfdi_in_sec_tot
    )
  )


# ==============================================================================
# 10. CONSTRUCT INDIVIDUAL FDI ACCOUNTS
# ==============================================================================

fdi_accounts <- purrr::map(
  fdi_accounts_vars,
  \(vars) fdi |>
    select(
      all_of(c(id_vars, vars))
    )
)

fdi_sector_flow_account  <- fdi_accounts$sector_flow
fdi_sector_stock_account <- fdi_accounts$sector_stock
fdi_geo_flow_account     <- fdi_accounts$geo_flow
fdi_geo_stock_account    <- fdi_accounts$geo_stock


# ==============================================================================
# 11. VISUALIZATION
# ==============================================================================

# ------------------------------------------------------------------------------
# 11.1. FDI flows relative to GDP
# ------------------------------------------------------------------------------

fdi_gdp_plot <- fdi_macro |>
  ggplot(
    aes(
      x = year,
      y = sh_fdi_gdp
    )
  ) +
  geom_hline(
    yintercept = 0,
    colour = "grey60",
    linetype = "dashed"
  ) +
  geom_line(
    colour = "steelblue",
    linewidth = 0.8
  ) +
  facet_wrap(
    ~ country,
    scales = "free_y"
  ) +
  labs(
    title = "Inward Foreign Direct Investment",
    subtitle = "FDI flows as a percentage of nominal GDP",
    x = NULL,
    y = "Percentage of GDP"
  ) +
  theme_minimal()


# ------------------------------------------------------------------------------
# 11.2. Sectoral distribution of inward FDI flows
# ------------------------------------------------------------------------------

fdi_sector_plot <- fdi |>
  select(
    all_of(id_vars),
    all_of(sector_flow_vars)
  ) |>
  pivot_longer(
    cols = -all_of(id_vars),
    names_to = "sector",
    values_to = "value"
  ) |>
  filter(is.finite(value)) |>
  mutate(
    sector = str_remove(
      sector,
      "^nfdi_in_sec_"
    )
  ) |>
  ggplot(
    aes(
      x = year,
      y = value,
      fill = sector
    )
  ) +
  geom_col() +
  facet_wrap(
    ~ country,
    scales = "free_y"
  ) +
  labs(
    title = "Sectoral Distribution of Inward FDI",
    x = NULL,
    y = "Billions of CFA francs",
    fill = "Sector"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom"
  )


# ==============================================================================
# 12. EXPORT PROCESSED DATA AND VALIDATION REPORTS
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
# 12.1. Export processed databases
# ------------------------------------------------------------------------------

arrow::write_parquet(
  fdi_long,
  file.path(processed_path, "fdi_long.parquet")
)

arrow::write_parquet(
  fdi_original,
  file.path(processed_path, "fdi_original.parquet")
)

arrow::write_parquet(
  fdi,
  file.path(processed_path, "fdi.parquet")
)

arrow::write_parquet(
  fdi_macro,
  file.path(processed_path, "fdi_macro.parquet")
)

arrow::write_parquet(
  fdi_sector_stock_flow,
  file.path(processed_path, "fdi_stock_flow.parquet")
)


# ------------------------------------------------------------------------------
# 12.2. Export validation reports
# ------------------------------------------------------------------------------

openxlsx::write.xlsx(
  list(
    
    Coverage_summary = fdi_coverage_summary,
    
    Indicator_coverage = fdi_coverage,
    
    Unavailable_indicators = unavailable_indicator_check,
    
    Duplicate_observations = duplicate_check,
    
    Accounting_summary = fdi_accounting_summary,
    
    Accounting_details = fdi_accounting_check,
    
    Inconsistent_observations = fdi_inconsistent_obs,
    
    Accounting_adjustments = fdi_correction_report,
    
    Sectoral_stock_flow = fdi_sector_stock_flow
    
  ),
  file = file.path(
    validation_path,
    "fdi_validation.xlsx"
  ),
  overwrite = TRUE
)


# ------------------------------------------------------------------------------
# 12.3. Export figures
# ------------------------------------------------------------------------------

fdi_plots <- list(
  fdi_historical_coverage = fdi_coverage_plot,
  fdi_gdp_ratio = fdi_gdp_plot,
  fdi_sector_distribution = fdi_sector_plot
)

purrr::iwalk(
  fdi_plots,
  \(plot, name) {
    
    ggsave(
      filename = file.path(
        validation_path,
        paste0(name, ".png")
      ),
      plot = plot,
      width = 14,
      height = 9,
      dpi = 300
    )
    
  }
)


# ==============================================================================
# END OF FOREIGN DIRECT INVESTMENT PROCESSING
# ==============================================================================