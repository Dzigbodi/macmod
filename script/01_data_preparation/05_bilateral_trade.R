# ==============================================================================
# BILATERAL MERCHANDISE TRADE — DATA PREPARATION AND VALIDATION
# ==============================================================================

# ==============================================================================
# 1. INITIALIZE PROCESSING ENVIRONMENT
# ==============================================================================

rm(list = ls())
gc()

source("./script/00_dependencies.R")
source("./utilities/general_helper.R")
source("./utilities/accounting_helper.R")
source("./input/metadata/country_metadata.R")
source("./input/metadata/bilateral_trade_metadata.R")

readRenviron("./setting/general.Renviron")


# ==============================================================================
# 2. CONFIGURATION AND FILE LOCATIONS
# ==============================================================================

raw_path        <- read_env_var("raw_path")
processed_path  <- read_env_var("processed_path")
validation_path <- read_env_var("validation_path")

nat_account_file <- file.path(
  processed_path,
  read_env_var("nat_account")
)

bilateral_trade_files <- list.files(
  path = raw_path,
  pattern = "^bilateral_trade.*\\.csv$",
  full.names = TRUE,
  ignore.case = TRUE
)

stopifnot(length(bilateral_trade_files) > 0L)

id_vars <- c("country", "year")

# Set to 1/1000 if original values are in millions of CFA francs.
trade_conversion_factor <- 1

# ==============================================================================
# 3. IMPORT AND HARMONIZE MERCHANDISE TRADE STATISTICS
# ==============================================================================

bilateral_trade_raw <- purrr::map_dfr(
  bilateral_trade_files,
  \(file) read_data(file) |>
    mutate(source_file = basename(file))
)


bilateral_trade_long <- bilateral_trade_raw |>
  mutate(
    indicator_id = str_to_upper(str_trim(indicator_id))
  ) |>
  left_join(
    bilateral_trade_indicator_mapping |>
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
  filter(!is.na(year)) |>
  mutate(
    value_raw = value,
    value = value_raw * trade_conversion_factor
  )


# ------------------------------------------------------------------------------
# 3.1. Check unmapped observations
# ------------------------------------------------------------------------------

unmapped_check <- bilateral_trade_long |>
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
  stop("Unmapped merchandise trade observations detected.")
}


# ------------------------------------------------------------------------------
# 3.2. Check duplicate observations
# ------------------------------------------------------------------------------

duplicate_check <- bilateral_trade_long |>
  summarise(
    n_obs = n(),
    n_values = n_distinct(value, na.rm = TRUE),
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
  stop("Conflicting merchandise trade observations detected.")
}


# ------------------------------------------------------------------------------
# 3.3. Consolidate duplicate observations
# ------------------------------------------------------------------------------

bilateral_trade_long <- bilateral_trade_long |>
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
      direction,
      partner,
      partner_name,
      partner_type
    )
  ) |>
  arrange(country, year, variable)
# ==============================================================================
# 4. CONSTRUCT MERCHANDISE TRADE DATABASE
# ==============================================================================

merchandise_trade <- bilateral_trade_long |>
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
# 4.1. Initialize unavailable indicators
# ------------------------------------------------------------------------------

expected_vars <- bilateral_trade_indicator_mapping$variable

missing_vars <- setdiff(
  expected_vars,
  names(merchandise_trade)
)

for (var in missing_vars) {
  merchandise_trade[[var]] <- rep(
    NA_real_,
    nrow(merchandise_trade)
  )
}


merchandise_trade <- merchandise_trade |>
  select(
    all_of(id_vars),
    all_of(expected_vars)
  )


# ------------------------------------------------------------------------------
# 4.2. Preserve original database
# ------------------------------------------------------------------------------

merchandise_trade_original <- merchandise_trade


# ------------------------------------------------------------------------------
# 4.3. Extract individual accounts
# ------------------------------------------------------------------------------

bilateral_trade_accounts <- purrr::map(
  bilateral_trade_accounts_vars,
  \(vars) merchandise_trade |>
    select(all_of(c(id_vars, vars)))
)

export_product_account <- bilateral_trade_accounts$export_product
import_product_account <- bilateral_trade_accounts$import_product
export_partner_account <- bilateral_trade_accounts$export_partner
import_partner_account <- bilateral_trade_accounts$import_partner
# ==============================================================================
# 5. CONSTRUCT BILATERAL TRADE PANEL
# ==============================================================================

# ==============================================================================
# 5. CONSTRUCT BILATERAL TRADE PANEL
# ==============================================================================

# ------------------------------------------------------------------------------
# 5.1. Select country-level bilateral observations
# ------------------------------------------------------------------------------

bilateral_trade_select <- bilateral_trade_long |>
  filter(
    partner_type == "country",
    country != partner
  ) |>
  select(
    country,
    partner,
    year,
    direction,
    value
  )


# ------------------------------------------------------------------------------
# 5.2. Identify conflicting observations
# ------------------------------------------------------------------------------

bilateral_duplicate_check <- bilateral_trade_select |>
  summarise(
    
    n_obs = n(),
    
    n_values = n_distinct(
      value,
      na.rm = TRUE
    ),
    
    .by = c(country, partner, year, direction)
  ) |>
  filter(n_obs > 1L)


bilateral_conflicting_check <- bilateral_duplicate_check |>
  filter(n_values > 1L)

if (nrow(bilateral_conflicting_check) > 0L) {
  
  print(bilateral_conflicting_check, n = Inf)
  
  stop("Conflicting bilateral trade observations detected.")
}


# ------------------------------------------------------------------------------
# 5.3. Consolidate identical and complementary observations
# ------------------------------------------------------------------------------

bilateral_trade <- bilateral_trade_select |>
  summarise(
    
    value = first(
      value[!is.na(value)],
      default = NA_real_
    ),
    
    .by = c(country, partner, year, direction)
  ) |>
  pivot_wider(
    id_cols = c(country, partner, year),
    names_from = direction,
    values_from = value,
    names_glue = "n{direction}"
  ) |>
  rename(
    nx = nexport,
    nm = nimport
  ) |>
  mutate(
    ntb = nx - nm,
    ntrade = nx + nm
  ) |>
  arrange(country, partner, year)


# ------------------------------------------------------------------------------
# 5.4. Validate bilateral observation uniqueness
# ------------------------------------------------------------------------------

stopifnot(
  !anyDuplicated(
    bilateral_trade |>
      select(country, partner, year)
  )
)
# ==============================================================================
# 6. CONSTRUCT REGIONAL TRADE PANEL
# ==============================================================================

regional_trade <- bilateral_trade_long |>
  filter(partner_type == "region") |>
  select(
    country,
    partner,
    year,
    direction,
    value
  ) |>
  pivot_wider(
    names_from = direction,
    values_from = value,
    names_glue = "n{direction}"
  ) |>
  rename(
    nx = nexport,
    nm = nimport
  ) |>
  mutate(
    ntb = nx - nm,
    ntrade = nx + nm
  ) |>
  arrange(country, partner, year)

# ==============================================================================
# 7. MERCHANDISE TRADE ACCOUNTING VALIDATION
# ==============================================================================

# ------------------------------------------------------------------------------
# 7.1. Export product validation
# ------------------------------------------------------------------------------

export_product_check <- bind_rows(
  
  check_identity(
    merchandise_trade,
    nx_cocoa,
    nx_cocoa_raw + nx_cocoa_proc,
    "Cocoa exports decomposition",
    "Export products"
  ),
  
  check_identity(
    merchandise_trade,
    nx_cotton,
    nx_cotton_seed + nx_cotton_fib,
    "Cotton exports decomposition",
    "Export products"
  ),
  
  check_identity(
    merchandise_trade,
    nx_oil,
    nx_oil_crude + nx_oil_refined,
    "Petroleum exports decomposition",
    "Export products"
  )
)

# ------------------------------------------------------------------------------
# 7.2. Import product validation
# ------------------------------------------------------------------------------

import_product_check <- bind_rows(
  
  check_identity(
    merchandise_trade,
    nm_energy,
    nm_oil_crude + nm_oil_refined + nm_gas,
    "Energy imports decomposition",
    "Import products"
  ),
  
  check_identity(
    merchandise_trade,
    nm_cap,
    nm_mach_mech + nm_mach_elec + nm_transp_equip,
    "Capital goods imports decomposition",
    "Import products"
  )
)

# ------------------------------------------------------------------------------
# 7.3. Intra-WAEMU trade validation
# ------------------------------------------------------------------------------

waemu_countries <- c(
  "BEN", "BFA", "CIV", "GNB",
  "MLI", "NER", "SEN", "TGO"
)


waemu_trade_check <- bilateral_trade |>
  filter(
    country %in% waemu_countries,
    partner %in% waemu_countries
  ) |>
  summarise(
    
    nx_waemu_calc = if (
      n_distinct(partner) == 7L &&
      all(is.finite(nx))
    ) {
      sum(nx)
    } else {
      NA_real_
    },
    
    nm_waemu_calc = if (
      n_distinct(partner) == 7L &&
      all(is.finite(nm))
    ) {
      sum(nm)
    } else {
      NA_real_
    },
    
    n_export_partners = sum(is.finite(nx)),
    n_import_partners = sum(is.finite(nm)),
    
    .by = c(country, year)
  ) |>
  left_join(
    merchandise_trade |>
      select(
        country,
        year,
        nx_geo_waemu,
        nm_geo_waemu
      ),
    by = c("country", "year"),
    relationship = "one-to-one"
  )


regional_accounting_check <- bind_rows(
  
  check_identity(
    waemu_trade_check,
    nx_geo_waemu,
    nx_waemu_calc,
    "Intra-WAEMU exports",
    "Regional trade"
  ),
  
  check_identity(
    waemu_trade_check,
    nm_geo_waemu,
    nm_waemu_calc,
    "Intra-WAEMU imports",
    "Regional trade"
  )
)

# ==============================================================================
# 8. BILATERAL MIRROR TRADE VALIDATION
# ==============================================================================

# ------------------------------------------------------------------------------
# 8.1. Construct mirror trade observations
# ------------------------------------------------------------------------------

mirror_trade <- bilateral_trade |>
  transmute(
    country = partner,
    partner = country,
    year,
    
    nx_mirror = nm,
    nm_mirror = nx
  )


# ------------------------------------------------------------------------------
# 8.2. Merge reported and mirror trade observations
# ------------------------------------------------------------------------------

bilateral_mirror_check <- bilateral_trade |>
  full_join(
    mirror_trade,
    by = c("country", "partner", "year"),
    relationship = "one-to-one"
  ) |>
  mutate(
    
    # Absolute discrepancies.
    nx_gap = nx - nx_mirror,
    nm_gap = nm - nm_mirror,
    
    # Relative discrepancies.
    nx_relative_gap = share_rate(
      nx_gap,
      pmax(abs(nx), abs(nx_mirror))
    ),
    
    nm_relative_gap = share_rate(
      nm_gap,
      pmax(abs(nm), abs(nm_mirror))
    )
    
  ) |>
  arrange(country, partner, year)
# ==============================================================================
# 9. CONSTRUCT INTRA-WAEMU TRADE MATRIX
# ==============================================================================

waemu_bilateral_trade <- bilateral_trade |>
  filter(
    country %in% waemu_countries,
    partner %in% waemu_countries
  ) |>
  complete(
    country = waemu_countries,
    partner = waemu_countries,
    year = sort(unique(year))
  ) |>
  mutate(
    
    nx = if_else(
      country == partner,
      0,
      nx
    ),
    
    nm = if_else(
      country == partner,
      0,
      nm
    ),
    
    ntb = nx - nm,
    
    ntrade = nx + nm
    
  ) |>
  arrange(year, country, partner)

# ==============================================================================
# 10. CONSTRUCT BILATERAL TRADE WEIGHTS
# ==============================================================================

bilateral_trade_weights <- bilateral_trade |>
  left_join(
    merchandise_trade |>
      select(
        country,
        year,
        nx_tot,
        nm_tot
      ),
    by = c("country", "year"),
    relationship = "many-to-one"
  ) |>
  mutate(
    
    sh_export = share_rate(
      nx,
      nx_tot
    ),
    
    sh_import = share_rate(
      nm,
      nm_tot
    )
    
  )

# ------------------------------------------------------------------------------
# 10.1. Rest-of-world trade
# ------------------------------------------------------------------------------

row_trade <- merchandise_trade |>
  transmute(
    
    country,
    year,
    
    partner = "ROW",
    
    nx = nx_tot - nx_geo_waemu,
    
    nm = nm_tot - nm_geo_waemu,
    
    ntb = nx - nm,
    
    ntrade = nx + nm,
    
    sh_export = share_rate(nx, nx_tot),
    
    sh_import = share_rate(nm, nm_tot)
  )

# ==============================================================================
# 11. EXPORT PROCESSED DATABASES AND VALIDATION REPORTS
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


trade_outputs <- list(
  merchandise_trade       = merchandise_trade,
  merchandise_trade_long  = bilateral_trade_long,
  bilateral_trade         = bilateral_trade,
  regional_trade          = regional_trade,
  waemu_bilateral_trade   = waemu_bilateral_trade,
  bilateral_trade_weights = bilateral_trade_weights,
  bilateral_mirror_check  = bilateral_mirror_check,
  row_trade               = row_trade
)


purrr::iwalk(
  trade_outputs,
  \(data, name) {
    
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
# 11.1. Export accounting validation
# ------------------------------------------------------------------------------

trade_accounting_check <- bind_rows(
  export_product_check,
  import_product_check,
  regional_accounting_check
)


trade_accounting_summary <- trade_accounting_check |>
  summarise(
    
    n_obs = n(),
    
    n_valid = sum(status == "OK"),
    
    n_inconsistent = sum(
      status == "INCONSISTENT"
    ),
    
    n_missing = sum(
      status == "MISSING"
    ),
    
    n_tested = n_valid + n_inconsistent,
    
    consistency_rate = 100 * share_rate(
      n_valid,
      n_tested
    ),
    
    .by = c(country, account, identity)
  )


openxlsx::write.xlsx(
  list(
    Accounting_summary = trade_accounting_summary,
    Accounting_details = trade_accounting_check,
    # Mirror_trade_summary = bilateral_mirror_summary,
    Mirror_trade_details = bilateral_mirror_check,
    Duplicate_observations = duplicate_check
  ),
  file = file.path(
    validation_path,
    "bilateral_trade_validation.xlsx"
  ),
  overwrite = TRUE
)
