# =============================================================================
# MACMOD - NATIONAL ACCOUNTS PREPARATION AND VALIDATION
# =============================================================================
# Description:
#   Import and harmonize national accounts, validate data coverage and
#   accounting identities, and produce country-level diagnostic reports.
#   Original observations are archived; operational prices are calculated.
#   Explicit residuals reconcile model accounts.
# =============================================================================


# =============================================================================
# 1. INITIALIZE PROCESSING ENVIRONMENT
# =============================================================================

rm(list = ls())
gc()

source("./script/00_dependencies.R")
source("./utilities/general_helper.R")
source("./input/metadata/nat_account_metadata.R")
source("./input/metadata/country_metadata.R")
source("./utilities/accounting_helper.R")


# =============================================================================
# 2. CONFIGURATION AND FILE LOCATIONS
# =============================================================================

readRenviron("./setting/general.Renviron")


raw_path        <- read_env_var("raw_path")
processed_path  <- read_env_var("processed_path")
validation_path <- read_env_var("validation_path")

id_vars <- c("country", "year")

gdp_file <- file.path(raw_path, read_env_var("gdp"))

production_accounts_file  <- file.path(processed_path, read_env_var("production_accounts"))
expenditure_accounts_file <- file.path(processed_path, read_env_var("expenditure_accounts"))
income_accounts_file      <- file.path(processed_path, read_env_var("income_accounts"))
implicit_price_file       <- file.path(processed_path, read_env_var("implicit_price"))
nat_account_file          <- file.path(processed_path, read_env_var("nat_account"))

stopifnot(file.exists(gdp_file))




# =============================================================================
# 3. IMPORT AND HARMONIZE NATIONAL ACCOUNTS
# =============================================================================


# -----------------------------------------------------------------------------
# 3.1. Import data and apply metadata concordances
# -----------------------------------------------------------------------------

gdp_long <- read_data(gdp_file) |>
  select(-c(CODE, LIBELLE)) |>
  mutate(indicator_id = str_to_upper(str_trim(indicator_id))) |>
  left_join(
    nat_account_indicator_mapping |> select(-description),
    by = join_by(indicator_id),
    relationship = "many-to-one"
  ) |>
  left_join(
    country_mapping |> select(-country_name),
    by = join_by(country_code),
    relationship = "many-to-one"
  ) |>
  rename_with(tolower) |>
  filter(!is.na(year))

# -----------------------------------------------------------------------------
# 3.2. Validate identifiers and observation uniqueness
# -----------------------------------------------------------------------------

unmapped_check <- gdp_long |>
  filter(is.na(country) | is.na(variable))

if (nrow(unmapped_check) > 0L) {
  stop("Unmapped country or indicator codes. Inspect unmapped_check.")
}

duplicate_check <- gdp_long |>
  count(country, year, variable) |>
  filter(n > 1L)

if (nrow(duplicate_check) > 0L) {
  stop("Duplicate observations detected. Inspect duplicate_check.")
}

# -----------------------------------------------------------------------------
# 3.3. Construct country-year panel
# -----------------------------------------------------------------------------

gdp <- gdp_long |>
  select(country, variable, year, value) |>
  pivot_wider(
    id_cols = all_of(id_vars),
    names_from = variable,
    values_from = value
  ) |>
  arrange(country, year)


# =============================================================================
# 4. EXTRACT NATIONAL ACCOUNTS BLOCKS
# =============================================================================

gdp_original <- gdp

national_accounts_vars <- list(
  production     = production_vars,
  expenditure    = expenditure_vars,
  prices         = price_vars,
  income_savings = income_savings_vars,
  derived        = derived_vars
)

# Check classification before selecting columns.
unclassified_vars <- setdiff(
  names(gdp), c(id_vars, unlist(national_accounts_vars))
)

missing_vars <- setdiff(
  c(id_vars, unlist(national_accounts_vars)), names(gdp)
)

if (length(missing_vars) > 0L) {
  stop("Missing required variables: ", paste(missing_vars, collapse = ", "))
}

if (length(unclassified_vars) > 0L) {
  warning("Unclassified variables: ", paste(unclassified_vars, collapse = ", "))
}

national_accounts <- purrr::map(
  national_accounts_vars,
  \(vars) gdp |>
    select(all_of(unique(c(id_vars, vars))))
)

# -----------------------------------------------------------------------------
# 4.1. Production: estimate detailed real value added
# -----------------------------------------------------------------------------
# Apply the parent-sector implicit deflator to each nominal subsector.
# These are estimates, not independently observed real subsector series.

secondary_detail <- c("ngva_min", "ngva_ind", "ngva_utl", "ngva_con")
tertiary_detail  <- c("ngva_trd", "ngva_trs", "ngva_oms")

production_account <- national_accounts$production |>
  mutate(
    deflator_sec = finite_ratio(ngva_sec, rgva_sec),
    deflator_ter = finite_ratio(ngva_ter, rgva_ter),
    across(all_of(secondary_detail),
           ~ finite_ratio(.x, if_else(deflator_sec > 0, deflator_sec, NA_real_)),
           .names = "estimate_{.col}"),
    across(all_of(tertiary_detail),
           ~ finite_ratio(.x, if_else(deflator_ter > 0, deflator_ter, NA_real_)),
           .names = "estimate_{.col}")
  ) |>
  select(-deflator_sec, -deflator_ter)

for (nominal_var in c(secondary_detail, tertiary_detail)) {
  real_var <- sub("^n", "r", nominal_var)
  estimate_var <- paste0("estimate_", nominal_var)
  if (!real_var %in% names(production_account)) {
    production_account[[real_var]] <- production_account[[estimate_var]]
  }
}

production_account <- production_account |>
  select(-starts_with("estimate_ngva_")) |>
  mutate(
    ngva_tot = ngva_pri + ngva_sec + ngva_ter,
    rgva_tot = rgva_pri + rgva_sec + rgva_ter,
    # Signed adjustments, not independently measured FISIM.
    nprod_er_omi = ngdp - ngva_tot,
    nmarket_er_omi = ngdp - ngdp_mkt - ngdp_nmkt,
    nvaluation_er_omi = ngdp - ngdp_fc - ntaximp,
    nsec_er_omi = ngva_sec - ngva_min - ngva_ind - ngva_utl - ngva_con,
    nter_er_omi = ngva_ter - ngva_trd - ngva_trs - ngva_oms - ngdp_nmkt,
    # Real gaps are diagnostic only until volume comparability is established.
    rprod_gap = rgdp - rgva_tot,
    rmarket_gap = rgdp - rgdp_mkt - rgdp_nmkt,
    rvaluation_gap = rgdp - rgdp_fc - rtaximp,
    sh_prod_er_omi = 100 * finite_ratio(nprod_er_omi, ngdp),
    sh_gva_pri_calc = 100 * finite_ratio(ngva_pri, ngdp),
    sh_gva_sec_calc = 100 * finite_ratio(ngva_sec, ngdp),
    sh_gva_ter_calc = 100 * finite_ratio(ngva_ter, ngdp),
    # Allocation weights sum to one when sector totals are nonzero.
    wt_gva_pri = finite_ratio(ngva_pri, ngva_tot),
    wt_gva_sec = finite_ratio(ngva_sec, ngva_tot),
    wt_gva_ter = finite_ratio(ngva_ter, ngva_tot)
  )

# -----------------------------------------------------------------------------
# 4.2. Expenditure: retain statistical discrepancies
# -----------------------------------------------------------------------------

expenditure_account <- national_accounts$expenditure |>
  mutate(
    ner_omi = ngdp - (nc + ni + ninv + nexp - nimp),
    rer_omi = rgdp - (rc + ri + rinv + rexp - rimp)
  )

price_account          <- national_accounts$prices
income_savings_account <- national_accounts$income_savings
derived_indicators     <- national_accounts$derived


# =============================================================================
# 5. PRELIMINARY DATA VALIDATION
# =============================================================================


# -----------------------------------------------------------------------------
# 5.1. Missing and invalid observations
# -----------------------------------------------------------------------------

missing_check <- gdp |>
  pivot_longer(
    cols = -c(country, year),
    names_to = "variable",
    values_to = "value"
  ) |>
  summarise(
    n_obs     = n(),
    n_missing = sum(is.na(value)),
    n_invalid = sum(!is.na(value) & !is.finite(value)),
    n_available = sum(is.finite(value)),
    pct_missing = 100 * n_missing / n_obs,
    .by = c(country, variable)
  ) |>
  arrange(country, desc(pct_missing))

# -----------------------------------------------------------------------------
# 5.2. Historical coverage
# -----------------------------------------------------------------------------

coverage_check <- gdp |>
  summarise(
    start_year = min(year),
    end_year   = max(year),
    n_years    = n_distinct(year),
    expected_years = end_year - start_year + 1,
    missing_years  = expected_years - n_years,
    .by = country
  )


# =============================================================================
# 6. ACCOUNTING CONSISTENCY VALIDATION
# =============================================================================


# -----------------------------------------------------------------------------
# 6.1. Production account
# -----------------------------------------------------------------------------

# Independent nominal identities; do not count algebraic duplicates.
production_check <- bind_rows(
  check_identity(production_account, ngdp, ngdp_mkt + ngdp_nmkt,
                 "Nominal market and non-market GDP", "Production"),
  check_identity(production_account, ngdp_fc, ngdp - ntaximp,
                 "Nominal GDP at factor cost", "Production"),
  check_identity(production_account, ngdp, ngva_tot,
                 "Nominal sectoral GDP", "Production"),
  check_identity(production_account, ngva_sec,
                 ngva_min + ngva_ind + ngva_utl + ngva_con,
                 "Secondary sector decomposition", "Production")
)

# Candidate identities kept outside the core consistency score.
production_diagnostic <- bind_rows(
  check_identity(production_account, ngdp_fc, ngva_tot - ntaximp,
                 "Nominal sectoral GDP at factor cost", "Production diagnostic"),
  check_identity(production_account, ngva_ter,
                 ngva_trd + ngva_trs + ngva_oms + ngdp_nmkt,
                 "Tertiary sector decomposition", "Production diagnostic"),
  check_identity(production_account, rgdp, rgva_tot,
                 "Real GDP = Sum of sectors", "Real production diagnostic"),
  check_identity(production_account, rgdp_fc, rgva_tot,
                 "Real GDP FC = Sum of sectors", "Real production diagnostic"),
  check_identity(production_account, rgdp, rgdp_mkt + rgdp_nmkt,
                 "Real GDP = Market + Non-market", "Real production diagnostic"),
  check_identity(production_account, rgdp_fc, rgdp_mkt + rgdp_nmkt,
                 "Real GDP FC = Market + Non-market", "Real production diagnostic"),
  check_identity(production_account, rgdp, rgdp_fc + rtaximp,
                 "Real GDP and import taxes", "Real production diagnostic")
)

# Reconciliation is by signed residual, not by overwriting source observations.
# These checks establish mechanical closure, not independent data quality.
production_reconciled_check <- bind_rows(
  check_identity(production_account, ngdp, ngva_tot + nprod_er_omi,
                 "Sectoral GDP with residual", "Production closure"),
  check_identity(production_account, ngdp, ngdp_mkt + ngdp_nmkt + nmarket_er_omi,
                 "Market GDP with residual", "Production closure"),
  check_identity(production_account, ngdp, ngdp_fc + ntaximp + nvaluation_er_omi,
                 "GDP valuation with residual", "Production closure"),
  check_identity(production_account, ngva_sec,
                 ngva_min + ngva_ind + ngva_utl + ngva_con + nsec_er_omi,
                 "Secondary sector with residual", "Production closure")
)

production_audit <- production_account |>
  select(country, year, nprod_er_omi, nmarket_er_omi, nvaluation_er_omi,
         nsec_er_omi, nter_er_omi) |>
  pivot_longer(-c(country, year), names_to = "adjustment", values_to = "value") |>
  mutate(treatment = case_when(
    !is.finite(value) ~ "UNAVAILABLE",
    adjustment == "nter_er_omi" ~ "DIAGNOSTIC_ONLY",
    abs(value) <= 1e-8 ~ "NO_ADJUSTMENT",
    TRUE ~ "RESIDUAL_ADDED_SOURCE_PRESERVED"
  ))

production_history <- production_check |>
  mutate(period = if_else(year < 1990, "Before 1990", "1990 onward")) |>
  summarise(n_tested = sum(status %in% c("OK", "INCONSISTENT")),
            n_valid = sum(status == "OK"),
            consistency_rate = 100 * finite_ratio(n_valid, n_tested),
            .by = c(country, identity, period))

production_history_plot <- production_check |>
  ggplot(aes(year, country, fill = status)) +
  geom_tile() + facet_wrap(~ identity, ncol = 1) +
  scale_fill_manual(values = c(OK = "seagreen3", INCONSISTENT = "firebrick",
                               MISSING = "grey85", INVALID = "orange")) +
  labs(title = "Nominal production consistency by year", x = NULL, y = NULL) +
  theme_minimal() + theme(panel.grid = element_blank(), legend.position = "bottom")

# -----------------------------------------------------------------------------
# 6.2. Expenditure account
# -----------------------------------------------------------------------------

expenditure_check <- bind_rows(
  
  # Nominal expenditure-based GDP.
  check_identity(
    expenditure_account,
    ngdp,
    nc + ni + ninv + nexp - nimp,
    "Nominal expenditure GDP",
    "Expenditure"
  ),
  
  # Real expenditure-based GDP.
  check_identity(
    expenditure_account,
    rgdp,
    rc + ri + rinv + rexp - rimp,
    "Real expenditure GDP",
    "Expenditure"
  ),
  
  # Nominal final consumption.
  check_identity(
    expenditure_account,
    nc,
    npc + ngc,
    "Nominal final consumption",
    "Expenditure"
  ),
  
  # Real final consumption.
  check_identity(
    expenditure_account,
    rc,
    rpc + rgc,
    "Real final consumption",
    "Expenditure"
  ),
  
  # Private and public fixed capital formation.
  check_identity(
    expenditure_account,
    ni,
    npi + ngi,
    "Gross fixed capital formation",
    "Expenditure"
  ),
  
  # Total investment including inventories.
  check_identity(
    expenditure_account,
    ninv_tot,
    ni + ninv,
    "Total investment",
    "Expenditure"
  ),
  
  # Implied nominal private consumption excluding statistical discrepancy.
  check_identity(
    expenditure_account,
    npc,
    ngdp - ngc - ni - ninv - nexp + nimp,
    "Nominal private consumption closure",
    "Expenditure"
  ),
  
  # Implied real private consumption excluding statistical discrepancy.
  check_identity(
    expenditure_account,
    rpc,
    rgdp - rgc - ri - rinv - rexp + rimp,
    "Real private consumption closure",
    "Expenditure"
  )
)

# -----------------------------------------------------------------------------
# 6.3. Price account and implicit deflators
# -----------------------------------------------------------------------------

# Preserve the source deflator and validate it independently.
price_check <- check_identity(
  gdp, pgdp, 100 * finite_ratio(ngdp, rgdp),
  "Reported implicit GDP deflator", "Prices (reported)"
)

# Operational prices: positive nominal and real levels for regular aggregates.
# Signed inventory and tax ratios are diagnostic only.
implicit_price <- function(nominal, real, signed = FALSE) {
  p <- 100 * finite_ratio(nominal, real)
  valid <- is.finite(nominal) & is.finite(real) & real != 0
  if (!signed) valid <- valid & nominal > 0 & real > 0
  replace(p, !valid, NA_real_)
}

implicit_deflators <- gdp |>
  transmute(
    country, year,
    pgdp_reported = pgdp,
    pgdp = implicit_price(ngdp, rgdp),
    pgdp_fc = implicit_price(ngdp_fc, rgdp_fc),
    pgdp_mkt = implicit_price(ngdp_mkt, rgdp_mkt),
    pgdp_nmkt = implicit_price(ngdp_nmkt, rgdp_nmkt),
    pgva_pri = implicit_price(ngva_pri, rgva_pri),
    pgva_sec = implicit_price(ngva_sec, rgva_sec),
    pgva_ter = implicit_price(ngva_ter, rgva_ter),
    pc = implicit_price(nc, rc),
    ppc = implicit_price(npc, rpc),
    pgc = implicit_price(ngc, rgc),
    pi = implicit_price(ni, ri),
    pinv = implicit_price(ninv, rinv, signed = TRUE),
    pexp = implicit_price(nexp, rexp),
    pimp = implicit_price(nimp, rimp),
    ptaximp = implicit_price(ntaximp, rtaximp, signed = TRUE)
  ) |>
  mutate(pgdp_calc = pgdp)

operational_price_vars <- c("pgdp", "pgdp_fc", "pgdp_mkt", "pgdp_nmkt", "pgva_pri", "pgva_sec", "pgva_ter", "pc", "ppc", "pgc", "pi", "pexp", "pimp")

implicit_deflators <- implicit_deflators |>
  group_by(country) |>
  arrange(year, .by_group = TRUE) |>
  mutate(
    across(all_of(operational_price_vars),
           ~ if_else(year - lag(year) == 1 & .x > 0 & lag(.x) > 0,
                     100 * finite_ratio(.x - lag(.x), lag(.x)), NA_real_),
           .names = "gr_{.col}")
  ) |>
  ungroup() |>
  arrange(country, year)

price_adjustment_audit <- implicit_deflators |>
  transmute(country, year, reported = pgdp_reported, expected = pgdp,
            adjustment = expected - reported,
            percentage_gap = 100 * finite_ratio(adjustment, reported),
            status = case_when(
              !is.finite(expected) ~ "EXPECTED_UNAVAILABLE",
              !is.finite(reported) ~ "CALCULATED_NO_REPORTED",
              TRUE ~ "CALCULATED_FROM_ACCOUNTS"))

# Reconstruction is an arithmetic check, not independent source validation.
price_reconstruction_data <- gdp |>
  select(-any_of(setdiff(names(implicit_deflators), id_vars))) |>
  left_join(implicit_deflators, by = id_vars, relationship = "one-to-one")

price_reconstruction_check <- bind_rows(
  check_identity(price_reconstruction_data, ngdp, rgdp * pgdp / 100,
                 "Reconstruct ngdp", "Prices (reconstructed)"),
  check_identity(price_reconstruction_data, ngdp_fc, rgdp_fc * pgdp_fc / 100,
                 "Reconstruct ngdp_fc", "Prices (reconstructed)"),
  check_identity(price_reconstruction_data, ngdp_mkt, rgdp_mkt * pgdp_mkt / 100,
                 "Reconstruct ngdp_mkt", "Prices (reconstructed)"),
  check_identity(price_reconstruction_data, ngdp_nmkt, rgdp_nmkt * pgdp_nmkt / 100,
                 "Reconstruct ngdp_nmkt", "Prices (reconstructed)"),
  check_identity(price_reconstruction_data, ngva_pri, rgva_pri * pgva_pri / 100,
                 "Reconstruct ngva_pri", "Prices (reconstructed)"),
  check_identity(price_reconstruction_data, ngva_sec, rgva_sec * pgva_sec / 100,
                 "Reconstruct ngva_sec", "Prices (reconstructed)"),
  check_identity(price_reconstruction_data, ngva_ter, rgva_ter * pgva_ter / 100,
                 "Reconstruct ngva_ter", "Prices (reconstructed)"),
  check_identity(price_reconstruction_data, nc, rc * pc / 100,
                 "Reconstruct nc", "Prices (reconstructed)"),
  check_identity(price_reconstruction_data, npc, rpc * ppc / 100,
                 "Reconstruct npc", "Prices (reconstructed)"),
  check_identity(price_reconstruction_data, ngc, rgc * pgc / 100,
                 "Reconstruct ngc", "Prices (reconstructed)"),
  check_identity(price_reconstruction_data, ni, ri * pi / 100,
                 "Reconstruct ni", "Prices (reconstructed)"),
  check_identity(price_reconstruction_data, nexp, rexp * pexp / 100,
                 "Reconstruct nexp", "Prices (reconstructed)"),
  check_identity(price_reconstruction_data, nimp, rimp * pimp / 100,
                 "Reconstruct nimp", "Prices (reconstructed)")
)

# -----------------------------------------------------------------------------
# 6.4. National income and savings
# -----------------------------------------------------------------------------

income_savings_check <- bind_rows(
  
  # Candidate domestic savings identity: verify source definition of nsav.
  check_identity(
    gdp,
    nsav,
    ngdp - nc,
    "Domestic savings",
    "Income and savings"
  ),
  
  # Savings-investment balance excluding statistical discrepancy.
  check_identity(
    gdp,
    nsav - ninv_tot,
    nexp - nimp,
    "Savings-investment balance",
    "Income and savings"
  )
)

national_income <- gdp |>
  transmute(
    country,
    year,
    ngdp,
    ngnp,
    
    # Implied net primary income from abroad.
    nnpi = ngnp - ngdp
  )

# -----------------------------------------------------------------------------
# 6.5. Derived macroeconomic indicators
# -----------------------------------------------------------------------------

gdp_growth <- gdp |>
  arrange(country, year) |>
  mutate(
    gr_rgdp_calc = if_else(
      year - lag(year) == 1,
      100 * (finite_ratio(rgdp, lag(rgdp)) - 1),
      NA_real_
    ),
    .by = country
  )

derived_check <- bind_rows(
  
  # Real GDP growth.
  check_identity(
    gdp_growth,
    gr_rgdp,
    gr_rgdp_calc,
    "Real GDP growth",
    "Derived indicators",
    abs_tol = 0.1
  ),
  
  # Investment rate.
  check_identity(
    gdp,
    sh_inv,
    100 * finite_ratio(ninv_tot, ngdp),
    "Investment rate",
    "Derived indicators",
    abs_tol = 0.1
  ),
  
  # Domestic savings rate.
  check_identity(
    gdp,
    sh_sav,
    100 * finite_ratio(nsav, ngdp),
    "Domestic savings rate",
    "Derived indicators",
    abs_tol = 0.1
  ),
  
  # Primary sector share.
  check_identity(
    gdp,
    sh_gva_pri,
    100 * finite_ratio(ngva_pri, ngdp),
    "Primary sector share",
    "Derived indicators",
    abs_tol = 0.1
  ),
  
  # Secondary sector share.
  check_identity(
    gdp,
    sh_gva_sec,
    100 * finite_ratio(ngva_sec, ngdp),
    "Secondary sector share",
    "Derived indicators",
    abs_tol = 0.1
  ),
  
  # Tertiary sector share.
  check_identity(
    gdp,
    sh_gva_ter,
    100 * finite_ratio(ngva_ter, ngdp),
    "Tertiary sector share",
    "Derived indicators",
    abs_tol = 0.1
  ),
  
  # Reported shares: candidate adding-up constraint (source definition unverified).
  check_identity(
    gdp,
    sh_gva_pri + sh_gva_sec + sh_gva_ter,
    100,
    "Sectoral shares adding-up constraint",
    "Derived indicators",
    abs_tol = 0.1
  ),
  
  # Public investment rate.
  check_identity(
    gdp,
    sh_ginv,
    100 * finite_ratio(ngi, ngdp),
    "Public investment rate",
    "Derived indicators",
    abs_tol = 0.1
  )
)


# =============================================================================
# 7. CONSOLIDATE VALIDATION RESULTS
# =============================================================================


# -----------------------------------------------------------------------------
# 7.1. Combine accounting checks
# -----------------------------------------------------------------------------

share_diagnostic <- derived_check |>
  filter(identity %in% c("Primary sector share", "Secondary sector share",
                         "Tertiary sector share", "Sectoral shares adding-up constraint"))
derived_check <- derived_check |>
  filter(!identity %in% unique(share_diagnostic$identity))

accounting_check <- bind_rows(
  production_check,
  expenditure_check,
  price_check,
  income_savings_check,
  derived_check
) |>
  arrange(country, account, identity, year)

# -----------------------------------------------------------------------------
# 7.2. Summarize by country and account
# -----------------------------------------------------------------------------

summarise_accounting <- function(data, groups) {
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
      .by = all_of(groups)
    )
}

accounting_summary <- summarise_accounting(
  accounting_check, c("country", "account")
) |>
  arrange(country, account)

accounting_identity_summary <- summarise_accounting(
  accounting_check, c("country", "account", "identity")
) |>
  arrange(country, account, identity)

# -----------------------------------------------------------------------------
# 7.3. Extract inconsistent observations
# -----------------------------------------------------------------------------

inconsistent_obs <- accounting_check |>
  filter(status == "INCONSISTENT") |>
  arrange(desc(abs(percentage_gap)))


# =============================================================================
# 8. VISUALIZE ACCOUNTING CONSISTENCY
# =============================================================================

consistency_plot <- accounting_summary |>
  ggplot(
    aes(
      x = account,
      y = country,
      fill = consistency_rate
    )
  ) +
  geom_tile(colour = "white") +
  geom_text(
    aes(
      label = if_else(
        is.na(consistency_rate),
        "N/A",
        sprintf("%.1f%%", consistency_rate)
      )
    )
  ) +
  scale_fill_gradient2(
    low = "firebrick",
    mid = "khaki",
    high = "darkgreen",
    midpoint = 90,
    limits = c(0, 100),
    na.value = "grey80",
    name = "Consistency (%)"
  ) +
  labs(
    title = "National Accounts Consistency",
    subtitle = "Percentage of tested accounting identities satisfied",
    x = NULL,
    y = NULL
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    panel.grid = element_blank()
  )

print(consistency_plot)


# =============================================================================
# 9. CONSOLIDATE AND EXPORT NATIONAL ACCOUNTS
# =============================================================================

# -----------------------------------------------------------------------------
# 9.1. Assemble the MACMOD country-year panel
# -----------------------------------------------------------------------------
# Preserve reported aggregates; explicitly replace operational price columns.

append_new_variables <- function(data, block) {
  new_vars <- setdiff(names(block), names(data))
  left_join(
    data,
    select(block, all_of(c(id_vars, new_vars))),
    by = id_vars,
    relationship = "one-to-one"
  )
}

income_savings_account <- append_new_variables(income_savings_account, national_income)

gdp <- purrr::reduce(
  list(production_account, expenditure_account,
       national_income, gdp_growth),
  append_new_variables,
  .init = gdp_original
) |>
  select(-any_of(setdiff(names(implicit_deflators), id_vars))) |>
  left_join(implicit_deflators, by = id_vars, relationship = "one-to-one") |>
  arrange(country, year)

stopifnot(!anyDuplicated(gdp[id_vars]), nrow(gdp) == nrow(gdp_original))
stopifnot(identical(gdp$ngdp, gdp_original$ngdp),
          identical(gdp$rgdp, gdp_original$rgdp))

# -----------------------------------------------------------------------------
# 9.2. Export databases
# -----------------------------------------------------------------------------

dir.create(processed_path, recursive = TRUE, showWarnings = FALSE)
dir.create(validation_path, recursive = TRUE, showWarnings = FALSE)

national_accounts_outputs <- list(
  production = production_account,
  expenditure = expenditure_account,
  income_savings = income_savings_account,
  implicit_prices = implicit_deflators,
  national_accounts = gdp
)

national_accounts_paths <- c(
  production = production_accounts_file,
  expenditure = expenditure_accounts_file,
  income_savings = income_accounts_file,
  implicit_prices = implicit_price_file,
  national_accounts = nat_account_file
)

purrr::iwalk(national_accounts_outputs, function(data, name) {
  path <- national_accounts_paths[[name]]
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(data, path)
})

# -----------------------------------------------------------------------------
# 9.3. Export validation workbook and figure
# -----------------------------------------------------------------------------

openxlsx::write.xlsx(
  list(
    Indicator_mapping = nat_account_indicator_mapping,
    Coverage = coverage_check,
    Missing = missing_check,
    Duplicates = duplicate_check,
    Account_summary = accounting_summary,
    Identity_summary = accounting_identity_summary,
    Production = production_check,
    Production_diagnostic = production_diagnostic,
    Production_diag_summary = summarise_accounting(production_diagnostic, c("country", "identity")),
    Production_closure = production_reconciled_check,
    Production_closure_summary = summarise_accounting(production_reconciled_check, c("country", "identity")),
    Production_audit = production_audit,
    Production_history = production_history,
    Expenditure = expenditure_check,
    Prices_reported = price_check,
    Prices_reconstructed = price_reconstruction_check,
    Price_reconstruction_summary = summarise_accounting(price_reconstruction_check, c("country", "identity")),
    Price_adjustment_audit = price_adjustment_audit,
    Income_savings = income_savings_check,
    Derived = derived_check,
    Reported_share_diagnostic = share_diagnostic,
    Inconsistent = inconsistent_obs,
    Implicit_deflators = implicit_deflators,
    National_income = national_income
  ),
  file = file.path(validation_path, "national_accounts_validation.xlsx"),
  overwrite = TRUE
)

ggsave(
  filename = file.path(validation_path, "national_accounts_consistency.png"),
  plot = consistency_plot,
  width = 10,
  height = 6,
  dpi = 300
)

# Export original panel and residual audit separately.
arrow::write_parquet(price_adjustment_audit, file.path(validation_path, "price_adjustment_audit.parquet"))
arrow::write_parquet(gdp_original, file.path(processed_path, "national_accounts_original.parquet"))
arrow::write_parquet(production_audit, file.path(validation_path, "production_adjustment_audit.parquet"))
ggsave(file.path(validation_path, "production_historical_consistency.png"),
       production_history_plot, width = 12, height = 10, dpi = 300)
