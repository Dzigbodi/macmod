# ==============================================================================
# 1. INITIALIZE PROCESSING ENVIRONMENT
# ==============================================================================

rm(list = ls())
gc()

source("./script/00_dependencies.R")
source("./utilities/general_helper.R")
source("./utilities/accounting_helper.R")
source("./input/metadata/country_metadata.R")
source("./input/metadata/gfs_metadata.R")

readRenviron("./setting/general.Renviron")


# ==============================================================================
# 2. CONFIGURATION AND FILE LOCATIONS
# ==============================================================================

raw_path <- read_env_var("raw_path")

gfs_file <- file.path(
  raw_path,
  read_env_var("gfs")
)
validation_path <- read_env_var("validation_path")

processed_path <- read_env_var("processed_path")
nat_account_file <- file.path(processed_path, read_env_var("nat_account"))
# ==============================================================================
# 3. IMPORT AND HARMONIZE GOVERNMENT FINANCE DATA
# ==============================================================================

gfs_long <- read_data(gfs_file) |>
  select(-c(CODE, LIBELLE)) |>
  left_join(
    gfs_indicator_mapping |>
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
# 3.1. Check unmapped observations
# ------------------------------------------------------------------------------

unmapped_check <- gfs_long |>
  filter(is.na(country) | is.na(variable)) |>
  distinct(country_code, indicator_id, country, variable)

if (nrow(unmapped_check) > 0L) {
  stop("Unmapped GFS indicators or countries detected.")
}


# ------------------------------------------------------------------------------
# 3.2. Check duplicate observations
# ------------------------------------------------------------------------------

duplicate_check <- gfs_long |>
  count(country, year, variable) |>
  filter(n > 1L)

if (nrow(duplicate_check) > 0L) {
  stop("Duplicate GFS observations detected.")
}


# ------------------------------------------------------------------------------
# 3.3. Construct country-year panel
# ------------------------------------------------------------------------------

gfs <- gfs_long |>
  select(country, year, variable, value) |>
  pivot_wider(
    names_from = variable,
    values_from = value
  ) |>
  arrange(country, year)



# ==============================================================================
# 4. GOVERNMENT FINANCE ACCOUNTING RECONCILIATION
# ==============================================================================
#
# Description:
#   Reconcile government finance statistics by imposing accounting
#   identities across revenue, expenditure, fiscal balances and financing.
#
# Methodology:
#   1. Preserve the original reported government finance statistics.
#   2. Replace inconsistent aggregates with their reconstructed values
#      when the corresponding accounting decomposition is complete.
#   3. Preserve benchmark aggregates when detailed components are
#      incomplete and calculate residual components.
#   4. Recalculate fiscal balances using reconciled fiscal aggregates.
#   5. Harmonize government financing and calculate the fiscal
#      statistical discrepancy.
#
# ==============================================================================

gfs_raw <- gfs


# ------------------------------------------------------------------------------
# 4.1. Government revenue reconciliation
# ------------------------------------------------------------------------------

gfs <- gfs |>
  mutate(
    
    # Unallocated tax revenue.
    ntaxrev_res = ntaxrev -
      (ntaxrev_dir + ntaxrev_trd + ntaxrev_oth),
    
    # Unallocated non-tax revenue.
    nnontaxrev_res = nnontaxrev -
      (nnontaxrev_stb + nnontaxrev_soc + nnontaxrev_oth),
    
    # Current revenue.
    nrev_cur = correct_accounting(
      nrev_cur,
      ntaxrev + nnontaxrev
    ),
    
    # Total revenue excluding grants.
    nrev = correct_accounting(
      nrev,
      nrev_cur + nrev_cap
    ),
    
    # Total grants.
    ngrt = correct_accounting(
      ngrt,
      ngrt_cur + ngrt_cap
    ),
    
    # Total revenue including grants.
    nrev_grt = correct_accounting(
      nrev_grt,
      nrev + ngrt
    )
  )


# ------------------------------------------------------------------------------
# 4.2. Government expenditure reconciliation
# ------------------------------------------------------------------------------

gfs <- gfs |>
  mutate(
    
    # Total public debt interest.
    nint = correct_accounting(
      nint,
      nint_dom + nint_ext
    ),
    
    # Unallocated current expenditure.
    ngexp_cur_res = ngexp_cur -
      (ngexp_wage + ngexp_trf + ngexp_coth + nint),
    
    # Total capital expenditure.
    ngexp_cap = correct_accounting(
      ngexp_cap,
      ngexp_cap_dom + ngexp_cap_ext
    ),
    
    # Total government expenditure.
    ngexp = correct_accounting(
      ngexp,
      ngexp_cur + ngexp_cap + ngexp_oth
    ),
    
    # Total expenditure and net lending.
    ngexp_nlend = correct_accounting(
      ngexp_nlend,
      ngexp + nnlend
    )
  )


# ------------------------------------------------------------------------------
# 4.3. Fiscal balance reconciliation
# ------------------------------------------------------------------------------

gfs <- gfs |>
  mutate(
    
    # Current fiscal balance.
    nbal_cur = correct_accounting(
      nbal_cur,
      nrev_cur - ngexp_cur
    ),
    
    # Overall fiscal balance excluding grants.
    nbal_exgrt = correct_accounting(
      nbal_exgrt,
      nrev - ngexp_nlend
    ),
    
    # Overall fiscal balance including grants.
    nbal_ingrt = correct_accounting(
      nbal_ingrt,
      nrev_grt - ngexp_nlend
    ),
    
    # Current primary balance.
    npbal_cur = correct_accounting(
      npbal_cur,
      nbal_cur + nint
    ),
    
    # Primary balance excluding grants.
    npbal_exgrt = correct_accounting(
      npbal_exgrt,
      nbal_exgrt + nint
    ),
    
    # Basic primary balance.
    npbal_base = correct_accounting(
      npbal_base,
      nbal_base + nint
    ),
    
    # Residual adjustment between commitment and cash balances.
    nbal_cash_res = nbal_cash -
      (nbal_ingrt + narr_chg)
  )


# ------------------------------------------------------------------------------
# 4.4. Government financing reconciliation
# ------------------------------------------------------------------------------

gfs <- gfs |>
  mutate(
    
    # External loan disbursements.
    nfin_ext_draw = correct_accounting(
      nfin_ext_draw,
      nfin_ext_proj + nfin_ext_prog
    ),
    
    # Unallocated banking sector financing.
    nfin_dom_bank_res = nfin_dom_bank -
      (nfin_dom_cb + nfin_dom_com),
    
    # Unallocated non-bank financing.
    nfin_dom_nbank_res = nfin_dom_nbank -
      (nfin_dom_priv + nfin_dom_noth),
    
    # Unallocated domestic financing.
    nfin_dom_res = nfin_dom -
      (nfin_dom_bank + nfin_dom_nbank),
    
    # Total government financing.
    nfin = correct_accounting(
      nfin,
      nfin_dom + nfin_ext
    )
  )


# ------------------------------------------------------------------------------
# 4.5. Fiscal closure and statistical discrepancy
# ------------------------------------------------------------------------------

gfs <- gfs |>
  mutate(
    
    # Recalculate the fiscal statistical discrepancy.
    # Preserve the reported discrepancy when the required
    # accounting components are unavailable.
    ngfs_er_omi = if_else(
      is.finite(nbal_cash) & is.finite(nfin),
      -nbal_cash - nfin,
      ngfs_er_omi
    )
  )


# ==============================================================================
# 5. RECALCULATE DERIVED FISCAL INDICATORS
# ==============================================================================

# ------------------------------------------------------------------------------
# 5.1. Load nominal GDP from the national accounts
# ------------------------------------------------------------------------------

gdp <- read_parquet(nat_account_file) |>
  select(country, year, ngdp)


# ------------------------------------------------------------------------------
# 5.2. Recalculate fiscal ratios
# ------------------------------------------------------------------------------

gfs <- gfs |>
  left_join(
    gdp,
    by = join_by(country, year),
    relationship = "one-to-one"
  ) |>
  mutate(
    
    # Overall fiscal balance excluding grants (% of GDP).
    sh_bal_exgrt = correct_accounting(
      sh_bal_exgrt,
      100 * share_rate(nbal_exgrt, ngdp)
    ),
    
    # Overall fiscal balance including grants (% of GDP).
    sh_bal_ingrt = correct_accounting(
      sh_bal_ingrt,
      100 * share_rate(nbal_ingrt, ngdp)
    ),
    
    # Tax revenue (% of GDP).
    sh_taxrev = correct_accounting(
      sh_taxrev,
      100 * share_rate(ntaxrev, ngdp)
    ),
    
    # Current expenditure (% of GDP).
    sh_gexp_cur = correct_accounting(
      sh_gexp_cur,
      100 * share_rate(ngexp_cur, ngdp)
    ),
    
    # Basic primary balance (% of tax revenue).
    sh_pbal_base_tax = correct_accounting(
      sh_pbal_base_tax,
      100 * share_rate(npbal_base, ntaxrev)
    )
  ) |>
  select(-ngdp)



# ==============================================================================
# 6. ACCOUNTING ADJUSTMENT REPORT
# ==============================================================================

# ------------------------------------------------------------------------------
# 6.1. Identify variables common to both databases
# ------------------------------------------------------------------------------

common_vars <- intersect(
  names(gfs_raw),
  names(gfs)
) |>
  setdiff(c("country", "year"))


# ------------------------------------------------------------------------------
# 6.2. Compare original and reconciled observations
# ------------------------------------------------------------------------------

gfs_adjustment_report <- gfs_raw |>
  select(country, year, all_of(common_vars)) |>
  pivot_longer(
    cols = all_of(common_vars),
    names_to = "variable",
    values_to = "observed"
  ) |>
  left_join(
    gfs |>
      select(country, year, all_of(common_vars)) |>
      pivot_longer(
        cols = all_of(common_vars),
        names_to = "variable",
        values_to = "corrected"
      ),
    by = join_by(country, year, variable),
    relationship = "one-to-one"
  ) |>
  mutate(
    
    # Absolute adjustment.
    adjustment = corrected - observed,
    
    # Relative adjustment.
    relative_adjustment = share_rate(
      adjustment,
      pmax(abs(observed), abs(corrected))
    ),
    
    # Percentage adjustment.
    percentage_adjustment = 100 * relative_adjustment,
    
    # Adjustment classification.
    adjustment_type = case_when(
      
      is.na(observed) & !is.na(corrected) ~
        "IMPUTATION",
      
      !is.na(observed) & is.na(corrected) ~
        "REMOVED",
      
      near(observed, corrected, tol = 1e-8) ~
        "UNCHANGED",
      
      is.finite(observed) &
        is.finite(corrected) &
        sign(observed) != sign(corrected) &
        near(abs(observed), abs(corrected), tol = 1e-8) ~
        "SIGN_CORRECTION",
      
      is.finite(observed) & is.finite(corrected) ~
        "ACCOUNTING_CORRECTION",
      
      TRUE ~ "NOT_COMPARABLE"
    )
  ) |>
  filter(
    !adjustment_type %in% c(
      "UNCHANGED",
      "NOT_COMPARABLE"
    )
  ) |>
  arrange(country, variable, year)


# ------------------------------------------------------------------------------
# 6.3. Summarize accounting adjustments
# ------------------------------------------------------------------------------

gfs_adjustment_summary <- gfs_adjustment_report |>
  summarise(
    
    n_adjusted = n(),
    
    n_sign_corrected = sum(
      adjustment_type == "SIGN_CORRECTION"
    ),
    
    n_accounting_corrected = sum(
      adjustment_type == "ACCOUNTING_CORRECTION"
    ),
    
    mean_abs_adjustment = mean(
      abs(adjustment),
      na.rm = TRUE
    ),
    
    max_abs_adjustment = max(
      abs(adjustment),
      na.rm = TRUE
    ),
    
    .by = c(country, variable)
  ) |>
  arrange(country, desc(n_adjusted))

# ==============================================================================
# 7. CONSTRUCT INDIVIDUAL GOVERNMENT FINANCE ACCOUNTS
# ==============================================================================

# ------------------------------------------------------------------------------
# 7.1. Extend the account variable definitions
# ------------------------------------------------------------------------------

gfs_accounts_vars$revenue <- union(
  gfs_accounts_vars$revenue,
  c(
    "ntaxrev_res",
    "nnontaxrev_res"
  )
)

gfs_accounts_vars$expenditure <- union(
  gfs_accounts_vars$expenditure,
  "ngexp_cur_res"
)

gfs_accounts_vars$balance <- union(
  gfs_accounts_vars$balance,
  "nbal_cash_res"
)

gfs_accounts_vars$financing <- union(
  gfs_accounts_vars$financing,
  c(
    "nfin_dom_bank_res",
    "nfin_dom_nbank_res",
    "nfin_dom_res"
  )
)


# ------------------------------------------------------------------------------
# 7.2. Construct government finance accounts
# ------------------------------------------------------------------------------

gfs_accounts <- purrr::map(
  gfs_accounts_vars,
  \(vars) gfs |>
    select(all_of(c(id_vars, vars)))
)


# ------------------------------------------------------------------------------
# 7.3. Extract individual accounts
# ------------------------------------------------------------------------------

revenue_account      <- gfs_accounts$revenue
expenditure_account  <- gfs_accounts$expenditure
balance_account      <- gfs_accounts$balance
financing_account    <- gfs_accounts$financing
discrepancy_account  <- gfs_accounts$discrepancy
derived_indicators   <- gfs_accounts$derived

# ==============================================================================
# 8. EXPORT RECONCILIATION RESULTS
# ==============================================================================

dir.create(
  validation_path,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  processed_path,
  recursive = TRUE,
  showWarnings = FALSE
)


# ------------------------------------------------------------------------------
# 8.1. Export accounting adjustment reports
# ------------------------------------------------------------------------------

openxlsx::write.xlsx(
  list(
    Adjustment_summary = gfs_adjustment_summary,
    Adjustment_details = gfs_adjustment_report
  ),
  file = file.path(
    validation_path,
    "gfs_accounting_adjustments.xlsx"
  ),
  overwrite = TRUE
)


# ------------------------------------------------------------------------------
# 8.2. Export original and reconciled government finance data
# ------------------------------------------------------------------------------

arrow::write_parquet(
  gfs_raw,
  file.path(processed_path, "gfs_raw.parquet")
)

arrow::write_parquet(
  gfs,
  file.path(processed_path, "gfs_reconciled.parquet")
)


arrow::write_parquet(
  revenue_account,
  file.path(processed_path, "revenue_account.parquet")
)

arrow::write_parquet(
  expenditure_account,
  file.path(processed_path, "gov_expenditure_account.parquet")
)