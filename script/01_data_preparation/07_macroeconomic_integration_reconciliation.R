# ==============================================================================
# MACMOD
# 07. MACROECONOMIC INTEGRATION AND RECONCILIATION
# ==============================================================================
#
# Objective:
#   Integrate the national accounts, government finance statistics,
#   balance of payments and monetary survey into a unified country-year
#   macroeconomic database.
#
# Methodology:
#   1. Load reconciled macroeconomic accounts.
#   2. Validate country-year identifiers.
#   3. Harmonize variable names; verify monetary units upstream.
#   4. Integrate the macroeconomic blocks.
#   5. Construct cross-account accounting bridges.
#   6. Assess cross-account consistency.
#   7. Export the integrated macroeconomic database.
# ==============================================================================

rm(list = ls())
gc()

source("./script/00_dependencies.R")
source("./utilities/general_helper.R")
source("./utilities/accounting_helper.R")
source("./input/metadata/country_metadata.R")

readRenviron("./setting/general.Renviron")


# ==============================================================================
# 2. PROCESSING PARAMETERS
# ==============================================================================

processed_path <- read_env_var("processed_path")
validation_path <- read_env_var("validation_path")

dir.create(
  validation_path,
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------------------------
# Input files
# ------------------------------------------------------------------------------

nat_account_file <- file.path(
  processed_path,
  read_env_var("nat_account")
)

gfs_file <- file.path(
  processed_path,
  "gfs_reconciled.parquet"
)

bop_file <- file.path(
  processed_path,
  "bop6.parquet"
)

monetary_file <- file.path(
  processed_path,
  "monetary_harmonized.parquet"
)

# ------------------------------------------------------------------------------
# Output files
# ------------------------------------------------------------------------------

macro_file <- file.path(
  processed_path,
  "macroeconomic_accounts.parquet"
)

macro_reconciled_file <- file.path(processed_path, "macroeconomic_reconciled.parquet")
macro_parameters_file <- file.path(processed_path, "macroeconomic_bridge_parameters.parquet")
calibration_length <- 5L
estimation_start <- 1990L
robustness_start <- 2000L
min_calibration_obs <- 3L

# Local helpers: keep reconciliation independent of optional helper definitions.
finite_ratio <- function(x, y) {
  z <- x / y
  replace(z, !is.finite(z), NA_real_)
}
positive_ratio <- function(x, y) {
  if_else(is.finite(x) & is.finite(y) & x > 0 & y > 0,
          finite_ratio(x, y), NA_real_)
}
finite_stat <- function(x, fun) {
  x <- x[is.finite(x)]
  if (length(x)) fun(x) else NA_real_
}

macro_validation_file <- file.path(
  validation_path,
  "macroeconomic_integration_validation.xlsx"
)


# ==============================================================================
# 3. LOAD MACROECONOMIC ACCOUNTS
# ==============================================================================

national_accounts <- read_parquet(nat_account_file)

government_finance <- read_parquet(gfs_file)

balance_of_payments <- read_parquet(bop_file)

monetary_survey <- read_parquet(monetary_file)

# ==============================================================================
# 4. VALIDATE MACROECONOMIC PANEL STRUCTURE
# ==============================================================================

id_vars <- c("country", "year")

macro_accounts <- list(
  national_accounts = national_accounts,
  government_finance = government_finance,
  balance_of_payments = balance_of_payments,
  monetary_survey = monetary_survey
)

validate_panel <- function(data, account) {
  
  if (!all(id_vars %in% names(data))) {
    stop(
      "Missing country-year identifiers in: ",
      account
    )
  }
  
  if (anyNA(data[id_vars])) {
    stop(
      "Missing country-year identifiers in: ",
      account
    )
  }
  
  duplicates <- data |>
    count(country, year) |>
    filter(n > 1)
  
  if (nrow(duplicates) > 0) {
    print(duplicates)
    
    stop(
      "Duplicated country-year observations in: ",
      account
    )
  }
  
  invisible(TRUE)
}

iwalk(macro_accounts, validate_panel)


# ==============================================================================
# 5. IDENTIFY OVERLAPPING VARIABLES
# ==============================================================================

variable_inventory <- imap_dfr(
  macro_accounts,
  \(data, account) {
    tibble(
      account = account,
      variable = setdiff(names(data), id_vars)
    )
  }
)

overlapping_variables <- variable_inventory |>
  group_by(variable) |>
  filter(n_distinct(account) > 1) |>
  ungroup() |>
  arrange(variable, account)

print(overlapping_variables, n = Inf)

# ------------------------------------------------------------------------------
# Rename overlapping variables outside the national accounts
# ------------------------------------------------------------------------------

account_suffix <- c(
  national_accounts   = "na",
  government_finance  = "gfs",
  balance_of_payments = "bop",
  monetary_survey     = "mon"
)

macro_accounts <- imap(
  macro_accounts,
  \(data, account) {
    
    # Preserve national accounts variable names.
    if (account == "national_accounts") {
      return(data)
    }
    
    # Identify overlapping variables, excluding panel identifiers.
    duplicate_vars <- intersect(
      setdiff(names(data), id_vars),
      overlapping_variables$variable
    )
    
    # Append account-specific suffixes.
    data |>
      rename_with(
        \(x) paste0(
          x, "_", account_suffix[[account]],
          recycle0 = TRUE
        ),
        all_of(duplicate_vars)
      )
  }
)

# ==============================================================================
# 6. INTEGRATE MACROECONOMIC ACCOUNTS
# ==============================================================================

macro_accounts <- imap(
  macro_accounts,
  \(data, account) {
    data |>
      mutate(
        !!paste0("available_", account) := TRUE
      )
  }
)

# Ensure suffixes did not introduce new collisions.
remaining_names <- unlist(map(macro_accounts, \(x) setdiff(names(x), id_vars)),
                          use.names = FALSE)
if (anyDuplicated(remaining_names)) {
  stop("Overlapping names after renaming: ",
       paste(unique(remaining_names[duplicated(remaining_names)]), collapse = ", "))
}

macro_data <- macro_accounts |>
  reduce(
    \(x, y) full_join(
      x,
      y,
      by = id_vars,
      relationship = "one-to-one"
    )
  ) |>
  mutate(
    across(
      starts_with("available_"),
      \(x) replace_na(x, FALSE)
    )
  ) |>
  arrange(country, year)

# ==============================================================================
# 7. MACROECONOMIC ACCOUNT COVERAGE
# ==============================================================================

macro_coverage <- macro_data |>
  select(
    country,
    year,
    starts_with("available_")
  ) |>
  mutate(
    n_accounts = rowSums(
      pick(starts_with("available_"))
    ),
    
    all_accounts_available = n_accounts == 4
  )

macro_coverage_summary <- macro_coverage |>
  summarise(
    first_year = min(year),
    last_year = max(year),
    
    n_years = n(),
    
    n_complete_accounts = sum(
      all_accounts_available
    ),
    
    coverage_rate = 100 * mean(
      all_accounts_available
    ),
    
    .by = country
  )

print(macro_coverage_summary)


macro_coverage_plot <- macro_coverage |>
  ggplot(
    aes(
      x = year,
      y = country,
      fill = factor(n_accounts)
    )
  ) +
  geom_tile() +
  scale_fill_viridis_d() +
  labs(
    title = "Macroeconomic Accounts Coverage",
    subtitle = "Joint availability of the four source datasets",
    x = NULL,
    y = NULL,
    fill = "Accounts"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    legend.position = "bottom"
  )

print(macro_coverage_plot)

# Preserve integrated observations before deriving reconciliation variables.
macro_original <- macro_data


# Explicit source lookup prevents ambiguity when names overlap.
source_name <- function(account, variable) {
  if (account != "national_accounts" &&
      variable %in% overlapping_variables$variable) {
    paste0(variable, "_", account_suffix[[account]])
  } else variable
}
get_source <- function(account, variable) {
  nm <- source_name(account, variable)
  if (!variable %in% variable_inventory$variable[variable_inventory$account == account])
    stop("Missing source variable: ", account, "/", variable)
  macro_original[[nm]]
}
# Configure only after checking source definitions and units.
bop_goods_positive_from <- 2010L
bop_goods_positive_to <- 2023L
bop_services_sign <- -1
bank_bridge_confirmed <- FALSE # TRUE if bank financing excludes central bank
nfa_bridge_confirmed <- FALSE # TRUE if BOP dnfa and monetary NFA are comparable
stopifnot(bop_goods_positive_from <= bop_goods_positive_to)

# Source-specific aliases for variables potentially renamed during integration.
for (v in c("nrev", "ngrt", "ngexp_nlend", "ngexp_cap", "nbal_cash",
            "nfin_dom", "nfin_ext", "nfin_dom_cb", "nfin_dom_bank",
            "ntaxrev", "nnontaxrev", "ngexp", "nbal_ingrt")) {
  macro_data[[paste0("src_gfs_", v)]] <- get_source("government_finance", v)
}
for (v in c("nx_goods", "nx_serv", "nm_goods", "nm_serv", "npi_bop",
            "nsi_bop", "nca", "dnfa", "nbal_goods", "nbal_serv", "nbal_gs")) {
  macro_data[[paste0("src_bop_", v)]] <- get_source("balance_of_payments", v)
}
for (v in c("nfa", "ncg", "ncos", "nm2")) {
  macro_data[[paste0("src_mon_", v)]] <- get_source("monetary_survey", v)
}




# ==============================================================================
# 8. NATIONAL ACCOUNTS RECONCILIATION
# ==============================================================================
macro_data <- macro_data |>
  mutate(
    ngva_tot_calc = ngva_pri + ngva_sec + ngva_ter,
    nprod_gap = ngdp - ngva_tot_calc,
    npc_expected = ngdp - ngc - ni - ninv - nexp + nimp,
    rpc_expected = rgdp - rgc - ri - rinv - rexp + rimp,
    nc_expected = npc_expected + ngc,
    rc_expected = rpc_expected + rgc,
    nexp_er_omi = npc_expected - npc,
    rexp_er_omi = rpc_expected - rpc,
    ncons_er_omi = nc - npc - ngc,
    ppc_expected = 100 * positive_ratio(npc_expected, rpc_expected),
    nsav_domestic = ngdp - nc,
    ninv_tot_expected = ni + ninv
  )

# ==============================================================================
# 9. GOVERNMENT FINANCE RECONCILIATION
# ==============================================================================
macro_data <- macro_data |>
  mutate(
    nrev_grt_expected = src_gfs_nrev + src_gfs_ngrt,
    nbal_ingrt_expected = nrev_grt_expected - src_gfs_ngexp_nlend,
    nfin_expected = src_gfs_nfin_dom + src_gfs_nfin_ext,
    nfin_dom_expected = -src_gfs_nbal_cash - src_gfs_nfin_ext,
    ngfs_er_omi_expected = -src_gfs_nbal_cash - nfin_expected,
    adj_ginv = ngi - src_gfs_ngexp_cap,
    theta_ginv = positive_ratio(ngi, src_gfs_ngexp_cap),
    sh_taxrev_gdp = 100 * finite_ratio(src_gfs_ntaxrev, ngdp),
    sh_nontaxrev_gdp = 100 * finite_ratio(src_gfs_nnontaxrev, ngdp),
    sh_gexp_gdp = 100 * finite_ratio(src_gfs_ngexp, ngdp),
    sh_gexp_cap_gdp = 100 * finite_ratio(src_gfs_ngexp_cap, ngdp),
    sh_fiscal_balance = 100 * finite_ratio(src_gfs_nbal_ingrt, ngdp)
  )

# ==============================================================================
# 10. EXTERNAL SECTOR RECONCILIATION
# ==============================================================================
macro_data <- macro_data |>
  mutate(
    ntb_na = nexp - nimp,
    # Observed WAEMU goods convention: positive in 2010-2023 only.
    # Revalidate this rule for new countries or revised source vintages.
    # Services are signed debits throughout the observed sample.
    bop_goods_sign = if_else(between(year, bop_goods_positive_from,
                                     bop_goods_positive_to), 1, -1),
    nx_goods_std = src_bop_nx_goods,
    nx_serv_std = src_bop_nx_serv,
    nm_goods_std = bop_goods_sign * src_bop_nm_goods,
    nm_serv_std = bop_services_sign * src_bop_nm_serv,
    ntb_goods = nx_goods_std - nm_goods_std,
    ntb_serv = nx_serv_std - nm_serv_std,
    nx_bop = nx_goods_std + nx_serv_std,
    nm_bop = nm_goods_std + nm_serv_std,
    ntb_bop = ntb_goods + ntb_serv,
    nbop_goods_er_omi = src_bop_nbal_goods - ntb_goods,
    nbop_serv_er_omi = src_bop_nbal_serv - ntb_serv,
    nbop_trade_er_omi = src_bop_nbal_gs - ntb_bop,
    adj_exp = nx_bop - nexp,
    adj_imp = nm_bop - nimp,
    adj_tb = ntb_bop - ntb_na,
    theta_exp = positive_ratio(nx_bop, nexp),
    theta_imp = if_else(nm_goods_std >= 0 & nm_serv_std >= 0 & nimp > 0,
                        positive_ratio(nm_bop, nimp), NA_real_),
    ngni_expected = ngdp + src_bop_npi_bop,
    ngndi = ngni_expected + src_bop_nsi_bop,
    nsav_national = ngndi - nc,
    nsav_inv = nsav_national - ninv_tot_expected,
    nca_expected = ntb_bop + src_bop_npi_bop + src_bop_nsi_bop,
    nbop_ca_er_omi = src_bop_nca - nca_expected,
    adj_ca = src_bop_nca - nsav_inv,
    adj_ca_expected = adj_tb - nexp_er_omi + ncons_er_omi + nbop_ca_er_omi,
    sh_ca_gdp = 100 * finite_ratio(src_bop_nca, ngdp),
    sh_national_sav = 100 * finite_ratio(nsav_national, ngdp)
  )

# ------------------------------------------------------------------------------
# 10.1. Import sign audit and independent BOP accounting checks
# ------------------------------------------------------------------------------
import_status <- function(raw, standardized) {
  case_when(
    !is.finite(raw) | !is.finite(standardized) ~ "MISSING_OR_INVALID",
    standardized < 0 ~ "UNEXPECTED_SIGN",
    standardized == 0 ~ "ZERO",
    TRUE ~ "OK"
  )
}

bop_import_audit <- macro_data |>
  transmute(country, year, ngdp, nimp,
            period = case_when(year < bop_goods_positive_from ~ "Before 2010",
                               year <= bop_goods_positive_to ~ "2010-2023",
                               TRUE ~ "2024 onward"),
            bop_goods_sign, services_sign = bop_services_sign,
            src_bop_nm_goods, src_bop_nm_serv, nm_goods_std, nm_serv_std, nm_bop,
            goods_status = import_status(src_bop_nm_goods, nm_goods_std),
            services_status = import_status(src_bop_nm_serv, nm_serv_std),
            na_import_status = import_status(nimp, nimp),
            goods_gap_original = src_bop_nbal_goods - (src_bop_nx_goods - src_bop_nm_goods),
            goods_gap_reversed = src_bop_nbal_goods - (src_bop_nx_goods + src_bop_nm_goods),
            services_gap_original = src_bop_nbal_serv - (src_bop_nx_serv - src_bop_nm_serv),
            services_gap_reversed = src_bop_nbal_serv - (src_bop_nx_serv + src_bop_nm_serv),
            nbop_goods_er_omi, nbop_serv_er_omi, nbop_trade_er_omi, nbop_ca_er_omi,
            adj_exp, adj_imp, adj_tb,
            across(c(nbop_goods_er_omi, nbop_serv_er_omi, nbop_trade_er_omi,
                     nbop_ca_er_omi, adj_exp, adj_imp, adj_tb),
                   \(x) 100 * finite_ratio(x, ngdp), .names = "sh_{.col}"))

bop_import_summary <- bop_import_audit |>
  summarise(
    n_goods = sum(is.finite(src_bop_nm_goods)),
    n_goods_positive = sum(is.finite(src_bop_nm_goods) & src_bop_nm_goods > 0),
    n_goods_negative = sum(is.finite(src_bop_nm_goods) & src_bop_nm_goods < 0),
    n_goods_unexpected = sum(goods_status == "UNEXPECTED_SIGN"),
    n_services = sum(is.finite(src_bop_nm_serv)),
    n_services_positive = sum(is.finite(src_bop_nm_serv) & src_bop_nm_serv > 0),
    n_services_negative = sum(is.finite(src_bop_nm_serv) & src_bop_nm_serv < 0),
    n_services_unexpected = sum(services_status == "UNEXPECTED_SIGN"),
    n_na_unexpected = sum(na_import_status == "UNEXPECTED_SIGN"),
    across(starts_with("sh_"), \(x) finite_stat(abs(x), mean), .names = "mean_abs_{.col}"),
    .by = c(country, period))

bop_checks <- bind_rows(
  check_identity(macro_data, src_bop_nbal_goods, ntb_goods,
                 "Goods balance", "Balance of payments"),
  check_identity(macro_data, src_bop_nbal_serv, ntb_serv,
                 "Services balance", "Balance of payments"),
  check_identity(macro_data, src_bop_nbal_gs, ntb_bop,
                 "Goods and services from flows", "Balance of payments"),
  check_identity(macro_data, src_bop_nbal_gs, src_bop_nbal_goods + src_bop_nbal_serv,
                 "Reported trade balances", "Balance of payments"),
  check_identity(macro_data, src_bop_nca, nca_expected,
                 "Current account from flows", "Balance of payments"),
  check_identity(macro_data, src_bop_nca,
                 src_bop_nbal_gs + src_bop_npi_bop + src_bop_nsi_bop,
                 "Current account from reported trade balance", "Balance of payments")
)
bop_check_summary <- bop_checks |>
  summarise(n_ok = sum(status == "OK"),
            n_inconsistent = sum(status == "INCONSISTENT"),
            n_missing = sum(status == "MISSING"),
            n_invalid = sum(status == "INVALID"),
            n_obs = n(), .by = c(country, identity)) |>
  mutate(consistency_rate = 100 * finite_ratio(n_ok, n_ok + n_inconsistent),
         coverage_rate = 100 * finite_ratio(n_ok + n_inconsistent, n_obs))
print(bop_import_summary, n = Inf)
print(bop_check_summary, n = Inf)

# ==============================================================================
# 11. MONETARY RECONCILIATION
# ==============================================================================
macro_data <- macro_data |>
  group_by(country) |>
  arrange(year, .by_group = TRUE) |>
  mutate(
    ndc_expected = src_mon_ncg + src_mon_ncos,
    noin_expected = src_mon_nm2 - src_mon_nfa - ndc_expected,
    consecutive = year - lag(year) == 1L,
    dnfa_mon = if_else(consecutive, src_mon_nfa - lag(src_mon_nfa), NA_real_),
    dncg = if_else(consecutive, src_mon_ncg - lag(src_mon_ncg), NA_real_),
    dcos = if_else(consecutive, src_mon_ncos - lag(src_mon_ncos), NA_real_),
    dm2 = if_else(consecutive, src_mon_nm2 - lag(src_mon_nm2), NA_real_),
    nfin_bank_total = src_gfs_nfin_dom_cb + src_gfs_nfin_dom_bank,
    adj_ncg = dncg - nfin_bank_total,
    adj_nfa = dnfa_mon - src_bop_dnfa,
    velocity = positive_ratio(ngdp, src_mon_nm2)
  ) |>
  ungroup() |>
  select(-consecutive)

# ==============================================================================
# 12. BRIDGE DIAGNOSTICS AND CALIBRATION
# ==============================================================================
# All newly derived sh_ variables are percentages, theta_ are ratios.
bridge_vars <- c("nprod_gap", "nexp_er_omi", "ncons_er_omi",
                 "ngfs_er_omi_expected", "adj_ginv", "adj_exp", "adj_imp",
                 "adj_tb", "nbop_goods_er_omi", "nbop_serv_er_omi", "nbop_trade_er_omi",
                 "nbop_ca_er_omi", "adj_ca", "adj_ncg", "adj_nfa",
                 "noin_expected")
macro_data <- macro_data |>
  mutate(across(all_of(bridge_vars), \(x) 100 * finite_ratio(x, ngdp),
                .names = "sh_{.col}"))
macro_bridge_diagnostic <- macro_data |>
  select(country, year, ngdp, all_of(bridge_vars)) |>
  pivot_longer(all_of(bridge_vars), names_to = "bridge", values_to = "adjustment") |>
  mutate(share_gdp = 100 * finite_ratio(adjustment, ngdp),
         category = case_when(
           bridge == "noin_expected" ~ "Balance-sheet component",
           bridge %in% c("adj_ncg", "adj_nfa") ~ "Stock-flow adjustment",
           bridge %in% c("adj_ginv", "adj_exp", "adj_imp", "adj_tb", "adj_ca") ~ "Economic bridge",
           TRUE ~ "Accounting discrepancy"),
         definition_confirmed = case_when(
           bridge == "adj_ncg" ~ bank_bridge_confirmed,
           bridge == "adj_nfa" ~ nfa_bridge_confirmed,
           TRUE ~ TRUE))
macro_bridge_summary <- macro_bridge_diagnostic |>
  summarise(n_obs = n(), n_valid = sum(is.finite(share_gdp)),
            mean_gap = finite_stat(share_gdp, mean),
            mean_abs_gap = finite_stat(abs(share_gdp), mean),
            median_abs_gap = finite_stat(abs(share_gdp), median),
            max_abs_gap = finite_stat(abs(share_gdp), max),
            .by = c(country, bridge, category, definition_confirmed))

# ------------------------------------------------------------------------------
# 12.1. Historical reconciliation and investment coverage
# ------------------------------------------------------------------------------
historical_period <- function(year) {
  factor(case_when(year < 1990L ~ "Before 1990",
                   year < 2010L ~ "1990-2009",
                   year < 2020L ~ "2010-2019",
                   TRUE ~ "2020 onward"),
         levels = c("Before 1990", "1990-2009", "2010-2019", "2020 onward"))
}
reconciliation_period_summary <- macro_bridge_diagnostic |>
  mutate(period = historical_period(year)) |>
  summarise(n_obs = n(), n_valid = sum(is.finite(share_gdp)),
            mean_gap = finite_stat(share_gdp, mean),
            mean_abs_gap = finite_stat(abs(share_gdp), mean),
            median_abs_gap = finite_stat(abs(share_gdp), median),
            .by = c(country, period, bridge, category, definition_confirmed))

government_investment_coverage <- macro_data |>
  mutate(period = historical_period(year)) |>
  summarise(n_obs = n(), n_ngi = sum(is.finite(ngi)),
            n_npi = sum(is.finite(npi)), n_ni = sum(is.finite(ni)),
            n_gfs_cap = sum(is.finite(src_gfs_ngexp_cap)),
            n_overlap = sum(is.finite(ngi) & is.finite(src_gfs_ngexp_cap)),
            n_ratio = sum(is.finite(theta_ginv)),
            .by = c(country, period))

# Historical investment bridge candidate: latest five calendar years with
# usable overlap, separately from the common macroeconomic benchmark.
ginv_bridge_candidates <- macro_data |>
  filter(is.finite(theta_ginv), year >= estimation_start) |>
  mutate(last_overlap = max(year), .by = country) |>
  filter(year > last_overlap - calibration_length) |>
  summarise(n_overlap = n(), first_overlap = min(year),
            last_overlap = max(year),
            theta_ginv_candidate = median(theta_ginv),
            .by = country)
ginv_bridge_candidates <- macro_data |>
  distinct(country) |>
  left_join(ginv_bridge_candidates, by = "country", relationship = "one-to-one") |>
  mutate(n_overlap = coalesce(n_overlap, 0L),
         status = if_else(n_overlap >= min_calibration_obs,
                          "HISTORICAL_CANDIDATE", "INSUFFICIENT"))

# Candidate investment reconstruction only; do not overwrite observed data.
# Prefer the observed complementary component to a historical fiscal bridge.
macro_data <- macro_data |>
  left_join(ginv_bridge_candidates |>
              select(country, theta_ginv_candidate, ginv_bridge_status = status),
            by = "country", relationship = "many-to-one") |>
  mutate(
    ngi_candidate = case_when(
      is.finite(ngi) ~ ngi,
      is.finite(ni) & is.finite(npi) & npi >= 0 & ni >= npi ~ ni - npi,
      !is.finite(npi) & is.finite(ni) & ni >= 0 &
        ginv_bridge_status == "HISTORICAL_CANDIDATE" &
        is.finite(src_gfs_ngexp_cap) & src_gfs_ngexp_cap >= 0 &
        theta_ginv_candidate * src_gfs_ngexp_cap <= ni ~
        theta_ginv_candidate * src_gfs_ngexp_cap,
      TRUE ~ NA_real_),
    ngi_candidate_source = case_when(
      is.finite(ngi) ~ "OBSERVED",
      is.finite(ngi_candidate) & is.finite(npi) ~ "RESIDUAL",
      is.finite(ngi_candidate) ~ "UNVALIDATED_GFS_BRIDGE",
      TRUE ~ "MISSING"),
    npi_candidate = case_when(
      is.finite(npi) ~ npi,
      is.finite(ni) & is.finite(ngi_candidate) &
        ngi_candidate >= 0 & ni >= ngi_candidate ~ ni - ngi_candidate,
      TRUE ~ NA_real_),
    investment_split_gap = ni - ngi_candidate - npi_candidate,
    estimation_period = year >= estimation_start,
    robustness_period = year >= robustness_start)

investment_candidate_audit <- macro_data |>
  select(country, year, ni, ngi, npi, src_gfs_ngexp_cap,
         theta_ginv_candidate, ginv_bridge_status, ngi_candidate,
         ngi_candidate_source, npi_candidate, investment_split_gap)

# ------------------------------------------------------------------------------
# 12.2. NFA sign sensitivity: common observations, no automatic sign change
# ------------------------------------------------------------------------------
nfa_sign_audit <- macro_data |>
  transmute(country, year, period = historical_period(year), ngdp,
            dnfa_mon, dnfa_bop = src_bop_dnfa,
            gap_minus = dnfa_mon - dnfa_bop,
            gap_plus = dnfa_mon + dnfa_bop,
            sh_gap_minus = 100 * finite_ratio(gap_minus, ngdp),
            sh_gap_plus = 100 * finite_ratio(gap_plus, ngdp))
nfa_sign_diagnostic <- nfa_sign_audit |>
  filter(year >= estimation_start, ngdp > 0,
         is.finite(sh_gap_minus), is.finite(sh_gap_plus)) |>
  summarise(n_obs = n(), mean_gap_minus = mean(abs(sh_gap_minus)),
            mean_gap_plus = mean(abs(sh_gap_plus)),
            signed_gap_minus = mean(sh_gap_minus),
            signed_gap_plus = mean(sh_gap_plus),
            correlation = if (n() > 1L && sd(dnfa_mon) > 0 && sd(dnfa_bop) > 0)
              cor(dnfa_mon, dnfa_bop) else NA_real_,
            .by = c(country, period)) |>
  mutate(preferred_diagnostic = case_when(
    abs(mean_gap_minus - mean_gap_plus) < 1e-8 ~ "AMBIGUOUS",
    mean_gap_minus < mean_gap_plus ~ "MINUS", TRUE ~ "PLUS"),
    definition_confirmed = nfa_bridge_confirmed)

# Common country benchmark: latest year with all four account records and GDP.
benchmark <- macro_data |>
  filter(if_all(starts_with("available_"), identity), is.finite(ngdp), ngdp > 0) |>
  summarise(benchmark_year = max(year), .by = country)
# Candidate coefficients only; do not project redundant bridges independently.
parameter_vars <- c("theta_ginv", "theta_exp", "theta_imp",
                    "sh_nprod_gap", "sh_nexp_er_omi", "sh_ngfs_er_omi_expected",
                    "sh_noin_expected", "sh_adj_ncg", "sh_adj_nfa")
bridge_calibration_data <- macro_data |>
  select(country, year, all_of(parameter_vars)) |>
  left_join(benchmark, by = "country", relationship = "many-to-one") |>
  pivot_longer(all_of(parameter_vars), names_to = "parameter", values_to = "value") |>
  filter(year <= benchmark_year, year > benchmark_year - calibration_length)
bridge_parameters <- bridge_calibration_data |>
  summarise(n_obs = sum(is.finite(value)), estimate = finite_stat(value, median),
            lower = finite_stat(value, \(x) quantile(x, .25, names = FALSE)),
            upper = finite_stat(value, \(x) quantile(x, .75, names = FALSE)),
            .by = c(country, benchmark_year, parameter)) |>
  mutate(status = case_when(
    parameter == "sh_adj_ncg" & !bank_bridge_confirmed ~ "UNCONFIRMED_DEFINITION",
    parameter == "sh_adj_nfa" & !nfa_bridge_confirmed ~ "UNCONFIRMED_DEFINITION",
    n_obs < min_calibration_obs ~ "INSUFFICIENT",
    n_obs < calibration_length ~ "LIMITED",
    TRUE ~ "CANDIDATE"),
    parameter_type = if_else(startsWith(parameter, "theta_"), "RATIO", "PERCENT_GDP"))

# ==============================================================================
# 13. ACCOUNTING VALIDATION
# ==============================================================================
# These are arithmetic reconstruction checks, not independent quality scores.
reconciled_checks <- bind_rows(
  check_identity(macro_data, ngdp, ngva_tot_calc + nprod_gap,
                 "Production reconstruction", "Production"),
  check_identity(macro_data, ngdp, npc + ngc + ni + ninv + nexp - nimp + nexp_er_omi,
                 "Expenditure reconstruction", "Expenditure"),
  check_identity(macro_data, -src_gfs_nbal_cash, nfin_expected + ngfs_er_omi_expected,
                 "Financing reconstruction", "Government finance"),
  check_identity(macro_data, adj_ca, adj_ca_expected,
                 "Savings-investment discrepancy decomposition", "External sector"),
  check_identity(macro_data, src_mon_nm2, src_mon_nfa + ndc_expected + noin_expected,
                 "Monetary reconstruction", "Monetary survey")
)
reconciled_summary <- reconciled_checks |>
  count(country, account, identity, status, name = "n_obs")

# ==============================================================================
# 14. VISUALIZATION
# ==============================================================================
macro_bridge_plot <- macro_bridge_summary |>
  filter(category != "Balance-sheet component") |>
  ggplot(aes(bridge, country, fill = mean_abs_gap)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = if_else(is.finite(mean_abs_gap), sprintf("%.2f", mean_abs_gap), "")), size = 3) +
  facet_grid(. ~ category, scales = "free_x", space = "free_x") +
  scale_fill_viridis_c(na.value = "grey90") +
  labs(title = "Macroeconomic reconciliation gaps", x = NULL, y = NULL,
       fill = "% of GDP") +
  theme_minimal() + theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(macro_bridge_plot)
ggsave(file.path(validation_path, "macroeconomic_reconciliation.png"),
       macro_bridge_plot, width = 15, height = 7, dpi = 300)
ggsave(file.path(validation_path, "macroeconomic_coverage.png"),
       macro_coverage_plot, width = 12, height = 5, dpi = 300)

# Historical external reconciliation, including independent component checks.
bop_history_plot <- macro_data |>
  select(country, year, sh_adj_imp, sh_adj_tb, sh_nbop_ca_er_omi,
         sh_nbop_goods_er_omi, sh_nbop_serv_er_omi) |>
  pivot_longer(-c(country, year), names_to = "indicator", values_to = "gap") |>
  ggplot(aes(year, gap, colour = indicator)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(linewidth = .6) +
  facet_wrap(~country, scales = "free_y", ncol = 4) +
  labs(title = "Historical external sector reconciliation", x = NULL,
       y = "% of GDP", colour = NULL) +
  theme_minimal() + theme(legend.position = "bottom")
ggsave(file.path(validation_path, "bop_historical_reconciliation.png"),
       bop_history_plot, width = 15, height = 8, dpi = 300)

# Historical reconciliation: missing observations remain grey.
historical_reconciliation_plot <- reconciliation_period_summary |>
  filter(category != "Balance-sheet component") |>
  ggplot(aes(bridge, country, fill = mean_abs_gap)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = if_else(n_valid > 0L,
                                sprintf("%.2f", mean_abs_gap), "")), size = 2.5) +
  facet_wrap(~period, ncol = 2) +
  scale_fill_viridis_c(na.value = "grey90") +
  labs(title = "Historical macroeconomic reconciliation",
       subtitle = "Mean absolute gaps by period; grey = unavailable",
       x = NULL, y = NULL, fill = "% of GDP") +
  theme_minimal() + theme(axis.text.x = element_text(angle = 45, hjust = 1),
                          legend.position = "bottom")
ggsave(file.path(validation_path, "macroeconomic_reconciliation_periods.png"),
       historical_reconciliation_plot, width = 19, height = 10, dpi = 300)

# ==============================================================================
# 15. EXPORT
# ==============================================================================
write_parquet(macro_original, macro_file)
write_parquet(macro_data, macro_reconciled_file)
write_parquet(bridge_parameters, macro_parameters_file)
write.xlsx(list(Variable_inventory = variable_inventory,
                Overlapping_variables = overlapping_variables,
                Account_coverage = macro_coverage,
                Coverage_summary = macro_coverage_summary,
                Bridge_diagnostics = macro_bridge_diagnostic,
                Bridge_summary = macro_bridge_summary,
                Benchmark = benchmark,
                Bridge_calibration = bridge_calibration_data,
                Bridge_parameters = bridge_parameters,
                Reconstructed_checks = reconciled_checks,
                Reconstructed_summary = reconciled_summary,
                BOP_import_audit = bop_import_audit,
                BOP_import_summary = bop_import_summary,
                BOP_identity_checks = bop_checks,
                BOP_identity_summary = bop_check_summary,
                Historical_reconciliation = reconciliation_period_summary,
                Ginv_coverage = government_investment_coverage,
                Ginv_bridge_candidates = ginv_bridge_candidates,
                Investment_candidate_audit = investment_candidate_audit,
                NFA_sign_audit = nfa_sign_audit,
                NFA_sign_summary = nfa_sign_diagnostic),
           macro_validation_file, overwrite = TRUE)
