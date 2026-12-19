# ==============================================================================
# BALANCE OF PAYMENTS — MACMOD
# Import, coverage, validation, reconciliation and export (BPM6 only).
# Historical BPM4/BPM5 observations are retained without splicing or conversion.
# ==============================================================================
rm(list = ls())
gc()
source('./script/00_dependencies.R')
source('./utilities/general_helper.R')
source('./utilities/accounting_helper.R')
source('./input/metadata/country_metadata.R')
source('./input/metadata/bop_metadata.R')
readRenviron('./setting/general.Renviron')

# 2. CONFIGURATION -------------------------------------------------------------
raw_path <- read_env_var('raw_path')
processed_path <- read_env_var('processed_path')
validation_path <- read_env_var('validation_path')
nat_account_file <- file.path(processed_path, read_env_var('nat_account'))
bop_files <- list.files(raw_path, pattern = '^bop_.*\\.csv$', full.names = TRUE,
                        ignore.case = TRUE)
stopifnot(length(bop_files) > 0L)
id_vars <- c('country', 'year')
tol <- 0.001
# Set only after inspecting the sign diagnostics and confirming source definitions.
# +1: positive import debits; -1: negative import debits.
import_sign <- NA_real_
# -1: financial account is net acquisition of assets less liabilities.
# +1: financial account is net inflow.
financial_sign <- NA_real_
apply_reconciliation <- FALSE

# 3. IMPORT AND MAP -----------------------------------------------------------
bop_raw <- purrr::map_dfr(bop_files, \(file) read_data(file) |>
                            mutate(source_file = basename(file)))
bop_long <- bop_raw |>
  mutate(indicator_id = str_to_upper(str_trim(indicator_id)),
         methodology = case_when(
           str_detect(LIBELLE, regex('MBP6|MPB6|BDP6|BPM6', ignore_case = TRUE)) ~ 'BPM6',
           str_detect(LIBELLE, regex('BDP5|BPM5', ignore_case = TRUE)) ~ 'BPM5',
           str_detect(LIBELLE, regex('BDP4|BPM4', ignore_case = TRUE)) ~ 'BPM4',
           TRUE ~ 'UNSPECIFIED')) |>
  left_join(country_mapping |> select(-country_name), by = 'country_code',
            relationship = 'many-to-one') |>
  rename_with(tolower) |> filter(!is.na(year))
if (anyNA(bop_long$country)) stop('Unmapped BOP countries detected.')
stopifnot(!anyDuplicated(bop6_indicator_mapping$indicator_id),
          !anyDuplicated(bop6_indicator_mapping$variable))
bop6_long <- bop_long |>
  inner_join(bop6_indicator_mapping |> select(-description), by = 'indicator_id',
             relationship = 'many-to-one') |>
  select(country, year, methodology, indicator_id, variable, value, source_file)
if (!nrow(bop6_long)) stop('No mapped BPM6 observations.')
# Supplementary indicators may have unspecified methodology and units.
duplicate_check <- bop6_long |>
  summarise(n_obs = n(), n_values = n_distinct(value[!is.na(value)]),
            source_files = paste(unique(source_file), collapse = '; '),
            .by = c(country, year, variable)) |> filter(n_obs > 1L)
if (any(duplicate_check$n_values > 1L)) {
  print(duplicate_check |> filter(n_values > 1L))
  stop('Conflicting BPM6 duplicates.')
}
bop6_long <- bop6_long |>
  summarise(value = first(value[!is.na(value)], default = NA_real_),
            indicator_id = first(indicator_id),
            methodology = paste(unique(methodology), collapse = '; '),
            source_file = paste(unique(source_file), collapse = '; '),
            .by = c(country, year, variable))
unavailable_indicator_check <- bop6_indicator_mapping |>
  anti_join(bop6_long |> distinct(indicator_id), by = 'indicator_id')
bop6 <- bop6_long |> select(country, year, variable, value) |>
  pivot_wider(names_from = variable, values_from = value) |> arrange(country, year)
expected_vars <- unique(bop6_indicator_mapping$variable)
for (v in setdiff(expected_vars, names(bop6))) bop6[[v]] <- rep(NA_real_, nrow(bop6))
bop6 <- bop6 |> select(all_of(c(id_vars, expected_vars)))
bop6_raw <- bop6

# 4. COVERAGE -----------------------------------------------------------------
bop_methodology_summary <- bop_long |> filter(is.finite(value)) |>
  summarise(year_from = min(year), year_to = max(year), n_years = n_distinct(year),
            n_indicators = n_distinct(indicator_id), n_obs = n(),
            .by = c(country, methodology))
bop_methodology_plot <- bop_long |> filter(is.finite(value)) |>
  summarise(n_indicators = n_distinct(indicator_id), .by = c(country, year, methodology)) |>
  ggplot(aes(year, n_indicators, colour = methodology)) + geom_line() +
  facet_wrap(~country, scales = 'free_y') + theme_minimal() +
  labs(title = 'Balance of Payments — Historical Coverage', x = NULL, y = 'Available indicators')
coverage_long <- bop6 |> pivot_longer(-all_of(id_vars), names_to = 'variable', values_to = 'value') |>
  group_by(country, variable) |> complete(year = seq(min(year), max(year))) |> ungroup()
bop6_coverage <- coverage_long |>
  summarise(year_from = if (any(is.finite(value))) min(year[is.finite(value)]) else NA_integer_,
            year_to = if (any(is.finite(value))) max(year[is.finite(value)]) else NA_integer_,
            n_available = sum(is.finite(value)), .by = c(country, variable)) |>
  mutate(n_expected = year_to - year_from + 1L, n_missing = n_expected - n_available,
         coverage_rate = n_available / n_expected,
         status = case_when(n_available == 0 ~ 'UNAVAILABLE', n_missing == 0 ~ 'COMPLETE', TRUE ~ 'INCOMPLETE'))
bop6_coverage_plot <- coverage_long |> mutate(available = is.finite(value)) |>
  ggplot(aes(year, variable, fill = available)) + geom_tile() + facet_wrap(~country, ncol = 2) +
  theme_minimal() + theme(axis.text.y = element_text(size = 5)) +
  labs(title = 'BPM6 Indicator Coverage', x = NULL, y = NULL)

# 5. ACCOUNTING VALIDATION -----------------------------------------------------
# Alternative signs are diagnostics, not simultaneous accounting constraints.
sign_diagnostics <- bind_rows(
  check_identity(bop6, nbal_goods, nx_goods - nm_goods, 'Goods: subtract imports', 'Sign diagnostic'),
  check_identity(bop6, nbal_goods, nx_goods + nm_goods, 'Goods: add imports', 'Sign diagnostic'),
  check_identity(bop6, nbal_serv, nx_serv - nm_serv, 'Services: subtract imports', 'Sign diagnostic'),
  check_identity(bop6, nbal_serv, nx_serv + nm_serv, 'Services: add imports', 'Sign diagnostic'),
  check_identity(bop6, nbal_bop, nca_ka - nfa_bop + nbop_er_omi, 'Overall: subtract financial account', 'Sign diagnostic'),
  check_identity(bop6, nbal_bop, nca_ka + nfa_bop + nbop_er_omi, 'Overall: add financial account', 'Sign diagnostic'))
sign_summary <- sign_diagnostics |> count(country, identity, status)
validate_bop <- function(data) {
  checks <- bind_rows(
    check_identity(data, nbal_gs, nbal_goods + nbal_serv, 'Goods and services', 'Current'),
    check_identity(data, nca, nbal_gs + npi_bop + nsi_bop, 'Current account', 'Current'),
    check_identity(data, nsi_bop, nsi_gov + nsi_oth, 'Secondary income', 'Current'),
    check_identity(data, nka_trf, nka_gov + nka_oth, 'Capital transfers', 'Capital'),
    check_identity(data, nka, nka_nfa + nka_trf, 'Capital account', 'Capital'),
    check_identity(data, nca_ka, nca + nka, 'Net lending/borrowing', 'Capital'),
    check_identity(data, nfa_bop, nfdi + nfpi + nfder + nfoi, 'Financial account', 'Financial'),
    check_identity(data, nfoi, nfoi_gov + nfoi_oth, 'Other investment', 'Financial'))
  if (isTRUE(import_sign %in% c(-1, 1))) checks <- bind_rows(checks,
    check_identity(data, nbal_goods, nx_goods - import_sign * nm_goods, 'Goods balance', 'Current'),
    check_identity(data, nbal_serv, nx_serv - import_sign * nm_serv, 'Services balance', 'Current'))
  if (isTRUE(financial_sign %in% c(-1, 1))) checks <- bind_rows(checks,
    check_identity(data, nbal_bop, nca_ka + financial_sign * nfa_bop + nbop_er_omi, 'Overall balance', 'Closure'))
  checks
}
validation_before <- validate_bop(bop6)
# Source-specific closure candidates: inspect before imposing.
closure_diagnostics <- bind_rows(
  check_identity(bop6, nbal_bop_adj, nbal_bop + nbop_adj, 'Adjusted overall balance', 'Closure diagnostic'),
  check_identity(bop6, dnfa, nbal_bop_adj + nfa_reval, 'Change in net foreign assets', 'Closure diagnostic'))

# 6. RECONCILIATION -----------------------------------------------------------
# Opt in after reviewing completeness and signs. Preserve missing reported values
# and aggregates whose reconstructed values are unavailable. No zero imputation.
if (apply_reconciliation) {
  if (isTRUE(import_sign %in% c(-1, 1))) bop6 <- bop6 |> mutate(
    nbal_goods = correct_accounting(nbal_goods, nx_goods - import_sign * nm_goods),
    nbal_serv = correct_accounting(nbal_serv, nx_serv - import_sign * nm_serv))
  bop6 <- bop6 |> mutate(
    nbal_gs = correct_accounting(nbal_gs, nbal_goods + nbal_serv),
    nca = correct_accounting(nca, nbal_gs + npi_bop + nsi_bop),
    nka = correct_accounting(nka, nka_nfa + nka_trf),
    nca_ka = correct_accounting(nca_ka, nca + nka),
    nfa_bop = correct_accounting(nfa_bop, nfdi + nfpi + nfder + nfoi))
  # Preserve secondary income, capital transfers and other investment benchmarks;
  # their detailed decompositions may be incomplete. Residuals remain diagnostic.
  if (isTRUE(financial_sign %in% c(-1, 1))) bop6 <- bop6 |> mutate(
    nbop_er_omi = correct_accounting(nbop_er_omi, nbal_bop - nca_ka - financial_sign * nfa_bop))
}
bop6 <- bop6 |> mutate(nsi_res = nsi_bop - nsi_gov - nsi_oth,
                       nka_trf_res = nka_trf - nka_gov - nka_oth,
                       nfoi_res = nfoi - nfoi_gov - nfoi_oth)
validation_after <- validate_bop(bop6)
validation_summary <- bind_rows(mutate(validation_before, version = 'Original'),
                                mutate(validation_after, version = 'Processed')) |>
  count(version, country, account, identity, status)
adjustment_report <- bop6_raw |> pivot_longer(-all_of(id_vars), names_to = 'variable', values_to = 'original') |>
  left_join(bop6 |> select(all_of(c(id_vars, expected_vars))) |>
              pivot_longer(-all_of(id_vars), names_to = 'variable', values_to = 'corrected'),
            by = c('country', 'year', 'variable'), relationship = 'one-to-one') |>
  filter(xor(is.na(original), is.na(corrected)) | (!is.na(original) & !is.na(corrected) & original != corrected)) |>
  mutate(adjustment = corrected - original)

# 7. CROSS-ACCOUNT DIAGNOSTICS -------------------------------------------------
# GDP and BOP must use the same currency and scale. No forced equality.
cross_account_check <- tibble()
if (file.exists(nat_account_file) && isTRUE(import_sign %in% c(-1, 1))) {
  gdp <- arrow::read_parquet(nat_account_file) |> select(country, year, ngdp, nexp, nimp)
  linked <- bop6 |> left_join(gdp, by = id_vars, relationship = 'one-to-one')
  cross_account_check <- bind_rows(
    check_identity(linked, nexp, nx_goods + nx_serv, 'Exports: GDP versus BOP', 'Cross-account'),
    check_identity(linked, nimp, import_sign * (nm_goods + nm_serv), 'Imports: GDP versus BOP', 'Cross-account'),
    check_identity(linked, sh_ca, 100 * share_rate(nca, ngdp), 'Current account to GDP', 'Derived'))
}

# 8. ACCOUNT EXTRACTION -------------------------------------------------------
bop_accounts_vars$current <- union(bop_accounts_vars$current, 'nsi_res')
bop_accounts_vars$capital <- union(bop_accounts_vars$capital, 'nka_trf_res')
bop_accounts_vars$financial <- union(bop_accounts_vars$financial, 'nfoi_res')
bop_accounts <- purrr::map(bop_accounts_vars, \(vars) bop6 |> select(all_of(unique(c(id_vars, vars)))))
current_account <- bop_accounts$current
export_account <- bop_accounts$exports
import_account <- bop_accounts$imports
capital_account <- bop_accounts$capital
financial_account <- bop_accounts$financial
exceptional_account <- bop_accounts$exceptional
closure_account <- bop_accounts$closure
derived_indicators <- bop_accounts$derived

# 9. EXPORT -------------------------------------------------------------------
dir.create(processed_path, recursive = TRUE, showWarnings = FALSE)
dir.create(validation_path, recursive = TRUE, showWarnings = FALSE)
arrow::write_parquet(bop_long, file.path(processed_path, 'bop_historical_long.parquet'))
arrow::write_parquet(bop6_long, file.path(processed_path, 'bop6_long.parquet'))
arrow::write_parquet(bop6_raw, file.path(processed_path, 'bop6_raw.parquet'))
arrow::write_parquet(bop6, file.path(processed_path, 'bop6.parquet'))
if (apply_reconciliation) arrow::write_parquet(bop6, file.path(processed_path, 'bop6_reconciled.parquet'))
reports <- list(Methodology_coverage = bop_methodology_summary, Indicator_coverage = bop6_coverage,
                Unavailable = unavailable_indicator_check, Duplicates = duplicate_check,
                Sign_summary = sign_summary, Sign_details = sign_diagnostics,
                Validation_before = validation_before, Validation_after = validation_after,
                Validation_summary = validation_summary, Closure_diagnostics = closure_diagnostics,
                Adjustments = adjustment_report)
if (ncol(cross_account_check)) reports$Cross_account <- cross_account_check
openxlsx::write.xlsx(reports, file.path(validation_path, 'bop_validation.xlsx'), overwrite = TRUE)
ggsave(file.path(validation_path, 'bop_methodology_coverage.png'), bop_methodology_plot, width = 12, height = 8, dpi = 300)
ggsave(file.path(validation_path, 'bop6_indicator_coverage.png'), bop6_coverage_plot, width = 16, height = 24, dpi = 300)
print(sign_summary, n = Inf)
