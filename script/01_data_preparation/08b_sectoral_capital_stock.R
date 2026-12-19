# ==============================================================================
# MACMOD | 08b - SECTORAL CAPITAL STOCK AND ACCUMULATION
# ==============================================================================
# Objective: reconstruct public/private investment and estimate annual real
# capital stocks for three main sectors and six detailed industries plus
# two residual industries, by ownership. Industry investment and initial
# stocks are allocated within parent sectors; common depreciation ensures
# hierarchical consistency. Economy-wide totals use main sectors only.
# Method: preserve reported investment; use accounting residuals before IMF
# shares; reconstruct missing deflators; allocate investment using normalized
# triangular-smoothed nominal GVA shares. Use adjusted annual depreciation
# (delta_adj, S1) and an IMF capital-output benchmark in the year preceding
# the first common admissible investment/depreciation observation.
# PIM: K[t] = K[t-1] + I[t] - delta[t] * K[t-1]. The anchor is a closing
# stock, not an additional investment flow. Missing subsequent inputs stop
# recursion. Symmetric smoothing is retrospective, not a real-time forecast.
# Ownership GVA estimates are proxies, not observed ownership-level output.
# Outputs: long sectoral stocks, wide components, integrated macro panel,
# investment shares, validation workbook and diagnostic figures.
# ==============================================================================

# ==============================================================================
# 0. ENVIRONMENT AND CONFIGURATION
# ==============================================================================

rm(list = ls())
gc()

source("./script/00_dependencies.R")
source("./utilities/general_helper.R")
source("./input/metadata/capital_stock_metadata.R")

readRenviron("./setting/imf.Renviron")
readRenviron("./setting/general.Renviron")


# ------------------------------------------------------------------------------
# 0.1. File locations
# ------------------------------------------------------------------------------

processed_path  <- read_env_var("processed_path")
validation_path <- read_env_var("validation_path")

for (path in c(processed_path, validation_path)) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  
}


# ------------------------------------------------------------------------------
# 0.2. Processing parameters
# ------------------------------------------------------------------------------

extended_year <- read_env_var("extended_year", type_fun = as.integer)

calibration_end <- read_env_var("calibration_end", type_fun = as.integer)

# Reference smoothing order associated with the extension horizon.
# The iterative reconstruction uses its own adaptive smoothing order.
smoothing_order <- extended_year - calibration_end + 1L

stopifnot(
  is.finite(extended_year),
  is.finite(calibration_end),
  extended_year >= calibration_end
)


# ==============================================================================
# 1. IMPORT AND VALIDATE IMF INVESTMENT DATA
# ==============================================================================

imf <- arrow::read_parquet(file.path(processed_path, "imf_capital_stock.parquet"))


# ------------------------------------------------------------------------------
# 1.1. Validate the country-year structure
# ------------------------------------------------------------------------------

required_vars <- c("country", "year", "sh_inv_g_nominal")

stopifnot(
  all(required_vars %in% names(imf)),
  nrow(imf) > 0L,!anyNA(imf[c("country", "year")]),!anyDuplicated(imf[c("country", "year")]),
  extended_year >= max(imf$year)
)


# ------------------------------------------------------------------------------
# 1.2. Validate original investment shares
# ------------------------------------------------------------------------------

imf <- imf |>
  mutate(
    # Preserve the original IMF investment share.
    sh_inv_g_nominal_raw = sh_inv_g_nominal,
    
    # Exclude economically inadmissible observations.
    sh_inv_g_nominal = if_else(
      is.finite(sh_inv_g_nominal) &
        between(sh_inv_g_nominal, 0, 1),
      sh_inv_g_nominal,
      NA_real_
    )
    
  ) |>
  arrange(country, year)


# ==============================================================================
# 2. COMPLETE THE COUNTRY-YEAR TIME SERIES
# ==============================================================================

imf_final <- imf |>
  reframe(year = seq.int(from = min(year), to = extended_year), .by = country) |>
  left_join(imf, by = join_by(country, year), relationship = "one-to-one") |>
  select(country, year, sh_inv_g_nominal_raw, sh_inv_g_nominal) |>
  arrange(country, year)


# ==============================================================================
# 3. RECONSTRUCT PUBLIC-PRIVATE INVESTMENT SHARES
# ==============================================================================

imf_final <- imf_final |>
  mutate(
    # Reconstruct missing nominal public investment shares
    # using iterative triangular smoothing.
    sh_inv_g_nominal_sm = adaptive_triangular_smoothing(sh_inv_g_nominal),
    
    # Preserve original admissible IMF investment shares.
    sh_nig_adj = coalesce(sh_inv_g_nominal, sh_inv_g_nominal_sm),
    
    # Derive complementary private investment shares.
    sh_nip_adj = 1 - sh_nig_adj,
    
    # Identify the reconstruction source.
    share_source = case_when(
      is.finite(sh_inv_g_nominal) ~ "IMF_OBSERVED",
      
      is.finite(sh_nig_adj) ~ "SMOOTHED_IMPUTATION",
      
      TRUE ~ "MISSING"
      
    ),
    
    .by = country
    
  )


# ==============================================================================
# 4. IDENTIFY THE TEMPORAL SOURCE OF RECONSTRUCTED SHARES
# ==============================================================================

# ------------------------------------------------------------------------------
# 4.1. Establish original IMF observation boundaries
# ------------------------------------------------------------------------------

imf_share_coverage <- imf_final |>
  summarise(
    first_year = min(year),
    last_year  = max(year),
    
    first_observed = if (any(is.finite(sh_inv_g_nominal))) {
      min(year[is.finite(sh_inv_g_nominal)])
      
    } else {
      NA_integer_
      
    },
    
    last_observed = if (any(is.finite(sh_inv_g_nominal))) {
      max(year[is.finite(sh_inv_g_nominal)])
      
    } else {
      NA_integer_
      
    },
    
    .by = country
    
  )


# ------------------------------------------------------------------------------
# 4.2. Distinguish interpolation, backcasting and extrapolation
# ------------------------------------------------------------------------------

imf_final <- imf_final |>
  left_join(
    imf_share_coverage |>
      select(country, first_observed, last_observed),
    by = "country",
    relationship = "many-to-one"
  ) |>
  mutate(
    share_method = case_when(
      is.finite(sh_inv_g_nominal) ~ "IMF_OBSERVED",!is.finite(sh_nig_adj) ~ "MISSING",
      
      year < first_observed ~ "BACKCAST",
      
      year > last_observed ~ "EXTRAPOLATION",
      
      TRUE ~ "INTERPOLATION"
      
    ),
    
    # Public-private adding-up discrepancy.
    share_gap = sh_nig_adj + sh_nip_adj - 1
    
  ) |>
  arrange(country, year)



# ==============================================================================
# 5. IMPORT DEPRECIATION, IMF BENCHMARKS AND MACRO ACCOUNTS
# ==============================================================================

dep_wide <- arrow::read_parquet(file.path(processed_path, "imf_depreciation_annual.parquet")) |>
  filter(ownership %in% c('p', 'g')) |>
  select(country, ownership, year, delta = delta_adj) |>
  pivot_wider(names_from = ownership,
              values_from = delta,
              names_prefix = "delta_")

stopifnot(
  !anyDuplicated(dep_wide[c("country", "year")]),
  is.numeric(dep_wide$delta_g),
  is.numeric(dep_wide$delta_p)
)

imf_benchmark <- arrow::read_parquet(file.path(processed_path, "imf_capital_stock.parquet")) |>
  select(country, year, cor_g, cor_p) |>
  arrange(country, year)

stopifnot(!anyDuplicated(imf_benchmark[c("country", "year")]))

macro <- arrow::read_parquet(file.path(processed_path, 'macroeconomic_reconciled.parquet'))

stopifnot(all(required %in% names(macro)),!anyNA(macro[c('country', 'year')]),
          !anyDuplicated(macro[c('country', 'year')]))



# ==============================================================================
# 6. CONSTRUCT THE MACROECONOMIC PANEL
# ==============================================================================

panel <- macro |>
  select(all_of(required)) |>
  mutate(year = as.integer(year)) |>
  group_by(country) |>
  tidyr::complete(year = seq.int(min(year), max(year))) |>
  ungroup() |>
  left_join(
    imf_final |>
      select(
        country,
        year,
        sh_nig_adj,
        sh_nip_adj,
        share_source,
        share_method
      ),
    by = join_by(country, year),
    relationship = "one-to-one"
  ) |>
  arrange(country, year)


# ==============================================================================
# 7. RECONSTRUCT PUBLIC AND PRIVATE INVESTMENT
# ==============================================================================

panel <- panel |>
  mutate(
    # Preserve reported national accounts investment.
    ngi_original = ngi,
    npi_original = npi,
    
    # Reconstruct public investment.
    ngi = case_when(
      !is.na(ngi_original) ~ ngi_original,!is.na(ni) &
        !is.na(npi_original) ~
        ni - npi_original,!is.na(ni) & !is.na(sh_nig_adj) ~
        ni * sh_nig_adj,
      
      TRUE ~ NA_real_
      
    ),
    
    # Reconstruct private investment.
    npi = case_when(
      !is.na(npi_original) ~ npi_original,!is.na(ni) &
        !is.na(ngi_original) ~
        ni - ngi_original,!is.na(ni) & !is.na(sh_nip_adj) ~
        ni * sh_nip_adj,
      
      TRUE ~ NA_real_
      
    ),
    
    # Identify the investment reconstruction method.
    investment_source = case_when(
      !is.na(ngi_original) & !is.na(npi_original) ~
        "NATIONAL_ACCOUNTS",
      
      is.finite(ngi) & is.finite(npi) &
        (!is.na(ngi_original) | !is.na(npi_original)) ~
        "ACCOUNTING_RESIDUAL",
      
      is.finite(ngi) & is.finite(npi) ~
        "IMF_ALLOCATION",
      
      TRUE ~ "INCOMPLETE"
      
    ),
    
    # Nominal investment accounting discrepancy.
    ni_gap = ni - ngi - npi,
    
    # Effective investment shares after reconstruction.
    sh_ngi = share_rate(ngi, ni),
    sh_npi = share_rate(npi, ni)
    
  )


# ==============================================================================
# 8. RECONSTRUCT INVESTMENT AND SECTORAL DEFLATORS
# ==============================================================================

price_vars <- c("pi", "pgva_pri", "pgva_sec", "pgva_ter")

panel <- panel |>
  arrange(country, year) |>
  mutate(
    # Reconstruct missing or inadmissible price indices.
    across(
      all_of(price_vars),
      \(x) adaptive_triangular_smoothing(if_else(is.finite(x) &
                                                   x > 0, x, NA_real_)),
      .names = "{.col}_sm"
    ),
    
    .by = country
    
  ) |>
  mutate(
    # Convert reconstructed price indices from base 100
    # to base 1 for deflation.
    across(all_of(paste0(price_vars, "_sm")), \(x) x / 100, .names = "{str_remove(.col, '_sm$')}_adj")
    
  )


# ==============================================================================
# 9. DERIVE REAL INVESTMENT BY OWNERSHIP
# ==============================================================================

panel <- panel |>
  mutate(
    # Real private and public investment.
    rpi = share_rate(npi, pi_adj),
    rgi = share_rate(ngi, pi_adj),
    
    # Preserve reported aggregate real investment.
    ri = coalesce(ri, share_rate(ni, pi_adj)),
    
    # Real investment accounting discrepancy.
    ri_gap = ri - rpi - rgi
    
  )


# ==============================================================================
# 10. ALLOCATE SECTORAL VALUE ADDED BY OWNERSHIP
# ==============================================================================

gva_vars <- c(
  "ngva_pri",
  "ngva_sec",
  "ngva_ter",
  "ngva_min",
  "ngva_ind",
  "ngva_utl",
  "ngva_con",
  "ngva_trd",
  "ngva_oms"
)

panel <- panel |>
  mutate(
    # Proxy for public sectoral value added.
    across(all_of(gva_vars), \(x) x * sh_nig_adj, .names = "{.col}_g"),
    
    # Proxy for private sectoral value added.
    across(all_of(gva_vars), \(x) x * sh_nip_adj, .names = "{.col}_p")
    
  )


# ==============================================================================
# 11. DERIVE REAL SECTORAL VALUE ADDED BY OWNERSHIP
# ==============================================================================

# Associate each industry with its corresponding sectoral deflator.

deflator_mapping <- c(
  ngva_pri = "pgva_pri_adj",
  ngva_sec = "pgva_sec_adj",
  ngva_ter = "pgva_ter_adj",
  ngva_min = "pgva_sec_adj",
  ngva_ind = "pgva_sec_adj",
  ngva_utl = "pgva_sec_adj",
  ngva_con = "pgva_sec_adj",
  ngva_trd = "pgva_ter_adj",
  ngva_oms = "pgva_ter_adj"
)

for (var in gva_vars) {
  # Identify the corresponding sectoral deflator.
  deflator <- deflator_mapping[[var]]
  
  # Construct real value-added variable names.
  real_var <- str_replace(var, "^ngva_", "rgva_")
  
  # Derive real public sectoral value added.
  panel[[paste0(real_var, "_g")]] <- share_rate(panel[[var]] * panel$sh_nig_adj, panel[[deflator]])
  
  # Derive real private sectoral value added.
  panel[[paste0(real_var, "_p")]] <- share_rate(panel[[var]] * panel$sh_nip_adj, panel[[deflator]])
  
}


# ==============================================================================
# 12. SMOOTH SECTORAL WEIGHTS AND ALLOCATE REAL INVESTMENT
# ==============================================================================

sector_vars <- c("ngva_pri", "ngva_sec", "ngva_ter")

weight_vars <- paste0("wt_", sector_vars)
weight_sm_vars <- paste0(weight_vars, "_sm")

# Triangular smoothing order.
k <- 5L

panel <- panel |>
  arrange(country, year) |>
  mutate(
    # Aggregate sectoral nominal value added.
    ngva_total = ngva_pri + ngva_sec + ngva_ter,
    
    # Original sectoral investment allocation weights.
    across(
      all_of(sector_vars),
      \(x) if_else(
        is.finite(x) & x >= 0 & ngva_total > 0,
        share_rate(x, ngva_total),
        NA_real_
      ),
      .names = "wt_{.col}"
    )
    
  ) |>
  mutate(
    # Reconstruct missing weights and smooth their dynamics.
    across(
      all_of(weight_vars),
      \(x) smooth_k_by_k(adaptive_triangular_smoothing(x), m = k, k = k),
      .names = "{.col}_sm"
    ),
    
    .by = country
    
  ) |>
  mutate(
    # Calculate the sum of smoothed weights.
    wt_total_sm = rowSums(pick(all_of(weight_sm_vars)), na.rm = FALSE),
    
    # Normalize smoothed weights.
    across(
      all_of(weight_sm_vars),
      \(x) if_else(
        is.finite(x) & x >= 0 & wt_total_sm > 0,
        share_rate(x, wt_total_sm),
        NA_real_
      ),
      .names = "{str_remove(.col, '_sm$')}_adj"
    ),
    
    # Validate the adding-up constraint.
    weight_gap = wt_ngva_pri_adj +
      wt_ngva_sec_adj +
      wt_ngva_ter_adj - 1
    
  ) |>
  mutate(
    # Public real investment by sector.
    ri_pri_g = rgi * wt_ngva_pri_adj,
    ri_sec_g = rgi * wt_ngva_sec_adj,
    ri_ter_g = rgi * wt_ngva_ter_adj,
    
    # Private real investment by sector.
    ri_pri_p = rpi * wt_ngva_pri_adj,
    ri_sec_p = rpi * wt_ngva_sec_adj,
    ri_ter_p = rpi * wt_ngva_ter_adj,
    
    # Investment allocation discrepancies.
    ri_g_gap = rgi -
      (ri_pri_g + ri_sec_g + ri_ter_g),
    
    ri_p_gap = rpi -
      (ri_pri_p + ri_sec_p + ri_ter_p)
    
  )



# ==============================================================================
# 13. VALIDATE INVESTMENT AND ALLOCATION
# ==============================================================================

panel_validation <- panel |>
  summarise(
    n_years = n_distinct(year),
    n_duplicates = n() - n_distinct(year),
    
    n_negative_ngi = sum(ngi < 0, na.rm = TRUE),
    n_negative_npi = sum(npi < 0, na.rm = TRUE),
    
    n_missing_ngi = sum(!is.finite(ngi)),
    n_missing_npi = sum(!is.finite(npi)),
    
    max_ni_gap = finite_stat(abs(ni_gap), max),
    max_ri_gap = finite_stat(abs(ri_gap), max),
    
    max_weight_gap = finite_stat(abs(weight_gap), max),
    max_ri_g_gap = finite_stat(abs(ri_g_gap), max),
    max_ri_p_gap = finite_stat(abs(ri_p_gap), max),
    
    .by = country
    
  )

print(panel_validation, n = Inf)



# ==============================================================================
# 14. INTEGRATE AND VALIDATE DEPRECIATION
# ==============================================================================

panel_dep <- panel |>
  left_join(dep_wide,
            by = join_by(country, year),
            relationship = "one-to-one") |>
  arrange(country, year)


dep_validation <- panel_dep |>
  summarise(n_years = n_distinct(year),
            
            across(
              c(delta_g, delta_p),
              list(
                missing = \(x) sum(!is.finite(x)),
                invalid = \(x) sum(is.finite(x) & !between(x, 0, 1)),
                min = \(x) finite_stat(x, min),
                max = \(x) finite_stat(x, max),
                mean = \(x) finite_stat(x, mean),
                sd = \(x) finite_stat(x, sd)
              ),
              .names = "{.col}_{.fn}"
            ),
            
            .by = country)

print(dep_validation, n = Inf)



# ==============================================================================
# 15. PREPARE SECTORAL CAPITAL ACCUMULATION DATABASE
# ==============================================================================

sector_list <- c("pri", "sec", "ter")
ownership_list <- c("g", "p")

investment_vars <- c("ri_pri_g",
                     "ri_pri_p",
                     "ri_sec_g",
                     "ri_sec_p",
                     "ri_ter_g",
                     "ri_ter_p")

weight_vars <- c("wt_ngva_pri_adj", "wt_ngva_sec_adj", "wt_ngva_ter_adj")

stopifnot(!anyDuplicated(panel_dep[c("country", "year")]))

panel_capital <- panel_dep |>
  left_join(imf_benchmark,
            by = join_by(country, year),
            relationship = "one-to-one") |>
  arrange(country, year)


# ------------------------------------------------------------------------------
# 15.1. Sectoral investment allocation weights
# ------------------------------------------------------------------------------

sector_weights <- panel_capital |>
  select(country, year, all_of(weight_vars)) |>
  pivot_longer(
    cols = all_of(weight_vars),
    names_to = "sector",
    names_pattern = "wt_ngva_(.*)_adj",
    values_to = "weight"
  )


# ------------------------------------------------------------------------------
# 15.2. Depreciation rates and IMF capital-output ratios
# ------------------------------------------------------------------------------

capital_parameters <- panel_capital |>
  select(country, year, delta_g, delta_p, cor_g, cor_p) |>
  pivot_longer(
    cols = -c(country, year),
    names_to = c(".value", "ownership"),
    names_sep = "_"
  )


# ------------------------------------------------------------------------------
# 15.3. Sectoral investment database
# ------------------------------------------------------------------------------

sector_capital <- panel_capital |>
  select(country, year, rgdp, all_of(investment_vars)) |>
  pivot_longer(
    cols = all_of(investment_vars),
    names_to = c("sector", "ownership"),
    names_pattern = "ri_(.*)_([gp])",
    values_to = "investment"
  ) |>
  left_join(sector_weights,
            by = join_by(country, year, sector),
            relationship = "many-to-one") |>
  left_join(
    capital_parameters,
    by = join_by(country, year, ownership),
    relationship = "many-to-one"
  ) |>
  mutate(
    # Potential IMF-based initial capital stock.
    capital_anchor = if_else(
      is.finite(cor) & cor >= 0 &
        is.finite(rgdp) & rgdp > 0 &
        is.finite(weight) & between(weight, 0, 1),
      cor * rgdp * weight,
      NA_real_
    )
    
  ) |>
  arrange(country, sector, ownership, year)


# ------------------------------------------------------------------------------
# 16. Identify a common initialization year
# ------------------------------------------------------------------------------

# ==============================================================================
# 16.1. Identify the first eligible capital accumulation year
# ==============================================================================

capital_initialization_candidates <- sector_capital |>
  arrange(country, sector, ownership, year) |>
  mutate(
    # Retrieve the preceding year's capital benchmark.
    opening_anchor = lag(capital_anchor),
    previous_year  = lag(year),
    
    # Validate current-year investment.
    valid_investment = is.finite(investment) &
      investment >= 0,
    
    # Validate current-year depreciation.
    valid_delta = is.finite(delta) &
      between(delta, 0, 1),
    
    # Validate the preceding year's capital benchmark.
    valid_opening = is.finite(opening_anchor) &
      opening_anchor >= 0,
    
    # Ensure consecutive annual observations.
    consecutive = coalesce(year - previous_year == 1L, FALSE),
    
    # Determine eligibility for capital accumulation.
    valid_pim_start = valid_investment &
      valid_delta &
      valid_opening &
      consecutive,
    
    .by = c(country, sector, ownership)
    
  )

capital_initialization <- capital_initialization_candidates |>
  summarise(
    n_series = n(),
    
    n_valid_investment = sum(valid_investment),
    n_valid_delta = sum(valid_delta),
    n_valid_opening = sum(valid_opening),
    
    n_eligible = sum(valid_pim_start),
    
    .by = c(country, year)
    
  ) |>
  filter(n_series == 6L, n_eligible == 6L) |>
  summarise(
    # First year of actual capital accumulation.
    first_pim_year = min(year),
    
    # Closing capital stock benchmark year.
    initial_year = first_pim_year - 1L,
    
    .by = country
    
  ) |>
  arrange(country)

# Retain countries without an eligible anchor in the audit.
capital_initialization <- sector_capital |>
  distinct(country) |>
  left_join(capital_initialization,
            by = "country",
            relationship = "one-to-one") |>
  mutate(status = if_else(is.na(initial_year), "NO_ELIGIBLE_ANCHOR", "OK"))
print(capital_initialization, n = Inf)


# ------------------------------------------------------------------------------
# 17. Construct capital stocks and their components
# ------------------------------------------------------------------------------


sector_capital_pim <- sector_capital |>
  left_join(capital_initialization,
            by = "country",
            relationship = "many-to-one") |>
  filter(!is.na(initial_year), year >= initial_year) |>
  arrange(country, sector, ownership, year)


if (nrow(sector_capital_pim) == 0L) {
  openxlsx::write.xlsx(
    capital_initialization,
    file.path(validation_path, "capital_initialization_failed.xlsx"),
    overwrite = TRUE
  )
  stop("No eligible capital initialization year for any country.")
}



sector_capital_final <- accumulate_capital(
  sector_capital_pim, c("country", "sector", "ownership")
)


# ==============================================================================
# 17.1. DETAILED INDUSTRY CAPITAL STOCK CONSTRUCTION
# ==============================================================================
#
# Objective:
#   Extend sectoral capital stock estimates to detailed industries
#   while preserving consistency with parent-sector capital stocks.
#
# Methodology:
#   1. Construct within-sector nominal value-added shares.
#   2. Reconstruct and smooth industry allocation weights.
#   3. Normalize weights within each parent sector.
#   4. Allocate parent-sector investment to detailed industries.
#   5. Initialize industry capital stocks using parent-sector stocks.
#   6. Apply the perpetual inventory method.
#   7. Validate hierarchical accounting consistency.
#
# ==============================================================================

industry_mapping <- tibble::tribble(
  ~industry, ~sector, ~variable,
  "min",     "sec",   "ngva_min",
  "ind",     "sec",   "ngva_ind",
  "utl",     "sec",   "ngva_utl",
  "con",     "sec",   "ngva_con",
  "res_sec", "sec",   "ngva_res_sec",
  "trd",     "ter",   "ngva_trd",
  "oms",     "ter",   "ngva_oms",
  "res_ter", "ter",   "ngva_res_ter"
)

# Classification assumption: ngva_ind excludes mining, utilities and construction.
# Verify this against source metadata before interpreting industry estimates.
industry_vars <- industry_mapping$variable


# ------------------------------------------------------------------------------
# Construct residual industry nominal value added
# ------------------------------------------------------------------------------

panel_industry <- panel_capital |>
  mutate(
    
    # Unallocated secondary sector value added.
    ngva_res_sec = ngva_sec -
      (
        ngva_min +
          ngva_ind +
          ngva_utl +
          ngva_con
      ),
    
    # Unallocated tertiary sector value added.
    ngva_res_ter = ngva_ter -
      (
        ngva_trd +
          ngva_oms
      )
    
  )


# ------------------------------------------------------------------------------
# Prepare detailed industry allocation weights
# ------------------------------------------------------------------------------

industry_weights <- panel_industry |>
  select(
    country,
    year,
    ngva_sec,
    ngva_ter,
    all_of(industry_vars)
  ) |>
  pivot_longer(
    cols = all_of(industry_vars),
    names_to = "variable",
    values_to = "ngva"
  ) |>
  left_join(
    industry_mapping,
    by = "variable",
    relationship = "many-to-one"
  ) |>
  mutate(
    
    # Identify parent-sector nominal value added.
    ngva_parent = case_when(
      sector == "sec" ~ ngva_sec,
      sector == "ter" ~ ngva_ter,
      TRUE ~ NA_real_
    ),
    
    # Construct original within-sector allocation weights.
    weight_raw = share_rate(
      ngva,
      ngva_parent
    ),
    
    # Exclude inadmissible weights before smoothing.
    weight = if_else(
      is.finite(weight_raw) &
        between(weight_raw, 0, 1),
      weight_raw,
      NA_real_
    )
    
  ) |>
  arrange(country, sector, industry, year)


# ------------------------------------------------------------------------------
# Reconstruct and smooth industry allocation weights
# ------------------------------------------------------------------------------

industry_weights <- industry_weights |>
  mutate(
    
    # Reconstruct missing allocation weights.
    weight_imputed = adaptive_triangular_smoothing(
      weight
    ),
    
    # Smooth structural industry allocation weights.
    weight_sm = smooth_k_by_k(
      weight_imputed,
      m = k,
      k = k
    ),
    
    .by = c(country, sector, industry)
    
  ) |>
  mutate(
    
    # Calculate total smoothed weights within each parent sector.
    weight_total = sum(
      weight_sm,
      na.rm = FALSE
    ),
    
    # Normalize weights to preserve parent-sector totals.
    weight_adj = if_else(
      is.finite(weight_total) & weight_total > 0,
      share_rate(weight_sm, weight_total),
      NA_real_
    ),
    
    .by = c(country, sector, year)
    
  )

industry_weight_validation <- industry_weights |>
  summarise(
    
    n_industries = n_distinct(industry),
    
    n_missing = sum(!is.finite(weight_adj)),
    
    n_invalid = sum(
      is.finite(weight_adj) &
        !between(weight_adj, 0, 1)
    ),
    
    n_negative_gva = sum(
      ngva < 0,
      na.rm = TRUE
    ),
    
    weight_total = sum(
      weight_adj,
      na.rm = FALSE
    ),
    
    weight_gap = weight_total - 1,
    
    .by = c(country, sector, year)
    
  ) |>
  mutate(
    
    status = case_when(
      n_negative_gva > 0 ~ "NEGATIVE_GVA",
      n_missing > 0 ~ "MISSING_WEIGHT",
      n_invalid > 0 ~ "INVALID_WEIGHT",
      abs(weight_gap) > 1e-10 ~ "INCONSISTENT",
      TRUE ~ "OK"
    )
    
  )

print(
  industry_weight_validation |>
    filter(status != "OK"),
  n = Inf
)

# ------------------------------------------------------------------------------
# Allocate parent-sector investment and initial capital stocks
# ------------------------------------------------------------------------------

industry_capital <- sector_capital_final |>
  filter(sector %in% c("sec", "ter")) |>
  transmute(
    country,
    year,
    sector,
    ownership,
    initial_year,
    first_pim_year,
    delta,
    
    parent_investment = investment,
    parent_capital = capital_stock
  ) |>
  left_join(
    industry_weights |>
      select(
        country,
        year,
        sector,
        industry,
        weight_adj
      ),
    by = join_by(country, year, sector),
    relationship = "many-to-many"
  ) |>
  mutate(
    
    # Detailed industry gross real investment.
    investment = parent_investment * weight_adj,
    
    # Initial industry capital stock.
    capital_anchor = if_else(
      year == initial_year,
      parent_capital * weight_adj,
      NA_real_
    )
    
  ) |>
  arrange(
    country,
    sector,
    industry,
    ownership,
    year
  )

stopifnot(
  !anyDuplicated(
    industry_capital[
      c("country", "year", "industry", "ownership")
    ]
  )
)

# ------------------------------------------------------------------------------
# Construct detailed industry capital stocks and components
# ------------------------------------------------------------------------------

industry_capital_final <- accumulate_capital(
  industry_capital, c("country", "sector", "industry", "ownership")
)

# ------------------------------------------------------------------------------
# Validate industry-to-sector capital accumulation consistency
# ------------------------------------------------------------------------------

industry_capital_validation <- industry_capital_final |>
  summarise(
    
    n_industries = n_distinct(industry),
    industry_capital = sum(capital_stock),
    
    industry_opening = sum(opening_stock),
    
    industry_investment = sum(investment),
    
    industry_depreciation = sum(depreciation_loss),
    
    industry_net_investment = sum(net_investment),
    
    .by = c(country, year, sector, ownership)
    
  ) |>
  left_join(
    sector_capital_final |>
      filter(sector %in% c("sec", "ter")) |>
      transmute(
        country,
        year,
        sector,
        ownership,
        initial_year,
        
        sector_capital = capital_stock,
        sector_opening = opening_stock,
        sector_investment = investment,
        sector_depreciation = depreciation_loss,
        sector_net_investment = net_investment
      ),
    by = join_by(country, year, sector, ownership),
    relationship = "one-to-one"
  ) |>
  mutate(
    
    # Hierarchical accounting discrepancies.
    capital_gap = sector_capital -
      industry_capital,
    
    opening_gap = sector_opening -
      industry_opening,
    
    investment_gap = sector_investment -
      industry_investment,
    
    depreciation_gap = sector_depreciation -
      industry_depreciation,
    
    net_investment_gap = sector_net_investment -
      industry_net_investment,
    
    # Scale capital discrepancies for numerical validation.
    relative_capital_gap = share_rate(
      abs(capital_gap),
      pmax(abs(sector_capital), 1)
    ),
    
    status = case_when(
      
      n_industries != if_else(sector == "sec", 5L, 3L) ~
        "INCOMPLETE_INDUSTRIES",
      
      !is.finite(relative_capital_gap) ~
        "MISSING_CAPITAL",
      
      relative_capital_gap > 1e-10 ~
        "CAPITAL_INCONSISTENCY",
      
      year == initial_year ~
        "INITIALIZATION",
      
      !is.finite(investment_gap) |
        !is.finite(depreciation_gap) |
        !is.finite(opening_gap) |
        !is.finite(net_investment_gap) ~
        "MISSING_COMPONENT",
      
      abs(investment_gap) >
        1e-10 * pmax(abs(sector_investment), 1) ~
        "INVESTMENT_INCONSISTENCY",
      
      abs(depreciation_gap) >
        1e-10 * pmax(abs(sector_depreciation), 1) ~
        "DEPRECIATION_INCONSISTENCY",
      
      abs(opening_gap) >
        1e-10 * pmax(abs(sector_opening), 1) ~
        "OPENING_INCONSISTENCY",
      
      abs(net_investment_gap) >
        1e-10 * pmax(abs(sector_net_investment), 1) ~
        "NET_INVESTMENT_INCONSISTENCY",
      
      TRUE ~ "OK"
    )
    
  )

industry_validation_summary <- industry_capital_validation |>
  summarise(
    
    n_years = n_distinct(year),
    
    n_missing = sum(!is.finite(capital_gap)),
    
    max_capital_gap = finite_stat(
      abs(capital_gap),
      max
    ),
    
    max_investment_gap = finite_stat(
      abs(investment_gap),
      max
    ),
    
    max_depreciation_gap = finite_stat(
      abs(depreciation_gap),
      max
    ),
    
    n_inconsistent = sum(
      !status %in% c("OK", "INITIALIZATION")
    ),
    
    .by = c(country, sector, ownership)
    
  )

print(industry_validation_summary, n = Inf)


# ==============================================================================
# 18. CONSOLIDATE AND VALIDATE CAPITAL ACCUMULATION AND INVESTMENT SHARES
# ==============================================================================

share_validation <- imf_final |>
  summarise(
    n_years = n(),
    n_observed = sum(share_method == "IMF_OBSERVED"),
    n_imputed = sum(
      share_method %in% c("BACKCAST", "INTERPOLATION", "EXTRAPOLATION")
    ),
    n_missing = sum(!is.finite(sh_nig_adj)),
    n_invalid = sum(is.finite(sh_nig_adj) &
                      !between(sh_nig_adj, 0, 1)),
    max_gap = finite_stat(abs(share_gap), max),
    .by = country
  )

capital_all <- bind_rows(
  sector_capital_final |> mutate(industry = sector, aggregation_level = "SECTOR"),
  industry_capital_final |> mutate(aggregation_level = "INDUSTRY")
) |>
  arrange(country, aggregation_level, industry, ownership, year)

stopifnot(!anyDuplicated(capital_all[c("country", "year", "industry", "ownership")]))

capital_validation <- capital_all |>
  summarise(
    first_year = min(year),
    last_year = max(year),
    n_years = n(),
    n_missing_stock = sum(!is.finite(capital_stock)),
    n_negative_stock = sum(capital_stock < 0, na.rm = TRUE),
    n_invalid_flow = sum(
      year > initial_year &
        (
          !is.finite(investment) | investment < 0 |
            !is.finite(delta) |
            !between(delta, 0, 1)
        )
    ),
    n_checks = sum(is.finite(pim_gap)),
    max_gap = finite_stat(abs(pim_gap), max),
    max_relative_gap = finite_stat(abs(pim_gap) / pmax(1, abs(capital_stock)), max),
    .by = c(country, sector, industry, aggregation_level, ownership)
  ) |>
  mutate(
    status = case_when(
      n_missing_stock > 0 ~ "INCOMPLETE",
      n_negative_stock > 0 |
        n_invalid_flow > 0 ~ "INVALID",
      n_checks != n_years - 1L |
        n_checks == 0L ~ "INCOMPLETE_CHECK",
      max_relative_gap > 1e-10 ~ "PIM_GAP",
      TRUE ~ "OK"
    )
  )

# IMF comparison is diagnostic only; do not overwrite reconstructed stocks.
benchmark_audit <- sector_capital_final |>
  mutate(
    benchmark_gap = capital_stock - capital_anchor,
    benchmark_gap_pct = 100 * share_rate(benchmark_gap, capital_anchor)
  ) |>
  select(
    country,
    year,
    sector,
    ownership,
    capital_stock,
    capital_anchor,
    benchmark_gap,
    benchmark_gap_pct
  )

# ==============================================================================
# 19. CONSTRUCT UNIFIED WIDE CAPITAL COMPONENTS AND AGGREGATES
# ==============================================================================

# Use rni for net real investment to distinguish it from nominal investment ni.
capital_components <- capital_all |>
  transmute(
    country,
    year,
    industry,
    aggregation_level,
    ownership,
    rk = capital_stock,
    rk_open = opening_stock,
    ri = investment,
    dep = depreciation_loss,
    rni = net_investment,
    gr_rk = capital_growth,
    pim_gap,
    delta = depreciation_rate
  )

# Strict sums preserve missing components rather than treating them as zero.
strict_sum <- function(x)   if (all(is.finite(x)))     sum(x) else   NA_real_


component_vars <- c("rk", "rk_open", "ri", "dep", "rni", "pim_gap")

aggregate_components <- function(data, keys) {
  data |>
    summarise(across(all_of(component_vars), strict_sum), .by = all_of(keys)) |>
    mutate(gr_rk = share_rate(rni, rk_open),
           delta_effective = share_rate(dep, rk_open))
}

# Aggregate ownership within each industry, but use main sectors ONLY
# for economy-wide aggregates to avoid double counting.
sector_components <- filter(capital_components, aggregation_level == "SECTOR")
capital_by_sector <- aggregate_components(capital_components, c("country", "year", "industry"))
capital_by_owner <- aggregate_components(sector_components, c("country", "year", "ownership"))
capital_total <- aggregate_components(sector_components, c("country", "year"))

capital_wide <- capital_components |>
  select(-aggregation_level) |>
  pivot_wider(
    names_from = c(industry, ownership),
    values_from = all_of(c(component_vars, "gr_rk", "delta")),
    names_glue = "{.value}_{industry}_{ownership}"
  ) |>
  left_join(
    capital_by_sector |>
      pivot_wider(names_from = industry, values_from = all_of(
        c(component_vars, "gr_rk", "delta_effective")
      )),
    by = join_by(country, year),
    relationship = "one-to-one"
  ) |>
  left_join(
    capital_by_owner |>
      pivot_wider(names_from = ownership, values_from = all_of(
        c(component_vars, "gr_rk", "delta_effective")
      )),
    by = join_by(country, year),
    relationship = "one-to-one"
  ) |>
  left_join(
    capital_total |>
      rename_with(\(x) paste0(x, "_total"), -c(country, year)),
    by = join_by(country, year),
    relationship = "one-to-one"
  ) |>
  arrange(country, year)

# Retain the complete macro panel, including years before the capital anchor.
# Existing macro investment columns remain authoritative.
capital_join <- capital_wide |> select(-any_of(intersect(
  setdiff(names(capital_wide), c("country", "year")), names(panel_capital)
)))
panel_final <- panel_capital |>
  left_join(capital_join,
            by = join_by(country, year),
            relationship = "one-to-one") |>
  mutate(
    cor_g_macmod = share_rate(rk_g, rgdp),
    cor_p_macmod = share_rate(rk_p, rgdp),
    cor_total_macmod = share_rate(rk_total, rgdp),
    sh_rk_g = share_rate(rk_g, rk_total),
    sh_rk_p = share_rate(rk_p, rk_total)
  ) |>
  arrange(country, year)

# ==============================================================================
# 20. GRAPHICAL DIAGNOSTICS
# ==============================================================================

plt_industry_capital <- industry_capital_final |>
  filter(!industry %in% c("res_sec", "res_ter")) |>
  mutate(
    
    industry = recode(
      industry,
      min = "Mining",
      ind = "Manufacturing",
      utl = "Utilities",
      con = "Construction",
      trd = "Trade",
      oms = "Other market services"
    ),
    
    ownership = recode(
      ownership,
      g = "Public",
      p = "Private"
    )
    
  ) |>
  ggplot(
    aes(
      x = year,
      y = capital_stock,
      colour = ownership
    )
  ) +
  geom_line(linewidth = 0.7) +
  facet_wrap(
    vars(country, industry),
    scales = "free_y",
    ncol = 6
  ) +
  labs(
    title = "Detailed industry capital stocks",
    subtitle = "Public and private capital accumulation",
    x = NULL,
    y = "Real capital stock",
    colour = "Ownership"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom"
  )

print(plt_industry_capital)

plt_shares <- imf_final |>
  ggplot(aes(year, 100 * sh_nig_adj)) + geom_line() +
  geom_point(aes(colour = share_method), size = 0.8) +
  facet_wrap( ~ country) + theme_minimal() +
  labs(
    title = "Public investment shares",
    x = NULL,
    y = "Percent",
    colour = "Source"
  )

plt_weights <- panel |>
  select(country, year, all_of(paste0("wt_", sector_vars, "_adj"))) |>
  pivot_longer(-c(country, year), names_to = "sector", values_to = "weight") |>
  ggplot(aes(year, 100 * weight, colour = sector)) + geom_line() +
  facet_wrap( ~ country) + theme_minimal() +
  labs(title = "Smoothed sectoral allocation weights", x = NULL, y = "Percent")

plt_capital <- sector_capital_final |>
  ggplot(aes(year, capital_stock, colour = ownership)) + geom_line() +
  facet_grid(country ~ sector, scales = "free_y") + theme_minimal() +
  labs(title = "Sectoral real capital stocks", x = NULL, y = "Real capital stock")

plt_components <- sector_capital_final |>
  mutate(depreciation_loss = -depreciation_loss) |>
  pivot_longer(
    c(investment, depreciation_loss, net_investment),
    names_to = "component",
    values_to = "value"
  ) |>
  ggplot(aes(year, value, colour = component, linetype = ownership)) +
  geom_hline(yintercept = 0, colour = "grey70") + geom_line() +
  facet_grid(country ~ sector, scales = "free_y") + theme_minimal() +
  labs(title = "Capital accumulation components", x = NULL, y = "Real value")

plt_benchmark <- benchmark_audit |>
  ggplot(aes(year, benchmark_gap_pct, colour = ownership)) + geom_line() +
  facet_grid(country ~ sector, scales = "free_y") + theme_minimal() +
  labs(title = "Deviation from IMF-scaled capital benchmark", x = NULL, y = "Percent")

# ==============================================================================
# 21. EXPORT DIAGNOSTICS AND PRODUCTION DATABASES
# ==============================================================================

configuration <- tibble(
  extended_year,
  calibration_end,
  smoothing_order,
  weight_smoothing_order = k,
  depreciation = "delta_adj (S1)",
  initialization = "Earliest common eligible flow year minus one"
)
openxlsx::write.xlsx(
  list(
    Configuration = configuration,
    Shares = share_validation,
    Panel = panel_validation,
    Depreciation = dep_validation,
    Initialization = capital_initialization,
    Candidates = capital_initialization_candidates,
    Capital_validation = capital_validation,
    Benchmark = benchmark_audit,
    Sectoral_capital = sector_capital_final,
    Industry_mapping = industry_mapping,
    Industry_weights = industry_weights,
    Weight_validation = industry_weight_validation,
    Hierarchy_validation = industry_capital_validation,
    Hierarchy_summary = industry_validation_summary,
    Industry_capital = industry_capital_final,
    Capital_components = capital_wide
  ),
  file.path(validation_path, "sectoral_capital_stock_validation.xlsx"),
  overwrite = TRUE
)

plots <- list(
  imf_investment_shares = plt_shares,
  sectoral_weights = plt_weights,
  sectoral_capital_stock = plt_capital,
  sectoral_capital_components = plt_components,
  sectoral_capital_benchmark = plt_benchmark,
  industry_capital_stock = plt_industry_capital
)
for (nm in names(plots)) {
  ggsave(
    file.path(validation_path, paste0(nm, ".png")),
    plots[[nm]],
    width = 14,
    height = if (nm %in% c("imf_investment_shares", "sectoral_weights"))
      8
    else
      16,
    dpi = 300
  )
}

# Export diagnostics before gating production output. Historical missing flows
# before initialization are expected; gaps after initialization are not.
print(capital_validation, n = Inf)
stopifnot(
  all(capital_initialization$status == "OK"),
  nrow(capital_validation) == n_distinct(panel$country) *
    2L * (length(sector_list) + nrow(industry_mapping)),
  all(industry_capital_validation$status %in% c("OK", "INITIALIZATION")),
  nrow(industry_capital_validation) == sum(sector_capital_final$sector %in% c("sec", "ter")),
  # all(industry_weight_validation$status[industry_weight_validation$year >=
  #                                         capital_initialization$initial_year[match(industry_weight_validation$country,
  #                                                                                   capital_initialization$country)]] %in% c("OK")),
  all(capital_validation$status == "OK"),!anyDuplicated(panel_final[c("country", "year")])
)

outputs <- list(
  imf_investment_shares = imf_final,
  sectoral_capital_stock = sector_capital_final,
  industry_capital_stock = industry_capital_final,
  industry_capital_weights = industry_weights,
  industry_capital_validation = industry_capital_validation,
  capital_stock_all_long = capital_all,
  capital_stock_all_wide = capital_wide,
  capital_stock_components = capital_wide,
  macroeconomic_capital = panel_final,
  capital_stock_initialization = capital_initialization,
  capital_stock_validation = capital_validation,
  industry_capital_validation_summary = industry_validation_summary,
  capital_stock_benchmark = benchmark_audit
)
for (nm in names(outputs)) {
  arrow::write_parquet(outputs[[nm]], file.path(processed_path, paste0(nm, ".parquet")))
}

