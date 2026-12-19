# ==============================================================================
# MACMOD | 09. LABOUR INPUT CONSTRUCTION
# ==============================================================================
#
# Objective:
#   Construct sectoral and detailed-industry employment estimates using
#   ILOSTAT employment data classified according to ISIC Rev. 4.
#
# Methodology:
#   1. Restrict employment observations to both sexes.
#   2. Harmonize country and economic activity classifications.
#   3. Map ISIC Rev. 4 activities to MACMOD industries.
#   4. Aggregate employment within MACMOD industries.
#   5. Validate employment coverage and classification consistency.
#
# ==============================================================================


# ==============================================================================
# 0. INITIALIZE PROCESSING ENVIRONMENT
# ==============================================================================

rm(list = ls())
gc()

source("./script/00_dependencies.R")
source("./utilities/general_helper.R")
source("./input/metadata/labour_metadata.R")
source("./input/metadata/country_metadata.R")

readRenviron("./setting/general.Renviron")

readRenviron("./setting/labour.Renviron")

# ==============================================================================
# 1. PROCESSING PARAMETERS AND FILE LOCATIONS
# ==============================================================================

raw_path        <- read_env_var("raw_path")
processed_path  <- read_env_var("processed_path")
validation_path <- read_env_var("validation_path")

id_vars <- c("country", "year")



labour_start_year <- read_env_var("labour_start_year", type_fun = as.numeric)
weeks_per_year <- read_env_var("weeks_per_year", type_fun = as.numeric)

unit_emp <- read_env_var("unit_emp", type_fun = as.numeric)
unit_lf <- read_env_var("unit_lf", type_fun = as.numeric)
unit_unemp <- read_env_var("unit_unemp", type_fun = as.numeric)
unit_wkpop <- read_env_var("unit_wkpop", type_fun = as.numeric)
unit_pop <- read_env_var("unit_pop", type_fun = as.numeric)
unit_ur <- read_env_var("unit_ur", type_fun = as.numeric)


dir.create(processed_path,
           recursive = TRUE,
           showWarnings = FALSE)
dir.create(validation_path,
           recursive = TRUE,
           showWarnings = FALSE)

ilo_emp_file <- file.path(raw_path, read_env_var("ilo_emp"))

average_weekly_hours_file <- file.path(raw_path, read_env_var("average_weekly_hours"))
# labour_cost_file <- file.path(
#   raw_path,
#   read_env_var("labour_cost")
# )
labour_force_file <- file.path(raw_path, read_env_var("labour_force"))
unemployment_rate_file <- file.path(raw_path, read_env_var("unemployment_rate"))
unemployment_tot_file <- file.path(raw_path, read_env_var("unemployment_tot"))
workig_age_pop_file <- file.path(raw_path, read_env_var("workig_age_pop"))
pop_total_file <- file.path(raw_path, read_env_var("pop_total"))
# ==============================================================================
# 2. IMPORT AND HARMONIZE ILOSTAT EMPLOYMENT DATA
# ==============================================================================

ilo_raw <- ilo_emp_file |>
  read_delim(show_col_types = FALSE) |>
  filter(sex.label == "Total") |>
  mutate(
    # Extract the economic activity classification level.
    classification = str_match(classif1.label, "^Economic activity \\(([^)]+)\\):")[, 2],
    
    # Extract the economic activity description.
    activity = str_remove(classif1.label, "^Economic activity \\([^)]+\\):\\s*"),
    
    # Extract the ISIC Rev. 4 section code.
    isic = str_match(activity, "^([A-U])\\.")[, 2]
    
  ) |>
  rename(country_label = ref_area.label, year = time) |>
  inner_join(ilo_country_mapping, by = "country_label", relationship = "many-to-one") |>
  mutate(year = as.integer(year)) |>
  arrange(country, year)


# ==============================================================================
# 3. EXTRACT DETAILED ISIC REV. 4 EMPLOYMENT
# ==============================================================================

ilo_isic <- ilo_raw |>
  filter(classification == "ISIC-Rev.4", !is.na(isic)) |>
  inner_join(isic_macmod_mapping,
             by = join_by(isic),
             relationship = "many-to-one") |>
  transmute(country, year, sector, industry, isic, emp = obs_value * unit_emp) |>
  mutate(emp = if_else(is.finite(emp) & emp >= 0, emp, NA_real_)) |>
  arrange(country, sector, industry, isic, year)


# ==============================================================================
# 4. VALIDATE OBSERVATION UNIQUENESS
# ==============================================================================

ilo_duplicates <- ilo_isic |>
  count(country, year, isic, name = "n_obs") |>
  filter(n_obs > 1L)

if (nrow(ilo_duplicates) > 0L) {
  print(ilo_duplicates, n = Inf)
  
  stop(
    "Multiple employment observations exist for the same ",
    "country, year and ISIC section."
  )
}


# ==============================================================================
# 5. AGGREGATE EMPLOYMENT TO MACMOD INDUSTRIES
# ==============================================================================

# Determine the expected number of ISIC sections within each industry.

industry_structure <- isic_macmod_mapping |>
  summarise(n_expected = n_distinct(isic),
            .by = c(sector, industry))


# Aggregate detailed employment observations.

st <- ilo_isic |>
  summarise(
    n_isic = n_distinct(isic),
    n_valid = n_distinct(isic[is.finite(emp)]),
    emp = if (all(is.finite(emp)))
      sum(emp)
    else
      NA_real_,
    
    .by = c(country, sector, industry, year)
    
  ) |>
  left_join(industry_structure,
            by = join_by(sector, industry),
            relationship = "many-to-one") |>
  mutate(
    coverage = share_rate(n_valid, n_expected),
    
    emp = if_else(n_valid == n_expected, emp, NA_real_),
    
    status = case_when(
      n_valid == 0L         ~ "MISSING",
      n_valid < n_expected  ~ "INCOMPLETE",
      n_valid == n_expected ~ "OK",
      TRUE                 ~ "INVALID"
    )
    
  ) |>
  arrange(country, sector, industry, year)


# ==============================================================================
# 6. ASSESS HISTORICAL EMPLOYMENT COVERAGE
# ==============================================================================

employment_coverage <- st |>
  summarise(
    first_year = finite_stat(year[is.finite(emp)], min),
    
    last_year = finite_stat(year[is.finite(emp)], max),
    
    n_years = n_distinct(year),
    
    n_valid = sum(is.finite(emp)),
    
    n_missing = sum(!is.finite(emp)),
    
    n_incomplete = sum(status == "INCOMPLETE"),
    
    coverage = share_rate(n_valid, n_years),
    
    .by = c(country, sector, industry)
    
  ) |>
  arrange(country, sector, industry)

print(employment_coverage, n = Inf)


plt_employment_coverage <- st |>
  ggplot(aes(x = year, y = industry, fill = status)) +
  geom_tile() +
  facet_wrap(~ country, ncol = 2) +
  scale_fill_manual(
    values = c(
      "OK"         = "#238B45",
      "INCOMPLETE" = "#FDAE6B",
      "MISSING"    = "#DE2D26",
      "INVALID"    = "#756BB1"
    )
  ) +
  labs(
    title = "Historical industry employment coverage",
    subtitle = "ILOSTAT — ISIC Rev. 4",
    x = NULL,
    y = NULL,
    fill = "Status"
  ) +
  theme_minimal()

print(plt_employment_coverage)


# ==============================================================================
# 7. EXTRACT BROAD-SECTOR EMPLOYMENT BENCHMARKS
# ==============================================================================

labour_broad <- ilo_raw |>
  filter(classification == "Broad sector") |>
  inner_join(broad_sector_mapping,
             by = join_by(activity),
             relationship = "many-to-one") |>
  transmute(country, year, sector, emp = obs_value * unit_emp) |>
  arrange(country, sector, year)

stopifnot(!anyDuplicated(labour_broad[c("country", "year", "sector")]))


# ==============================================================================
# 8. IMPORT ADDITIONAL LABOUR MARKET INDICATORS
# ==============================================================================

#' Import an annual ILOSTAT indicator for the selected countries.
#' @param file Input file path.
#' @param variable Output variable name.
#' @param age_group Optional age classification.
#' @param multiplier Unit conversion factor.
#' @return A unique country-year data frame.
read_ilo_indicator <- function(file,
                               variable,
                               age_group = NULL,
                               multiplier = 1) {
  data <- read_delim(file, show_col_types = FALSE) |>
    filter(sex.label == "Total")
  if (!is.null(age_group)) {
    data <- data |> filter(classif1.label == age_group)
  }
  data <- data |>
    rename(country_label = ref_area.label) |>
    inner_join(ilo_country_mapping,
               by = "country_label",
               relationship = "many-to-one") |>
    transmute(country, year = as.integer(time), !!variable := obs_value * multiplier) |>
    arrange(country, year)
  stopifnot(!anyNA(data$year), !anyDuplicated(data[id_vars]))
  data
}

age_15plus <- "Age (Youth, adults): 15+"
average_weekly_hours_raw <- read_ilo_indicator(average_weekly_hours_file, "awh")
labour_force_raw <- read_ilo_indicator(labour_force_file, "lf", age_15plus, unit_lf)
unemployment_rate <- read_ilo_indicator(unemployment_rate_file, "ur", age_15plus, unit_ur)
unemployment_tot <- read_ilo_indicator(unemployment_tot_file, "unemp", age_15plus, unit_unemp)
workig_age_pop <- read_ilo_indicator(workig_age_pop_file, "wkpop", age_15plus, unit_wkpop)
pop_total <- read_ilo_indicator(pop_total_file, "pop", multiplier = unit_pop)

# ==============================================================================
# 9. COMPLETE THE COMMON COUNTRY-YEAR PANEL
# ==============================================================================

labour_total <- labour_broad |> filter(sector == "total") |> select(country, year, emp)
labour_market <- list(
  average_weekly_hours_raw,
  labour_force_raw,
  unemployment_rate,
  unemployment_tot,
  workig_age_pop,
  pop_total,
  labour_total
) |>
  reduce(\(x, y) full_join(x, y, by = join_by(country, year), relationship = "one-to-one"))

countries <- unique(country_mapping$Country)
labour_end_year <- max(labour_market$year, na.rm = TRUE)
stopifnot(is.finite(labour_end_year),
          labour_end_year >= labour_start_year)
calendar <- expand_grid(country = countries,
                        year = seq.int(labour_start_year, labour_end_year))
labour_market <- calendar |>
  left_join(labour_market,
            by = join_by(country, year),
            relationship = "one-to-one") |>
  arrange(country, year)

# ==============================================================================
# 10. VALIDATE REPORTED ACCOUNTING IDENTITIES AND SCREEN INPUTS
# ==============================================================================

labour_market <- labour_market |>
  mutate(
    lf_gap_raw = lf - emp - unemp,
    ur_gap_raw = ur - share_rate(unemp, lf),
    across(c(emp, lf, unemp, wkpop, pop, ur, awh), identity, .names = "{.col}_reported"),
    across(
      c(emp, lf, unemp, wkpop, pop),
      \(x) if_else(is.finite(x) & x >= 0, x, NA_real_)
    ),
    ur = if_else(is.finite(ur) &
                   between(ur, 0, 1), ur, NA_real_),
    awh = if_else(is.finite(awh) &
                    between(awh, 0, 168), awh, NA_real_)
  )

# ==============================================================================
# 11. RECONSTRUCT AND RECONCILE AGGREGATE LABOUR INPUTS
# ==============================================================================
# Priority: reported employment and labour force; derive unemployment as residual.
# Use identities before smoothing. Retain raw values for audit.

labour_market <- labour_market |>
  mutate(
    lf_seed = coalesce(
      lf,
      emp + unemp,
      if_else(ur < 1, share_rate(emp, 1 - ur), NA_real_),
      if_else(ur > 0, share_rate(unemp, ur), NA_real_)
    ),
    emp_seed = coalesce(
      emp,
      if_else(lf_seed >= unemp, lf_seed - unemp, NA_real_),
      lf_seed * (1 - ur)
    ),
    ur_seed = coalesce(if_else(
      between(share_rate(lf_seed - emp_seed, lf_seed), 0, 1),
      share_rate(lf_seed - emp_seed, lf_seed),
      NA_real_
    ), ur)
  ) |>
  mutate(across(
    c(lf_seed, ur_seed, pop, wkpop, awh),
    adaptive_triangular_smoothing,
    .names = "{.col}_sm"
  ),
  .by = country) |>
  mutate(
    lf_adj = lf_seed_sm,
    emp_adj = coalesce(emp_seed, lf_adj * (1 - ur_seed_sm)),
    # Do not silently cap incompatible observations.
    emp_adj = if_else(
      is.finite(lf_adj) & between(emp_adj, 0, lf_adj),
      emp_adj,
      NA_real_
    ),
    unemp_adj = lf_adj - emp_adj,
    ur_adj = share_rate(unemp_adj, lf_adj),
    lfpr = share_rate(lf_adj, wkpop_sm),
    er = share_rate(emp_adj, wkpop_sm),
    inactive = wkpop_sm - lf_adj,
    lf_gap = lf_adj - emp_adj - unemp_adj,
    ur_gap = ur_adj - share_rate(unemp_adj, lf_adj),
    emp_source = case_when(
      !is.finite(emp_adj) ~ "MISSING_OR_INCONSISTENT",
      is.finite(emp) ~ "REPORTED",
      is.finite(emp_seed) ~ "ACCOUNTING_IDENTITY",
      TRUE ~ "RECONSTRUCTED"
    ),
    avh = awh_sm * weeks_per_year,
    hours = emp_adj * avh
  )
average_weekly_hours <- labour_market |> select(country, year, awh, awh_sm)

# ==============================================================================
# 12. BENCHMARK BROAD-SECTOR EMPLOYMENT
# ==============================================================================
sector_list <- c("pri", "sec", "ter")
strict_sum <- function(x)   if (all(is.finite(x)))     sum(x) else   NA_real_

sectoral_labour <- tidyr::expand_grid(calendar, sector = sector_list) |>
  left_join(
    labour_broad |> filter(sector %in% sector_list),
    by = join_by(country, year, sector),
    relationship = "one-to-one"
  ) |>
  mutate(
    emp = if_else(is.finite(emp) & emp >= 0, emp, NA_real_),
    emp_sum = strict_sum(emp),
    weight = share_rate(emp, emp_sum),
    .by = c(country, year)
  ) |>
  arrange(country, sector, year) |>
  mutate(weight_adj = adaptive_triangular_smoothing(weight),
         .by = c(country, sector)) |>
  mutate(weight_adj = share_rate(weight_adj, strict_sum(weight_adj)),
         .by = c(country, year)) |>
  left_join(
    labour_market |> select(country, year, emp_adj, avh),
    by = join_by(country, year),
    relationship = "many-to-one"
  ) |>
  mutate(lab = emp_adj * weight_adj, hours = lab * avh)

# ==============================================================================
# 13. BENCHMARK DETAILED INDUSTRY EMPLOYMENT
# ==============================================================================
# Align transport with the existing capital hierarchy: transport is included
# in the tertiary residual, unless the capital module is expanded separately.
industry_keys <- isic_macmod_mapping |>
  filter(sector != "pri") |>
  mutate(industry = if_else(industry == "trs", "res_ter", industry)) |>
  distinct(sector, industry)

# Require both original tertiary residual and transport if mapped separately.
expected_parts <- isic_macmod_mapping |> filter(sector != "pri") |>
  distinct(sector, industry) |>
  mutate(target = if_else(industry == "trs", "res_ter", industry)) |>
  count(sector, target, name = "n_expected_parts")


industry_detail <- st |> filter(sector != "pri") |>
  mutate(target = if_else(industry == "trs", "res_ter", industry)) |>
  summarise(
    emp = strict_sum(emp),
    n_parts = n_distinct(industry),
    .by = c(country, year, sector, target)
  ) |>
  left_join(expected_parts,
            by = join_by(sector, target),
            relationship = "many-to-one") |>
  mutate(emp = if_else(n_parts == n_expected_parts, emp, NA_real_)) |>
  rename(industry = target)

industry_labour <- tidyr::expand_grid(calendar, industry_keys) |>
  left_join(
    industry_detail,
    by = join_by(country, year, sector, industry),
    relationship = "one-to-one"
  ) |>
  mutate(weight = share_rate(emp, strict_sum(emp)),
         .by = c(country, year, sector)) |>
  arrange(country, sector, industry, year) |>
  mutate(weight_adj = adaptive_triangular_smoothing(weight),
         .by = c(country, sector, industry)) |>
  mutate(
    weight_adj = share_rate(weight_adj, strict_sum(weight_adj)),
    .by = c(country, year, sector)
  ) |>
  left_join(
    sectoral_labour |> select(country, year, sector, parent_lab = lab, avh),
    by = join_by(country, year, sector),
    relationship = "many-to-one"
  ) |>
  mutate(lab = parent_lab * weight_adj, hours = lab * avh)

# ==============================================================================
# 14. VALIDATION AND COVERAGE
# ==============================================================================
labour_market_validation <- labour_market |>
  summarise(
    n_years = n(),
    n_missing_emp = sum(!is.finite(emp_adj)),
    n_missing_hours = sum(!is.finite(hours)),
    n_invalid_lfpr = sum(is.finite(lfpr) &
                           !between(lfpr, 0, 1)),
    n_invalid_population = sum(wkpop_sm > pop_sm, na.rm = TRUE),
    max_raw_lf_gap = finite_stat(abs(lf_gap_raw), max),
    max_raw_ur_gap = finite_stat(abs(ur_gap_raw), max),
    max_lf_gap = finite_stat(abs(lf_gap), max),
    .by = country
  )
sector_validation <- sectoral_labour |>
  summarise(
    emp_adj = first(emp_adj),
    lab_sum = strict_sum(lab),
    .by = c(country, year)
  ) |>
  mutate(
    gap = emp_adj - lab_sum,
    status = case_when(
      !is.finite(gap) ~ "MISSING",
      abs(gap) > 1e-8 * pmax(1, abs(emp_adj)) ~ "INCONSISTENT",
      TRUE ~ "OK"
    )
  )
industry_validation <- industry_labour |>
  summarise(
    parent_lab = first(parent_lab),
    lab_sum = strict_sum(lab),
    .by = c(country, year, sector)
  ) |>
  mutate(
    gap = parent_lab - lab_sum,
    status = case_when(
      !is.finite(gap) ~ "MISSING",
      abs(gap) > 1e-8 * pmax(1, abs(parent_lab)) ~ "INCONSISTENT",
      TRUE ~ "OK"
    )
  )

# ==============================================================================
# 15. INTEGRATE WITH CAPITAL AND NATIONAL ACCOUNTS
# ==============================================================================
labour_wide <- bind_rows(
  sectoral_labour |> transmute(country, year, industry = sector, lab, hours),
  industry_labour |> select(country, year, industry, lab, hours)
) |> pivot_wider(
  names_from = industry,
  values_from = c(lab, hours),
  names_glue = "{.value}_{industry}"
)
labour_final <- labour_market |> left_join(labour_wide,
                                           by = join_by(country, year),
                                           relationship = "one-to-one")
macro <- arrow::read_parquet(file.path(processed_path, "macroeconomic_capital.parquet"))
# Preserve existing macro columns; explicitly report collisions.
collisions <- intersect(setdiff(names(labour_final), id_vars), names(macro))
if (length(collisions))   message("Overlapping columns retained with _labour suffix: ",   paste(collisions, collapse = ", "))


macro_production <- macro |> left_join(
  labour_final,
  by = join_by(country, year),
  relationship = "one-to-one",
  suffix = c("", "_labour")
)
for (s in sector_list) {
  y <- paste0("rgva_", s)
  l <- paste0("lab_", s)
  h <- paste0("hours_", s)
  if (l %in% collisions)
    l <- paste0(l, "_labour")
  if (h %in% collisions)
    h <- paste0(h, "_labour")
  if (all(c(y, l, h) %in% names(macro_production))) {
    macro_production[[paste0("lp_", s)]] <- share_rate(macro_production[[y]], macro_production[[l]])
    macro_production[[paste0("hp_", s)]] <- share_rate(macro_production[[y]], macro_production[[h]])
  }
}

# ==============================================================================
# 16. EXPORT DIAGNOSTICS AND FINAL DATABASES
# ==============================================================================
openxlsx::write.xlsx(
  list(
    Market = labour_market_validation,
    Raw_coverage = employment_coverage,
    Sector = sector_validation,
    Industry = industry_validation
  ),
  file.path(validation_path, "labour_validation.xlsx"),
  overwrite = TRUE
)
ggsave(
  file.path(validation_path, "industry_employment_coverage.png"),
  plt_employment_coverage,
  width = 12,
  height = 9,
  dpi = 150
)
# Missing observations are retained, not silently converted to zero.
# Inspect diagnostics before using the production panel for estimation.
if (any(sector_validation$status != "OK") ||
    any(industry_validation$status != "OK") ||
    any(labour_market_validation$n_invalid_lfpr > 0) ||
    any(labour_market_validation$n_invalid_population > 0)) {
  warning("Labour validation requires review; see labour_validation.xlsx")
}
outputs <- list(
  labour_market = labour_market,
  sectoral_labour = sectoral_labour,
  industry_labour = industry_labour,
  labour_input = labour_final,
  macroeconomic_production = macro_production
)
for (nm in names(outputs)) {
  arrow::write_parquet(outputs[[nm]], file.path(processed_path, paste0(nm, ".parquet")))
}
print(labour_market_validation, n = Inf)
