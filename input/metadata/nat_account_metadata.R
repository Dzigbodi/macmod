# ==============================================================================
# MACMOD - NATIONAL ACCOUNTS INDICATOR CONCORDANCE
# ==============================================================================
#
# Description:
#   Harmonize original national accounts indicator codes with standardized
#   MACMOD variable names across countries.
#
# Naming convention:
#   n  : Nominal values (current prices)
#   r  : Real values (constant prices)
#   p  : Price indicators
#   gr : Growth rates
#   sh : Shares
#   ct : Contributions to growth
#
# ==============================================================================

nat_account_indicator_mapping <- tribble(
  ~indicator_id, ~variable, ~description,
  
  # ---------------------------------------------------------------------------
  # 1. Sectoral production
  # ---------------------------------------------------------------------------
  
  "SR1001A0BQ", "rgva_agr",   "Real agricultural value added",
  "SR1003A0BP", "ngva_min",   "Nominal mining and extraction value added",
  "SR1004A0BP", "ngva_ind",   "Nominal industrial value added",
  "SR1005A0BP", "ngva_utl",   "Nominal electricity, gas and water value added",
  "SR1006A0BP", "ngva_con",   "Nominal construction value added",
  "SR1008A0BP", "ngva_trd",   "Nominal trade value added",
  "SR1009A0BP", "ngva_trs",   "Nominal transportation and communication value added",
  "SR1010A0BP", "ngva_oms",   "Nominal other market services value added",
  
  # ---------------------------------------------------------------------------
  # 2. GDP and production aggregates
  # ---------------------------------------------------------------------------
  
  "SR1011A0BP", "ntaximp",    "Nominal import duties and taxes",
  "SR1011A0BQ", "rtaximp",    "Real import duties and taxes",
  
  "SR1012A0BP", "ngdp_mkt",   "Nominal market GDP",
  "SR1012A0BQ", "rgdp_mkt",   "Real market GDP",
  
  "SR1013A0BP", "ngdp_nmkt",  "Nominal non-market GDP",
  "SR1013A0BQ", "rgdp_nmkt",  "Real non-market GDP",
  
  "SR1014A0BP", "ngdp_fc",    "Nominal GDP at factor cost",
  "SR1014A0BQ", "rgdp_fc",    "Real GDP at factor cost",
  
  "SR1015A0BP", "ngdp",       "Nominal GDP",
  "SR1015A0BQ", "rgdp",       "Real GDP",
  
  # ---------------------------------------------------------------------------
  # 3. Final consumption
  # ---------------------------------------------------------------------------
  
  "SR1016A0BP", "nc",         "Nominal final consumption",
  "SR1016A0BQ", "rc",         "Real final consumption",
  
  "SR1017A0BP", "ngc",        "Nominal public consumption",
  "SR1017A0BQ", "rgc",        "Real public consumption",
  
  "SR1018A0BP", "npc",        "Nominal private consumption",
  "SR1018A0BQ", "rpc",        "Real private consumption",
  
  # ---------------------------------------------------------------------------
  # 4. Investment and capital formation
  # ---------------------------------------------------------------------------
  
  "SR1019A0BP", "ni",         "Nominal gross fixed capital formation",
  "SR1019A0BQ", "ri",         "Real gross fixed capital formation",
  
  "SR1020A0BP", "npi",        "Nominal private gross fixed capital formation",
  "SR1021A0BP", "ngi",        "Nominal public gross fixed capital formation",
  
  "SR1022A0BP", "ninv",       "Nominal changes in inventories",
  "SR1022A0BQ", "rinv",       "Real changes in inventories",
  
  # ---------------------------------------------------------------------------
  # 5. External trade
  # ---------------------------------------------------------------------------
  
  "SR1023A0BP", "nexp",       "Nominal exports of goods and non-factor services",
  "SR1023A0BQ", "rexp",       "Real exports of goods and non-factor services",
  
  "SR1024A0BP", "nimp",       "Nominal imports of goods and non-factor services",
  "SR1024A0BQ", "rimp",       "Real imports of goods and non-factor services",
  
  # ---------------------------------------------------------------------------
  # 6. Prices, national income and savings
  # ---------------------------------------------------------------------------
  
  "SR1025A0BP", "pgdp",       "GDP deflator",
  "SR1026A0BP", "ngnp",       "Nominal gross national product",
  "SR1036A0BP", "nsav",       "Nominal domestic savings",
  "SR1037A0BP", "ninv_tot",   "Nominal total investment",
  
  # ---------------------------------------------------------------------------
  # 7. Aggregate sectoral value added
  # ---------------------------------------------------------------------------
  
  "SR1038A0BP", "ngva_pri",   "Nominal primary sector value added",
  "SR1038A0BQ", "rgva_pri",   "Real primary sector value added",
  
  "SR1039A0BP", "ngva_sec",   "Nominal secondary sector value added",
  "SR1039A0BQ", "rgva_sec",   "Real secondary sector value added",
  
  "SR1040A0BP", "ngva_ter",   "Nominal tertiary sector value added",
  "SR1040A0BQ", "rgva_ter",   "Real tertiary sector value added",
  
  # ---------------------------------------------------------------------------
  # 8. Growth rates and macroeconomic ratios
  # ---------------------------------------------------------------------------
  
  "SR1041A0BP", "gr_rgdp",    "Real GDP growth rate",
  "SR1042A0BP", "sh_inv",     "Investment rate",
  "SR1043A0BP", "sh_sav",     "Domestic savings rate",
  
  # ---------------------------------------------------------------------------
  # 9. Sectoral output shares
  # ---------------------------------------------------------------------------
  
  "SR1044A0BP", "sh_gva_pri", "Primary sector share",
  "SR1045A0BP", "sh_gva_sec", "Secondary sector share",
  "SR1046A0BP", "sh_gva_ter", "Tertiary sector share",
  
  # ---------------------------------------------------------------------------
  # 10. Sectoral contributions to economic growth
  # ---------------------------------------------------------------------------
  
  "SR1047A0BP", "ct_gva_pri", "Primary sector contribution to growth",
  "SR1048A0BP", "ct_gva_sec", "Secondary sector contribution to growth",
  "SR1049A0BP", "ct_gva_ter", "Tertiary sector contribution to growth",
  
  # ---------------------------------------------------------------------------
  # 11. Public savings and investment ratios
  # ---------------------------------------------------------------------------
  
  "SR1050A0BP", "sh_gsav",    "Public domestic savings rate",
  "SR1051A0BP", "sh_ginv",    "Public investment rate"
)


# ==============================================================================
# MACMOD - NATIONAL ACCOUNTS CLASSIFICATION
# ==============================================================================
#
# Description:
#   Classify national accounts variables into distinct macroeconomic blocks
#   to facilitate data validation, accounting reconciliation, estimation,
#   and integration into the macroeconomic model.
#
# ==============================================================================


# ------------------------------------------------------------------------------
# 1. Common identification variables
# ------------------------------------------------------------------------------

id_vars <- c(
  "country",
  "year"
)


# ------------------------------------------------------------------------------
# 2. Production account
# ------------------------------------------------------------------------------
#
# Includes detailed sectoral value added, aggregate sectoral value added,
# import duties and taxes, and alternative measures of GDP.

production_vars <- c(
  
  # Detailed sectoral value added
  "rgva_agr",
  "ngva_min",
  "ngva_ind",
  "ngva_utl",
  "ngva_con",
  "ngva_trd",
  "ngva_trs",
  "ngva_oms",
  
  # Primary sector
  "ngva_pri",
  "rgva_pri",
  
  # Secondary sector
  "ngva_sec",
  "rgva_sec",
  
  # Tertiary sector
  "ngva_ter",
  "rgva_ter",
  
  # Import duties and taxes
  "ntaximp",
  "rtaximp",
  
  # Market and non-market GDP
  "ngdp_mkt",
  "rgdp_mkt",
  "ngdp_nmkt",
  "rgdp_nmkt",
  
  # GDP at factor cost
  "ngdp_fc",
  "rgdp_fc",
  
  # Aggregate GDP
  "ngdp",
  "rgdp"
)


# ------------------------------------------------------------------------------
# 3. Expenditure account
# ------------------------------------------------------------------------------
#
# Includes final consumption, gross fixed capital formation, changes
# in inventories, and international trade in goods and services.

expenditure_vars <- c(
  
  # Aggregate GDP
  "ngdp",
  "rgdp",
  
  # Total final consumption
  "nc",
  "rc",
  
  # Public consumption
  "ngc",
  "rgc",
  
  # Private consumption
  "npc",
  "rpc",
  
  # Gross fixed capital formation
  "ni",
  "ri",
  
  # Private and public investment
  "npi",
  "ngi",
  
  # Changes in inventories
  "ninv",
  "rinv",
  
  # Total investment
  "ninv_tot",
  
  # Exports
  "nexp",
  "rexp",
  
  # Imports
  "nimp",
  "rimp"
)


# ------------------------------------------------------------------------------
# 4. Price indicators
# ------------------------------------------------------------------------------
#
# Includes price indices and deflators used to establish the relationship
# between nominal and real macroeconomic aggregates.

price_vars <- c(
  "pgdp"
)


# ------------------------------------------------------------------------------
# 5. National income and savings
# ------------------------------------------------------------------------------
#
# Includes aggregate national income and domestic savings indicators.

income_savings_vars <- c(
  "ngnp",
  "nsav"
)


# ------------------------------------------------------------------------------
# 6. Derived macroeconomic indicators
# ------------------------------------------------------------------------------
#
# Includes growth rates, investment and savings ratios, sectoral output
# shares, and sectoral contributions to economic growth.

derived_vars <- c(
  
  # Real GDP growth
  "gr_rgdp",
  
  # Investment and savings rates
  "sh_inv",
  "sh_sav",
  
  # Sectoral output shares
  "sh_gva_pri",
  "sh_gva_sec",
  "sh_gva_ter",
  
  # Sectoral contributions to growth
  "ct_gva_pri",
  "ct_gva_sec",
  "ct_gva_ter",
  
  # Public savings and investment rates
  "sh_gsav",
  "sh_ginv"
)

