# ==============================================================================
# MERCHANDISE TRADE — INDICATOR MAPPING
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. Exports by product
# ------------------------------------------------------------------------------

export_product_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  "SE3001A0BP", "nx_tot",          "Total merchandise exports",
  "SE3002A0BP", "nx_cocoa",        "Cocoa products",
  "SE3003A0BP", "nx_cocoa_raw",    "Cocoa beans",
  "SE3004A0BP", "nx_cocoa_proc",   "Processed cocoa products",
  "SE3005A0BP", "nx_coffee",       "Coffee products",
  "SE3006A0BP", "nx_cotton",       "Cotton products",
  "SE3007A0BP", "nx_cotton_seed",  "Seed cotton",
  "SE3008A0BP", "nx_cotton_fib",   "Cotton fibre",
  "SE3009A0BP", "nx_groundnut",    "Groundnuts",
  "SE3010A0BP", "nx_cashew",       "Cashew nuts",
  "SE3011A0BP", "nx_palm",         "Palm oil",
  "SE3012A0BP", "nx_banana",       "Bananas",
  "SE3013A0BP", "nx_pineapple",    "Pineapples",
  "SE3014A0BP", "nx_onion",        "Onions",
  "SE3015A0BP", "nx_rubber",       "Rubber",
  "SE3016A0BP", "nx_wood",         "Wood and wood products",
  "SE3017A0BP", "nx_livestock",    "Live animals",
  "SE3018A0BP", "nx_fish",         "Fishery products",
  "SE3019A0BP", "nx_gold",         "Gold",
  "SE3020A0BP", "nx_phosphate",    "Phosphate",
  "SE3021A0BP", "nx_uranium",      "Uranium",
  "SE3022A0BP", "nx_oil",          "Petroleum products",
  "SE3023A0BP", "nx_oil_crude",    "Crude petroleum",
  "SE3024A0BP", "nx_oil_refined",  "Refined petroleum",
  "SE3025A0BP", "nx_cement",       "Cement and clinker",
  "SE3026A0BP", "nx_salt",         "Salt",
  "SE3027A0BP", "nx_chemical",     "Chemical products",
  "SE3028A0BP", "nx_tobacco",      "Tobacco and cigarettes"
)

# ------------------------------------------------------------------------------
# 2. Imports by product
# ------------------------------------------------------------------------------

import_product_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  "SE3200A0BP", "nm_tot",          "Total merchandise imports",
  "SE3201A0BP", "nm_food",         "Food products",
  "SE3202A0BP", "nm_cereal",       "Cereals",
  "SE3203A0BP", "nm_rice",         "Rice",
  "SE3204A0BP", "nm_wheat",        "Wheat",
  "SE3205A0BP", "nm_dairy",        "Milk and dairy products",
  "SE3206A0BP", "nm_sugar",        "Sugar and confectionery",
  "SE3207A0BP", "nm_beverage",     "Beverages",
  "SE3208A0BP", "nm_tobacco",      "Tobacco",
  "SE3209A0BP", "nm_pharma",       "Pharmaceutical products",
  "SE3210A0BP", "nm_energy",       "Energy products",
  "SE3211A0BP", "nm_oil_crude",    "Crude petroleum",
  "SE3212A0BP", "nm_oil_refined",  "Refined petroleum and fuels",
  "SE3213A0BP", "nm_gas",          "Petroleum gas",
  "SE3214A0BP", "nm_inter",        "Intermediate goods",
  "SE3215A0BP", "nm_chemical",     "Chemical products",
  "SE3216A0BP", "nm_cement",       "Cement",
  "SE3217A0BP", "nm_cap",          "Capital goods",
  "SE3218A0BP", "nm_mach_mech",    "Mechanical machinery",
  "SE3219A0BP", "nm_mach_elec",    "Electrical machinery",
  "SE3220A0BP", "nm_transp_equip", "Transport equipment"
)

# ------------------------------------------------------------------------------
# 3. Geographical partner metadata
# ------------------------------------------------------------------------------

trade_partner_mapping <- tibble::tribble(
  ~partner_id, ~partner, ~partner_name, ~partner_type,
  
  # Europe.
  1L,  "EUR",   "Europe",                    "region",
  2L,  "EU",    "European Union",            "region",
  3L,  "EZ",    "Euro area",                 "region",
  4L,  "FRA",   "France",                    "country",
  5L,  "DEU",   "Germany",                   "country",
  6L,  "ITA",   "Italy",                     "country",
  7L,  "NLD",   "Netherlands",               "country",
  8L,  "GBR",   "United Kingdom",            "country",
  9L,  "BEL",   "Belgium",                   "country",
  
  # Africa.
  10L, "AFR",   "Africa",                    "region",
  11L, "WAEMU", "West African Monetary Union", "region",
  12L, "BEN",   "Benin",                     "country",
  13L, "BFA",   "Burkina Faso",              "country",
  14L, "CIV",   "Cote d'Ivoire",             "country",
  15L, "GNB",   "Guinea-Bissau",             "country",
  16L, "MLI",   "Mali",                      "country",
  17L, "NER",   "Niger",                     "country",
  18L, "SEN",   "Senegal",                   "country",
  19L, "TGO",   "Togo",                      "country",
  20L, "ECOWAS_XWAEMU", "ECOWAS excluding WAEMU", "region",
  21L, "NGA",   "Nigeria",                   "country",
  22L, "GHA",   "Ghana",                     "country",
  23L, "GIN",   "Guinea",                    "country",
  24L, "GMB",   "Gambia",                    "country",
  25L, "CEMAC", "Central African Monetary Community", "region",
  26L, "CMR",   "Cameroon",                  "country",
  27L, "GAB",   "Gabon",                     "country",
  28L, "ZAF",   "South Africa",              "country",
  29L, "TUN",   "Tunisia",                   "country",
  30L, "MAR",   "Morocco",                   "country",
  
  # Americas.
  31L, "AME",   "Americas",                  "region",
  32L, "USA",   "United States",             "country",
  33L, "CAN",   "Canada",                    "country",
  34L, "BRA",   "Brazil",                    "country",
  
  # Asia.
  35L, "ASI",   "Asia",                      "region",
  36L, "CHN",   "China",                     "country",
  37L, "JPN",   "Japan",                     "country",
  38L, "IND",   "India",                     "country",
  39L, "PAK",   "Pakistan",                  "country",
  40L, "ARE",   "United Arab Emirates",      "country",
  41L, "THA",   "Thailand",                  "country"
)


# ------------------------------------------------------------------------------
# 4. Exports by destination
# ------------------------------------------------------------------------------

export_partner_mapping <- trade_partner_mapping |>
  mutate(
    indicator_id = sprintf(
      "SE%04dA0BP",
      3100L + partner_id
    ),
    
    variable = paste0(
      "nx_geo_",
      str_to_lower(partner)
    ),
    
    description = paste(
      "Exports to",
      partner_name
    ),
    
    direction = "export"
  ) |>
  select(
    indicator_id,
    variable,
    description,
    partner,
    partner_name,
    partner_type,
    direction
  )

# ------------------------------------------------------------------------------
# 5. Imports by origin
# ------------------------------------------------------------------------------

import_partner_mapping <- trade_partner_mapping |>
  filter(
    
    # SE3312A0BP is absent from the supplied indicator dictionary.
    partner_id != 12L
    
  ) |>
  mutate(
    indicator_id = sprintf(
      "SE%04dA0BP",
      3300L + partner_id
    ),
    
    variable = paste0(
      "nm_geo_",
      str_to_lower(partner)
    ),
    
    description = paste(
      "Imports from",
      partner_name
    ),
    
    direction = "import"
  ) |>
  select(
    indicator_id,
    variable,
    description,
    partner,
    partner_name,
    partner_type,
    direction
  )

# ==============================================================================
# 6. CONSOLIDATED MERCHANDISE TRADE METADATA
# ==============================================================================

bilateral_trade_indicator_mapping <- bind_rows(
  
  export_product_mapping |>
    mutate(
      account = "export_product",
      direction = "export"
    ),
  
  import_product_mapping |>
    mutate(
      account = "import_product",
      direction = "import"
    ),
  
  export_partner_mapping |>
    mutate(
      account = "export_partner"
    ),
  
  import_partner_mapping |>
    mutate(
      account = "import_partner"
    )
)


# ------------------------------------------------------------------------------
# 6.1. Validate metadata
# ------------------------------------------------------------------------------

stopifnot(
  nrow(bilateral_trade_indicator_mapping) == 130L,
  !anyDuplicated(bilateral_trade_indicator_mapping$indicator_id),
  !anyDuplicated(bilateral_trade_indicator_mapping$variable)
)


# ------------------------------------------------------------------------------
# 6.2. Construct individual account definitions
# ------------------------------------------------------------------------------

bilateral_trade_accounts_vars <- split(
  bilateral_trade_indicator_mapping$variable,
  bilateral_trade_indicator_mapping$account
)

id_vars <- c("country", "year")
