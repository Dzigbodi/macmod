# ==============================================================================
# FOREIGN DIRECT INVESTMENT INDICATOR MAPPING
# ==============================================================================

fdi_sector_flow_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  "SE5000A0AP", "nfdi_in_sec_agr",  "Agriculture",
  "SE5001A0AP", "nfdi_in_sec_min",  "Mining and extraction",
  "SE5002A0AP", "nfdi_in_sec_man",  "Manufacturing",
  "SE5003A0AP", "nfdi_in_sec_ene",  "Energy production",
  "SE5004A0AP", "nfdi_in_sec_utl",  "Utility distribution",
  "SE5005A0AP", "nfdi_in_sec_con",  "Construction",
  "SE5006A0AP", "nfdi_in_sec_trd",  "Trade",
  "SE5007A0AP", "nfdi_in_sec_trs",  "Transportation",
  "SE5008A0AP", "nfdi_in_sec_acc",  "Accommodation and food services",
  "SE5009A0AP", "nfdi_in_sec_com",  "Communication",
  "SE5010A0AP", "nfdi_in_sec_fin",  "Financial intermediation",
  "SE5011A0AP", "nfdi_in_sec_re",   "Real estate",
  "SE5012A0AP", "nfdi_in_sec_oth",  "Other economic activities",
  "SE5013A0AP", "nfdi_in_sec_tot",  "Total inward FDI flows"
)

fdi_sector_stock_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  "SE5014A0AP", "nfdi_stock_sec_agr", "Agriculture",
  "SE5015A0AP", "nfdi_stock_sec_min", "Mining and extraction",
  "SE5016A0AP", "nfdi_stock_sec_man", "Manufacturing",
  "SE5017A0AP", "nfdi_stock_sec_ene", "Energy production",
  "SE5018A0AP", "nfdi_stock_sec_utl", "Utility distribution",
  "SE5019A0AP", "nfdi_stock_sec_con", "Construction",
  "SE5020A0AP", "nfdi_stock_sec_trd", "Trade",
  "SE5021A0AP", "nfdi_stock_sec_trs", "Transportation",
  "SE5022A0AP", "nfdi_stock_sec_acc", "Accommodation and food services",
  "SE5023A0AP", "nfdi_stock_sec_com", "Communication",
  "SE5024A0AP", "nfdi_stock_sec_fin", "Financial intermediation",
  "SE5025A0AP", "nfdi_stock_sec_re",  "Real estate",
  "SE5026A0AP", "nfdi_stock_sec_oth", "Other economic activities",
  "SE5027A0AP", "nfdi_stock_sec_tot", "Total inward FDI stocks"
)

fdi_geo_flow_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  # Africa.
  "SE5028A0AP", "nfdi_in_geo_afr",       "Africa",
  "SE5029A0AP", "nfdi_in_geo_waemu",     "WAEMU",
  "SE5030A0AP", "nfdi_in_geo_ecowas",    "ECOWAS excluding WAEMU",
  "SE5031A0AP", "nfdi_in_geo_cemac",     "CEMAC",
  "SE5032A0AP", "nfdi_in_geo_afr_oth",   "Other Africa",
  
  # Europe.
  "SE5033A0AP", "nfdi_in_geo_eur",       "Europe",
  "SE5034A0AP", "nfdi_in_geo_eu",        "European Union",
  "SE5035A0AP", "nfdi_in_geo_ez",        "Euro area",
  "SE5036A0AP", "nfdi_in_geo_fra",       "France",
  "SE5037A0AP", "nfdi_in_geo_deu",       "Germany",
  "SE5038A0AP", "nfdi_in_geo_ita",       "Italy",
  "SE5039A0AP", "nfdi_in_geo_esp",       "Spain",
  "SE5040A0AP", "nfdi_in_geo_eu_xez",    "European Union excluding euro area",
  "SE5041A0AP", "nfdi_in_geo_eur_xeu",   "Europe excluding European Union",
  "SE5042A0AP", "nfdi_in_geo_che",       "Switzerland",
  "SE5043A0AP", "nfdi_in_geo_tur",       "Türkiye",
  "SE5044A0AP", "nfdi_in_geo_rus",       "Russia",
  
  # Americas.
  "SE5045A0AP", "nfdi_in_geo_ame",       "Americas",
  "SE5046A0AP", "nfdi_in_geo_usa",       "United States",
  "SE5047A0AP", "nfdi_in_geo_can",       "Canada",
  
  # Asia.
  "SE5048A0AP", "nfdi_in_geo_asi",       "Asia",
  "SE5049A0AP", "nfdi_in_geo_chn",       "China",
  "SE5050A0AP", "nfdi_in_geo_jpn",       "Japan",
  "SE5051A0AP", "nfdi_in_geo_ind",       "India",
  
  # Other geographical origins.
  "SE5052A0AP", "nfdi_in_geo_oce",       "Oceania",
  "SE5053A0AP", "nfdi_in_geo_int",       "International institutions",
  "SE5054A0AP", "nfdi_in_geo_oth",       "Other origins"
)


fdi_geo_stock_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  # Africa.
  "SE5055A0AP", "nfdi_stock_geo_afr",     "Africa",
  "SE5056A0AP", "nfdi_stock_geo_waemu",   "WAEMU",
  "SE5057A0AP", "nfdi_stock_geo_ecowas",  "ECOWAS excluding WAEMU",
  "SE5058A0AP", "nfdi_stock_geo_cemac",   "CEMAC",
  "SE5059A0AP", "nfdi_stock_geo_afr_oth", "Other Africa",
  
  # Europe.
  "SE5060A0AP", "nfdi_stock_geo_eur",     "Europe",
  "SE5061A0AP", "nfdi_stock_geo_eu",      "European Union",
  "SE5062A0AP", "nfdi_stock_geo_ez",      "Euro area",
  "SE5063A0AP", "nfdi_stock_geo_fra",     "France",
  "SE5064A0AP", "nfdi_stock_geo_deu",     "Germany",
  "SE5065A0AP", "nfdi_stock_geo_ita",     "Italy",
  "SE5066A0AP", "nfdi_stock_geo_esp",     "Spain",
  "SE5067A0AP", "nfdi_stock_geo_eu_xez",  "European Union excluding euro area",
  "SE5068A0AP", "nfdi_stock_geo_eur_xeu", "Europe excluding European Union",
  "SE5069A0AP", "nfdi_stock_geo_che",     "Switzerland",
  "SE5070A0AP", "nfdi_stock_geo_tur",     "Türkiye",
  "SE5071A0AP", "nfdi_stock_geo_rus",     "Russia",
  
  # Americas.
  "SE5072A0AP", "nfdi_stock_geo_ame",     "Americas",
  "SE5073A0AP", "nfdi_stock_geo_usa",     "United States",
  "SE5074A0AP", "nfdi_stock_geo_can",     "Canada",
  
  # Asia.
  "SE5075A0AP", "nfdi_stock_geo_asi",     "Asia",
  "SE5076A0AP", "nfdi_stock_geo_chn",     "China",
  "SE5077A0AP", "nfdi_stock_geo_jpn",     "Japan",
  "SE5078A0AP", "nfdi_stock_geo_ind",     "India",
  
  # Other geographical origins.
  "SE5079A0AP", "nfdi_stock_geo_oce",     "Oceania",
  "SE5080A0AP", "nfdi_stock_geo_int",     "International institutions",
  "SE5081A0AP", "nfdi_stock_geo_tot",     "Total inward FDI stocks by origin"
)

# ==============================================================================
# CONSOLIDATED FDI INDICATOR MAPPING
# ==============================================================================

fdi_indicator_mapping <- bind_rows(
  
  fdi_sector_flow_mapping |>
    mutate(account = "sector_flow"),
  
  fdi_sector_stock_mapping |>
    mutate(account = "sector_stock"),
  
  fdi_geo_flow_mapping |>
    mutate(account = "geo_flow"),
  
  fdi_geo_stock_mapping |>
    mutate(account = "geo_stock")
)


# ------------------------------------------------------------------------------
# Validate metadata
# ------------------------------------------------------------------------------

stopifnot(
  nrow(fdi_indicator_mapping) == 82L,
  !anyDuplicated(fdi_indicator_mapping$indicator_id),
  !anyDuplicated(fdi_indicator_mapping$variable)
)


# ==============================================================================
# FDI ACCOUNT VARIABLE DEFINITIONS
# ==============================================================================

id_vars <- c("country", "year")

fdi_accounts_vars <- split(
  fdi_indicator_mapping$variable,
  fdi_indicator_mapping$account
)