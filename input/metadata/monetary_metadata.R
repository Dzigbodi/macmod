# ==============================================================================
# MONETARY STATISTICS — INDICATOR MAPPING
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. Monetary aggregates — MSMF 2000
# ------------------------------------------------------------------------------

monetary_aggregate_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  # Currency in circulation.
  "SF1400A0AP", "ncur",          "Currency in circulation",
  "SF1401A0AP", "ncur_issued",   "Currency issued",
  "SF1402A0AP", "ncur_bank",     "Currency held by banks",
  "SF1403A0AP", "ncur_gov",      "Currency held by treasury",
  
  # Transferable deposits.
  "SF1404A0AP", "ntd",           "Transferable deposits",
  "SF1405A0AP", "ntd_cb",        "Transferable deposits at BCEAO",
  "SF1406A0AP", "ntd_odc",       "Transferable deposits at ODC",
  "SF1407A0AP", "ntd_ccp_cne",   "Transferable deposits at CCP and CNE",
  
  # Narrow money.
  "SF1408A0AP", "nm1",           "Narrow money M1",
  
  # Other monetary deposits.
  "SF1409A0AP", "nod",           "Other monetary deposits",
  "SF1410A0AP", "nod_cb",        "Other monetary deposits at BCEAO",
  "SF1411A0AP", "nod_odc",       "Other monetary deposits at ODC",
  
  # Broad money.
  "SF1412A0AP", "nm2",           "Broad money M2",
  
  # Net foreign assets.
  "SF1413A0AP", "nfa",           "Total net foreign assets",
  "SF1414A0AP", "nfa_cb",        "BCEAO net foreign assets",
  "SF1415A0AP", "nfa_odc",       "ODC net foreign assets",
  
  # Domestic claims.
  "SF1416A0AP", "ndc",           "Domestic claims",
  "SF1417A0AP", "ncg",           "Net claims on central government",
  
  # Detailed government claims.
  "SF1418A0AP", "ncg_comp1",     "Government claims component 1",
  "SF1419A0AP", "ncg_comp2",     "Government claims component 2",
  
  # Claims on other sectors.
  "SF1420A0AP", "ncos",          "Claims on other sectors",
  "SF1421A0AP", "ncos_comp1",    "Other-sector claims component 1",
  "SF1422A0AP", "ncos_comp2",    "Other-sector claims component 2",
  
  # Nonmonetary liabilities.
  "SF1423A0AP", "nnml",          "Nonmonetary liabilities",
  "SF1424A0AP", "neq",           "Shares and other equity",
  "SF1425A0AP", "neq_comp1",     "Equity component 1",
  "SF1426A0AP", "neq_comp2",     "Equity component 2",
  
  "SF1427A0AP", "nnml_oth",      "Other nonmonetary liabilities",
  "SF1428A0AP", "nnml_comp1",    "Nonmonetary liabilities component 1",
  "SF1429A0AP", "nnml_comp2",    "Nonmonetary liabilities component 2",
  "SF1430A0AP", "nnml_comp3",    "Nonmonetary liabilities component 3",
  
  # Other items and monetary counterparts.
  "SF1431A0AP", "noin",          "Other items net",
  "SF1432A0AP", "noin_dep",      "Deposit-related counterpart",
  "SF1433A0AP", "nm2_cp",        "Total counterparts of M2"
)


# ------------------------------------------------------------------------------
# 2. Central bank survey — MSMF 2000
# ------------------------------------------------------------------------------

central_bank_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  # External position.
  "SF1434A0AP", "cb_nfa",          "Net foreign assets",
  "SF1435A0AP", "cb_gfa",          "Claims on nonresidents",
  "SF1436A0AP", "cb_fl",           "External liabilities",
  
  # Claims on depository corporations.
  "SF1437A0AP", "cb_codc",         "Claims on other depository corporations",
  
  # Government position.
  "SF1438A0AP", "cb_ncg",          "Net claims on central government",
  "SF1439A0AP", "cb_ncg_comp1",    "Government claims component 1",
  "SF1440A0AP", "cb_ncg_comp2",    "Government claims component 2",
  
  # Claims on other sectors.
  "SF1441A0AP", "cb_ncos",         "Claims on other sectors",
  "SF1442A0AP", "cb_ncos_comp1",   "Other-sector claims component 1",
  "SF1443A0AP", "cb_ncos_comp2",   "Other-sector claims component 2",
  "SF1444A0AP", "cb_ncos_comp3",   "Other-sector claims component 3",
  "SF1445A0AP", "cb_ncos_comp4",   "Other-sector claims component 4",
  
  # Monetary base.
  "SF1446A0AP", "nmb",             "Monetary base",
  "SF1447A0AP", "cb_mb_cur",       "Currency component of monetary base",
  "SF1448A0AP", "cb_mb_comp1",     "Monetary base component 1",
  "SF1449A0AP", "cb_mb_comp2",     "Monetary base component 2",
  
  # Other liabilities.
  "SF1450A0AP", "cb_lodc_oth",     "Other liabilities to ODC",
  "SF1451A0AP", "cb_dep_exm",      "Deposits and securities excluded from money",
  "SF1452A0AP", "cb_dep_exm_comp1","Excluded deposits component 1",
  "SF1453A0AP", "cb_dep_exm_comp2","Excluded deposits component 2",
  "SF1454A0AP", "cb_dep_exm_comp3","Excluded deposits component 3",
  "SF1455A0AP", "cb_dep_exm_comp4","Excluded deposits component 4",
  
  "SF1456A0AP", "cb_borrow",       "Borrowing",
  "SF1457A0AP", "cb_deriv",        "Financial derivatives",
  "SF1458A0AP", "cb_eq",           "Shares and other equity",
  "SF1459A0AP", "cb_oin",          "Other items net"
)

# ------------------------------------------------------------------------------
# 3. Other depository corporations — MSMF 2000
# ------------------------------------------------------------------------------

odc_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  # External position.
  "SF1460A0AP", "odc_nfa",         "Net foreign assets",
  "SF1461A0AP", "odc_gfa",         "Claims on nonresidents",
  "SF1462A0AP", "odc_fl",          "External liabilities",
  
  # Claims on central bank.
  "SF1463A0AP", "odc_ccb",         "Claims on central bank",
  "SF1464A0AP", "odc_ccb_comp1",   "Central bank claims component 1",
  "SF1465A0AP", "odc_ccb_comp2",   "Central bank claims component 2",
  "SF1466A0AP", "odc_ccb_comp3",   "Central bank claims component 3",
  
  # Government position.
  "SF1467A0AP", "odc_ncg",         "Net claims on central government",
  "SF1468A0AP", "odc_ncg_comp1",   "Government claims component 1",
  "SF1469A0AP", "odc_ncg_comp2",   "Government claims component 2",
  
  # Claims on other sectors.
  "SF1470A0AP", "odc_ncos",        "Claims on other sectors",
  "SF1471A0AP", "odc_ncos_comp1",  "Other-sector claims component 1",
  "SF1472A0AP", "odc_ncos_comp2",  "Other-sector claims component 2",
  "SF1473A0AP", "odc_ncos_comp3",  "Other-sector claims component 3",
  "SF1474A0AP", "odc_ncos_comp4",  "Other-sector claims component 4",
  
  # Liabilities.
  "SF1475A0AP", "odc_lcb",         "Liabilities to central bank",
  "SF1476A0AP", "odc_td",          "Transferable monetary deposits",
  "SF1477A0AP", "odc_od",          "Other monetary deposits",
  "SF1478A0AP", "odc_sec_m",       "Securities included in money",
  "SF1479A0AP", "odc_dep_exm",     "Deposits excluded from money",
  "SF1480A0AP", "odc_sec_exm",     "Securities excluded from money",
  
  "SF1481A0AP", "odc_borrow",      "Borrowing",
  "SF1482A0AP", "odc_deriv",       "Financial derivatives",
  "SF1483A0AP", "odc_ins",         "Insurance technical reserves",
  "SF1484A0AP", "odc_eq",          "Shares and other equity",
  "SF1485A0AP", "odc_oin",         "Other items net"
)

# ------------------------------------------------------------------------------
# 4. Supplementary monetary accounts
# ------------------------------------------------------------------------------

build_monetary_supplementary_mapping <- function(data) {
  
  data |>
    distinct(indicator_id, LIBELLE) |>
    mutate(
      indicator_number = as.integer(
        str_extract(indicator_id, "[0-9]{4}")
      )
    ) |>
    filter(
      between(indicator_number, 1486L, 1580L)
    ) |>
    mutate(
      
      account = case_when(
        
        between(indicator_number, 1486L, 1506L) ~
          "government_claims",
        
        between(indicator_number, 1507L, 1531L) ~
          "other_sector_claims",
        
        between(indicator_number, 1532L, 1580L) ~
          "foreign_assets"
      ),
      
      variable = case_when(
        
        account == "government_claims" ~
          paste0("ncg_", indicator_number),
        
        account == "other_sector_claims" ~
          paste0("ncos_", indicator_number),
        
        account == "foreign_assets" ~
          paste0("nfa_", indicator_number)
      ),
      
      description = LIBELLE
      
    ) |>
    select(
      indicator_id,
      variable,
      description,
      account
    ) |>
    distinct()
}


# ------------------------------------------------------------------------------
# 5. Derived monetary indicators
# ------------------------------------------------------------------------------

monetary_derived_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  "SF1581A0AP", "sh_dc_gdp",    "Domestic claims to GDP (%)",
  "SF1582A0AP", "sh_cos_gdp",   "Claims on other sectors to GDP (%)",
  "SF1583A0AP", "sh_mb_cover",  "Monetary issuance coverage rate"
)


# ------------------------------------------------------------------------------
# 6. Historical monetary statistics
# ------------------------------------------------------------------------------

monetary_historical_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  "SF1002A0AP", "nfa_cb_hist1",  "Central bank net foreign assets",
  "SF1011A0AP", "nfa_odc_hist1", "Banking sector net foreign assets",
  "SF1012A0AP", "nfa_hist1",     "Total net foreign assets",
  
  "SF1058A0AP", "nmb_hist",      "Monetary base",
  
  "SF1087A0AP", "nres_hist",     "Bank reserves",
  
  "SF1253A0AP", "nfa_hist",      "Total net foreign assets",
  "SF1254A0AP", "nfa_cb_hist",   "Central bank net foreign assets",
  "SF1255A0AP", "nfa_cb_hist2",  "Alternative central bank NFA",
  "SF1256A0AP", "nfa_odc_hist",  "Banking sector net foreign assets",
  
  "SF1257A0AP", "ndc_hist",      "Domestic credit",
  "SF1258A0AP", "ncg_hist",      "Net government position",
  "SF1259A0AP", "ncos_hist",     "Credit to the economy",
  
  "SF1264A0AP", "ncos_st_hist",  "Short-term credit",
  "SF1265A0AP", "ncos_lt_hist",  "Medium and long-term credit",
  
  "SF1269A0AP", "nm2_hist",      "Money supply",
  "SF1270A0AP", "ncur_hist",     "Currency in circulation",
  
  "SF1284A0AP", "ntd_hist",      "Bank sight deposits",
  "SF1285A0AP", "nod_hist",      "Bank time deposits",
  "SF1286A0AP", "nm1_hist",      "Monetary availability",
  "SF1287A0AP", "noin_hist",     "Other net liability items",
  
  "SF1308A0AP", "ncg_hist2",     "Net government position"
)



# ==============================================================================
# CONSOLIDATED MONETARY METADATA
# ==============================================================================

monetary_indicator_mapping <- bind_rows(
  
  monetary_aggregate_mapping |>
    mutate(
      account = "monetary_aggregate",
      methodology = "MSMF2000"
    ),
  
  central_bank_mapping |>
    mutate(
      account = "central_bank",
      methodology = "MSMF2000"
    ),
  
  odc_mapping |>
    mutate(
      account = "odc",
      methodology = "MSMF2000"
    ),
  
  monetary_derived_mapping |>
    mutate(
      account = "derived",
      methodology = "UNSPECIFIED"
    ),
  
  monetary_historical_mapping |>
    mutate(
      account = "historical",
      methodology = "HISTORICAL"
    )
)

stopifnot(
  !anyDuplicated(monetary_indicator_mapping$indicator_id),
  !anyDuplicated(monetary_indicator_mapping$variable)
)
