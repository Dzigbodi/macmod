# ==============================================================================
# BALANCE OF PAYMENTS INDICATOR MAPPING — BPM6
# ==============================================================================

bop6_indicator_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  # ============================================================================
  # 1. CURRENT ACCOUNT
  # ============================================================================
  
  "SE1400A0AP", "nca",           "Current account balance",
  "SE1401A0AP", "nbal_gs",       "Goods and services balance",
  "SE1402A0AP", "nbal_goods",    "Goods balance",
  "SE1403A0AP", "nx_goods",      "Exports of goods FOB",
  "SE1419A0AP", "nm_goods",      "Imports of goods FOB",
  "SE1420A0AP", "nm_goods_cif",  "Imports of goods CIF",
  
  # ----------------------------------------------------------------------------
  # 1.1. Exports by commodity
  # ----------------------------------------------------------------------------
  
  "SE1404A0AP", "nx_oil",        "Petroleum exports",
  "SE1405A0AP", "nx_gold",       "Gold exports",
  "SE1406A0AP", "nx_cocoa",      "Cocoa exports",
  "SE1407A0AP", "nx_cotton",     "Cotton exports",
  "SE1408A0AP", "nx_rubber",     "Rubber exports",
  "SE1409A0AP", "nx_uranium",    "Uranium exports",
  "SE1410A0AP", "nx_phosphoric", "Phosphoric acid exports",
  "SE1411A0AP", "nx_wood",       "Wood exports",
  "SE1412A0AP", "nx_coffee",     "Coffee exports",
  "SE1413A0AP", "nx_zinc",       "Zinc exports",
  "SE1414A0AP", "nx_cashew",     "Cashew nut exports",
  "SE1415A0AP", "nx_oth",        "Other goods exports",
  "SE1416A0AP", "nx_oth_waemu",  "Other exports within WAEMU",
  "SE1417A0AP", "nx_reexp",      "Re-exports",
  "SE1418A0AP", "nx_merchant",   "Net exports under merchanting",
  
  "SE1471A0AP", "nx_tobacco",    "Tobacco and cigarette exports",
  "SE1472A0AP", "nx_livestock",  "Livestock product exports",
  "SE1473A0AP", "nx_hides",      "Hides and skins exports",
  "SE1474A0AP", "nx_shea",       "Shea kernel exports",
  "SE1475A0AP", "nx_cocoa_raw",  "Cocoa bean exports",
  "SE1476A0AP", "nx_cocoa_proc", "Processed cocoa exports",
  
  # ----------------------------------------------------------------------------
  # 1.2. Imports by commodity
  # ----------------------------------------------------------------------------
  
  "SE1421A0AP", "nm_food",       "Food imports CIF",
  "SE1422A0AP", "nm_cons",       "Other consumer goods imports CIF",
  "SE1423A0AP", "nm_oil",        "Petroleum imports CIF",
  "SE1424A0AP", "nm_inter",      "Intermediate goods imports CIF",
  "SE1425A0AP", "nm_cap",        "Capital goods imports CIF",
  "SE1426A0AP", "nm_oth",        "Other goods imports CIF",
  "SE1427A0AP", "nm_oth_waemu",  "Other imports within WAEMU",
  
  # ----------------------------------------------------------------------------
  # 1.3. Services
  # ----------------------------------------------------------------------------
  
  "SE1428A0AP", "nbal_serv",     "Services balance",
  "SE1429A0AP", "nx_serv",       "Services exports",
  "SE1430A0AP", "nx_travel",     "Travel services exports",
  "SE1431A0AP", "nm_serv",       "Services imports",
  "SE1432A0AP", "nm_freight",    "Freight and insurance imports",
  
  # ----------------------------------------------------------------------------
  # 1.4. Primary income
  # ----------------------------------------------------------------------------
  
  "SE1433A0AP", "npi_bop",       "Primary income balance",
  "SE1434A0AP", "npi_int",       "Interest on debt",
  
  # ----------------------------------------------------------------------------
  # 1.5. Secondary income
  # ----------------------------------------------------------------------------
  
  "SE1435A0AP", "nsi_bop",       "Secondary income balance",
  "SE1436A0AP", "nsi_gov",       "Government secondary income",
  "SE1437A0AP", "nsi_budget",    "Government budget support",
  "SE1438A0AP", "nsi_oth",       "Other sectors secondary income",
  "SE1439A0AP", "nsi_remit",     "Migrant remittances",
  
  
  # ============================================================================
  # 2. CAPITAL ACCOUNT
  # ============================================================================
  
  "SE1440A0AP", "nka",           "Capital account balance",
  "SE1441A0AP", "nka_nfa",       "Non-produced non-financial assets",
  "SE1442A0AP", "nka_trf",       "Capital transfers",
  "SE1443A0AP", "nka_gov",       "Government capital transfers",
  "SE1444A0AP", "nka_debtforg",  "Government debt forgiveness",
  "SE1445A0AP", "nka_gov_oth",   "Other government capital transfers",
  "SE1446A0AP", "nka_oth",       "Other sectors capital transfers",
  "SE1447A0AP", "nca_ka",        "Current and capital account balance",
  
  
  # ============================================================================
  # 3. FINANCIAL ACCOUNT
  # ============================================================================
  
  "SE1448A0AP", "nfa_bop",       "Financial account balance",
  "SE1449A0AP", "nfdi",          "Direct investment",
  "SE1450A0AP", "nfpi",          "Portfolio investment",
  "SE1451A0AP", "nfder",         "Financial derivatives",
  "SE1452A0AP", "nfoi",          "Other investment",
  
  # ----------------------------------------------------------------------------
  # 3.1. Other investment
  # ----------------------------------------------------------------------------
  
  "SE1453A0AP", "nfoi_gov",      "Government other investment",
  "SE1454A0AP", "nfoi_draw",     "Government loan disbursements",
  "SE1455A0AP", "nfoi_arr",      "Changes in government arrears",
  "SE1456A0AP", "nfoi_resch",    "Government debt rescheduling",
  "SE1457A0AP", "nfoi_exc",      "Other exceptional government financing",
  "SE1458A0AP", "nfoi_amort",    "Government debt amortization",
  "SE1459A0AP", "nfoi_oth",      "Other sectors other investment",
  
  
  # ============================================================================
  # 4. EXCEPTIONAL FINANCING — MEMORANDUM ITEMS
  # ============================================================================
  
  "SE1460A0AP", "nexcfin",       "Exceptional financing",
  "SE1461A0AP", "nexcfin_arr",   "Exceptional financing through arrears",
  "SE1462A0AP", "nexcfin_resch", "Exceptional financing through rescheduling",
  "SE1463A0AP", "nexcfin_forg",  "Exceptional financing through debt forgiveness",
  "SE1464A0AP", "nexcfin_oth",   "Other exceptional financing",
  
  
  # ============================================================================
  # 5. OVERALL BALANCE AND EXTERNAL ASSETS
  # ============================================================================
  
  "SE1465A0AP", "nbop_er_omi",   "Net errors and omissions",
  "SE1466A0AP", "nbal_bop",      "Overall balance of payments",
  "SE1467A0AP", "nbop_adj",      "Statistical adjustment",
  "SE1468A0AP", "nbal_bop_adj",  "Adjusted overall balance",
  "SE1469A0AP", "nfa_reval",     "Revaluations and other non-transaction flows",
  "SE1470A0AP", "dnfa",          "Change in net foreign assets",
  
  
  # ============================================================================
  # 6. DERIVED INDICATORS
  # ============================================================================
  
  "SE1486A0AP", "sh_coverage",   "Export-import coverage ratio",
  "SE1487A0AP", "sh_open",       "Trade openness ratio",
  "SE1488A0AP", "sh_ca",         "Current account to GDP",
  "SE1489A0AP", "sh_ca_exgrt",   "Current account excluding grants to GDP",
  "SE1490A0AP", "nca_exgrt",     "Current account excluding government grants",
  "SE1491A0AP", "sh_fdi",        "Foreign direct investment to GDP",
  "SE1492A0AP", "gr_fdi",        "Foreign direct investment growth",
  "SE1493A0AP", "sh_bal_bop",    "Overall balance to GDP",
  
  # ============================================================================
  # 7. SUPPLEMENTARY EXTERNAL TRADE INDICATORS
  # ============================================================================
  
  "SE1496A0AP", "nm_serv_xwaemu", "Services imports outside WAEMU",
  "SE1497A0AP", "nm_gs_xwaemu",   "Goods and services imports outside WAEMU"
)


# ==============================================================================
# BALANCE OF PAYMENTS ACCOUNT DEFINITIONS
# ==============================================================================

id_vars <- c("country", "year")


# ------------------------------------------------------------------------------
# 1. Current account
# ------------------------------------------------------------------------------

bop_current_vars <- c(
  "nca",
  "nbal_gs",
  "nbal_goods",
  "nx_goods",
  "nm_goods",
  "nm_goods_cif",
  "nbal_serv",
  "nx_serv",
  "nm_serv",
  "nx_travel",
  "nm_freight",
  "npi_bop",
  "npi_int",
  "nsi_bop",
  "nsi_gov",
  "nsi_budget",
  "nsi_oth",
  "nsi_remit"
)


# ------------------------------------------------------------------------------
# 2. Commodity exports
# ------------------------------------------------------------------------------

bop_export_vars <- c(
  "nx_goods",
  "nx_oil",
  "nx_gold",
  "nx_cocoa",
  "nx_cotton",
  "nx_rubber",
  "nx_uranium",
  "nx_phosphoric",
  "nx_wood",
  "nx_coffee",
  "nx_zinc",
  "nx_cashew",
  "nx_oth",
  "nx_oth_waemu",
  "nx_reexp",
  "nx_merchant",
  "nx_tobacco",
  "nx_livestock",
  "nx_hides",
  "nx_shea",
  "nx_cocoa_raw",
  "nx_cocoa_proc"
)


# ------------------------------------------------------------------------------
# 3. Commodity imports
# ------------------------------------------------------------------------------

bop_import_vars <- c(
  "nm_goods",
  "nm_goods_cif",
  "nm_food",
  "nm_cons",
  "nm_oil",
  "nm_inter",
  "nm_cap",
  "nm_oth",
  "nm_oth_waemu",
  "nm_serv_xwaemu",
  "nm_gs_xwaemu"
)


# ------------------------------------------------------------------------------
# 4. Capital account
# ------------------------------------------------------------------------------

bop_capital_vars <- c(
  "nka",
  "nka_nfa",
  "nka_trf",
  "nka_gov",
  "nka_debtforg",
  "nka_gov_oth",
  "nka_oth",
  "nca_ka"
)


# ------------------------------------------------------------------------------
# 5. Financial account
# ------------------------------------------------------------------------------

bop_financial_vars <- c(
  "nfa_bop",
  "nfdi",
  "nfpi",
  "nfder",
  "nfoi",
  "nfoi_gov",
  "nfoi_draw",
  "nfoi_arr",
  "nfoi_resch",
  "nfoi_exc",
  "nfoi_amort",
  "nfoi_oth"
)


# ------------------------------------------------------------------------------
# 6. Exceptional financing
# ------------------------------------------------------------------------------

bop_exceptional_vars <- c(
  "nexcfin",
  "nexcfin_arr",
  "nexcfin_resch",
  "nexcfin_forg",
  "nexcfin_oth"
)


# ------------------------------------------------------------------------------
# 7. External closure
# ------------------------------------------------------------------------------

bop_closure_vars <- c(
  "nbop_er_omi",
  "nbal_bop",
  "nbop_adj",
  "nbal_bop_adj",
  "nfa_reval",
  "dnfa"
)


# ------------------------------------------------------------------------------
# 8. Derived indicators
# ------------------------------------------------------------------------------

bop_derived_vars <- c(
  "sh_coverage",
  "sh_open",
  "sh_ca",
  "sh_ca_exgrt",
  "nca_exgrt",
  "sh_fdi",
  "gr_fdi",
  "sh_bal_bop"
)


# ------------------------------------------------------------------------------
# 9. Consolidated account definitions
# ------------------------------------------------------------------------------

bop_accounts_vars <- list(
  current     = bop_current_vars,
  exports     = bop_export_vars,
  imports     = bop_import_vars,
  capital     = bop_capital_vars,
  financial   = bop_financial_vars,
  exceptional = bop_exceptional_vars,
  closure     = bop_closure_vars,
  derived     = bop_derived_vars
)


# ==============================================================================
# BALANCE OF PAYMENTS INDICATOR MAPPING — BPM5
# ==============================================================================

bop5_indicator_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  # Current account.
  "SE1002A0AP", "nca",          "Current account balance",
  "SE1003A0AP", "nca_cr",       "Current account credit",
  "SE1004A0AP", "nca_db",       "Current account debit",
  
  # Goods and services.
  "SE1005A0AP", "nbal_goods",   "Goods balance",
  "SE1006A0AP", "nx_goods",     "Goods exports",
  "SE1007A0AP", "nbal_gs",      "Goods and services balance",
  "SE1008A0AP", "nm_goods",     "Goods imports",
  
  # Services.
  "SE1021A0AP", "nbal_serv",    "Services balance",
  "SE1022A0AP", "nx_serv",      "Services exports",
  "SE1023A0AP", "nm_serv",      "Services imports",
  
  "SE1024A0AP", "nbal_transp",  "Transport services balance",
  "SE1025A0AP", "nx_transp",    "Transport services exports",
  "SE1026A0AP", "nm_transp",    "Transport services imports",
  
  "SE1027A0AP", "nbal_freight", "Freight balance",
  "SE1028A0AP", "nx_freight",   "Freight exports",
  "SE1029A0AP", "nm_freight",   "Freight imports",
  
  "SE1030A0AP", "nbal_travel",  "Travel services balance",
  "SE1031A0AP", "nx_travel",    "Travel services exports",
  "SE1032A0AP", "nm_travel",    "Travel services imports",
  
  # Income.
  "SE1039A0AP", "npi_bop",      "Income balance",
  "SE1043A0AP", "npi_cr",       "Income credit",
  "SE1044A0AP", "npi_db",       "Income debit",
  
  "SE1045A0AP", "npi_wage",     "Compensation of employees",
  "SE1046A0AP", "npi_wage_cr",  "Compensation of employees credit",
  "SE1047A0AP", "npi_wage_db",  "Compensation of employees debit",
  
  "SE1048A0AP", "npi_inv",      "Investment income",
  "SE1052A0AP", "npi_inv_cr",   "Investment income credit",
  "SE1053A0AP", "npi_inv_db",   "Investment income debit",
  
  "SE1054A0AP", "npi_pubint",   "Public debt interest",
  "SE1055A0AP", "npi_pubint_cr","Public debt interest credit",
  "SE1056A0AP", "npi_pubint_db","Public debt interest debit",
  
  # Current transfers.
  "SE1057A0AP", "nsi_bop",      "Current transfers balance",
  "SE1058A0AP", "nsi_cr",       "Current transfers credit",
  "SE1059A0AP", "nsi_db",       "Current transfers debit",
  
  "SE1060A0AP", "nsi_gov",      "Government current transfers",
  "SE1061A0AP", "nsi_gov_cr",   "Government current transfers credit",
  "SE1063A0AP", "nsi_gov_db",   "Government current transfers debit",
  
  "SE1064A0AP", "nsi_oth",      "Other sectors current transfers",
  "SE1065A0AP", "nsi_oth_cr",   "Other sectors current transfers credit",
  "SE1066A0AP", "nsi_oth_db",   "Other sectors current transfers debit",
  
  # Capital and financial accounts.
  "SE1067A0AP", "nka_fa",       "Capital and financial account",
  
  "SE1070A0AP", "nka_trf",      "Capital transfers",
  "SE1073A0AP", "nka_gov",      "Government capital transfers",
  "SE1076A0AP", "nka_debtforg", "Debt forgiveness",
  "SE1082A0AP", "nka_gov_oth",  "Other government capital transfers",
  "SE1085A0AP", "nka_oth",      "Other sectors capital transfers",
  "SE1088A0AP", "nka_nfa",      "Non-produced non-financial assets",
  
  # Direct investment.
  "SE1094A0AP", "nfdi",         "Direct investment",
  "SE1097A0AP", "nfdi_out",     "Direct investment abroad",
  "SE1100A0AP", "nfdi_in",      "Direct investment in reporting economy",
  
  # Portfolio investment.
  "SE1103A0AP", "nfpi",         "Portfolio investment",
  "SE1106A0AP", "nfpi_out",     "Portfolio investment abroad",
  "SE1109A0AP", "nfpi_in",      "Portfolio investment in reporting economy",
  
  # Other investment.
  "SE1112A0AP", "nfoi",         "Other investment",
  "SE1115A0AP", "nfoi_out",     "Other investment abroad",
  "SE1118A0AP", "nfoi_gov_out", "Government other investment abroad",
  "SE1121A0AP", "nfoi_oth_out", "Other sectors investment abroad",
  "SE1124A0AP", "nfoi_in",      "Other foreign investment",
  "SE1127A0AP", "nfoi_gov_in",  "Government other foreign investment",
  "SE1130A0AP", "nfoi_oth_in",  "Other sectors foreign investment",
  
  # Exceptional financing.
  "SE1134A0AP", "nexcfin",      "Exceptional financing",
  "SE1137A0AP", "nexcfin_resch","Debt rescheduling",
  "SE1140A0AP", "nexcfin_forg", "Debt forgiveness",
  "SE1143A0AP", "nexcfin_arr",  "Arrears",
  "SE1146A0AP", "nexcfin_oth",  "Other exceptional financing",
  
  # External balance.
  "SE1149A0AP", "nbop_er_omi",  "Net errors and omissions",
  "SE1152A0AP", "nbal_bop",     "Overall balance",
  
  # External assets and liabilities.
  "SE1155A0AP", "nbop_ext_pos", "External assets and liabilities",
  "SE1158A0AP", "nbop_ma_pos",  "Monetary authorities external assets and liabilities",
  "SE1161A0AP", "nbop_ma_ast",  "Monetary authorities external assets",
  "SE1164A0AP", "nbop_ma_lia",  "Monetary authorities external liabilities",
  "SE1167A0AP", "nbop_imf_rev", "IMF account revaluation counterparts",
  "SE1170A0AP", "nbop_bk_pos",  "Banks external assets and liabilities",
  "SE1173A0AP", "nbop_bk_ast",  "Banks external assets",
  "SE1176A0AP", "nbop_bk_lia",  "Banks external liabilities"
)


# ==============================================================================
# BALANCE OF PAYMENTS INDICATOR MAPPING — BPM4
# ==============================================================================

bop4_indicator_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  # Goods.
  "SE1010A0AP", "nbal_goods",   "Goods balance",
  "SE1011A0AP", "nm_goods",     "Goods imports FOB",
  "SE1012A0AP", "nx_goods",     "Goods exports FOB",
  
  # Services.
  "SE1049A0AP", "nbal_serv",    "Services balance",
  "SE1050A0AP", "nm_serv",      "Services debit",
  "SE1051A0AP", "nx_serv",      "Services credit",
  
  # Travel.
  "SE1091A0AP", "nbal_travel",  "Travel balance",
  "SE1092A0AP", "nm_travel",    "Travel debit",
  "SE1093A0AP", "nx_travel",    "Travel credit",
  
  # Investment income.
  "SE1226A0AP", "npi_inv",      "Investment income",
  "SE1227A0AP", "npi_inv_db",   "Investment income debit",
  "SE1228A0AP", "npi_inv_cr",   "Investment income credit",
  
  # Unrequited transfers.
  "SE1310A0AP", "nsi_bop",      "Unrequited transfers balance",
  "SE1311A0AP", "nsi_db",       "Unrequited transfers debit",
  "SE1312A0AP", "nsi_cr",       "Unrequited transfers credit",
  
  "SE1319A0AP", "nsi_gov",      "Government transfers",
  "SE1314A0AP", "nsi_gov_db",   "Government transfers debit",
  "SE1315A0AP", "nsi_gov_cr",   "Government transfers credit",
  
  "SE1316A0AP", "nsi_oth",      "Private transfers",
  "SE1317A0AP", "nsi_oth_db",   "Private transfers debit",
  "SE1318A0AP", "nsi_oth_cr",   "Private transfers credit",
  
  # Errors and omissions.
  "SE1808A0AP", "nbop_er_omi",  "Net errors and omissions",
  
  # Freight and insurance.
  "SE1811A0AP", "nbal_freight", "Freight and insurance balance",
  "SE1812A0AP", "nx_freight",   "Freight and insurance credit",
  "SE1813A0AP", "nm_freight",   "Freight and insurance debit",
  
  # External debt interest.
  "SE1814A0AP", "npi_extint",   "External debt interest",
  "SE1815A0AP", "npi_extint_cr","External debt interest credit",
  "SE1816A0AP", "npi_extint_db","External debt interest debit",
  
  # Private capital.
  "SE1823A0AP", "ncap_priv",    "Private capital balance",
  "SE1826A0AP", "ncap_priv_lt", "Long-term private capital",
  "SE1829A0AP", "nfdi_priv_lt", "Long-term private direct investment",
  
  # Public capital.
  "SE1835A0AP", "ncap_pub",     "Public capital balance",
  "SE1839A0AP", "ncap_pub_lt",  "Long-term public capital",
  "SE1842A0AP", "ncap_pub_st",  "Short-term public capital",
  
  # Non-monetary capital.
  "SE1846A0AP", "ncap_nmon",    "Non-monetary capital balance",
  
  # Exceptional financing.
  "SE1849A0AP", "nexcfin",      "Exceptional financing",
  "SE1852A0AP", "nexcfin_resch","Debt rescheduling",
  "SE1855A0AP", "nexcfin_arr",  "Changes in payment arrears",
  "SE1858A0AP", "nexcfin_forg", "Debt cancellation",
  
  # Overall balance.
  "SE1861A0AP", "nbal_bop",     "Overall balance",
  
  # Monetary capital.
  "SE1862A0AP", "ncap_mon",     "Monetary capital account",
  "SE1863A0AP", "ncap_bceao",   "BCEAO monetary capital account",
  "SE1867A0AP", "ncap_othmon",  "Other monetary institutions capital",
  
  # Revaluation and monetary balance.
  "SE1870A0AP", "ncap_reval",   "Revaluation counterparts",
  "SE1873A0AP", "nbal_mon",     "Monetary balance"
)

# ==============================================================================
# CONSOLIDATED BALANCE OF PAYMENTS INDICATOR MAPPING
# ==============================================================================

bop_indicator_mapping <- bind_rows(
  
  bop4_indicator_mapping |>
    mutate(methodology = "BPM4"),
  
  bop5_indicator_mapping |>
    mutate(methodology = "BPM5"),
  
  bop6_indicator_mapping |>
    mutate(methodology = "BPM6")
  
) |>
  mutate(
    indicator_id = str_to_upper(str_trim(indicator_id))
  ) |>
  select(
    indicator_id,
    methodology,
    variable,
    description
  )


# ------------------------------------------------------------------------------
# Validate indicator mapping uniqueness
# ------------------------------------------------------------------------------

stopifnot(
  !anyDuplicated(bop_indicator_mapping$indicator_id)
)