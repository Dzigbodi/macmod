# ==============================================================================
# MACMOD - GOVERNMENT FINANCE STATISTICS METADATA
# ==============================================================================
#
# Description:
#   Map original government finance indicator codes to standardized
#   MACMOD variable names and English descriptions.
#
# Naming conventions:
#   n   : Nominal value
#   rev : Revenue
#   exp : Expenditure
#   bal : Balance
#   fin : Financing
#   sh  : Share or ratio
#
# ==============================================================================

gfs_indicator_mapping <- tibble::tribble(
  ~indicator_id, ~variable, ~description,
  
  # ============================================================================
  # 1. GOVERNMENT REVENUE
  # ============================================================================
  
  # Aggregate revenue
  "FP1001A0AP", "nrev_grt",    "Total revenue and grants",
  "FP1002A0AP", "nrev",        "Total revenue excluding grants",
  "FP1003A0AP", "nrev_cur",    "Current revenue",
  
  # Tax revenue
  "FP1004A0AP", "ntaxrev",     "Tax revenue",
  "FP1009A0AP", "ntaxrev_trd", "International trade taxes",
  "FP1013A0AP", "ntaxrev_oth", "Other taxes",
  "FP1014A0AP", "ntaxrev_dir", "Direct taxes",
  
  # Non-tax revenue
  "FP1015A0AP", "nnontaxrev",     "Non-tax revenue",
  "FP1016A0AP", "nnontaxrev_stb", "Stabilization fund revenue",
  "FP1017A0AP", "nnontaxrev_soc", "Social security contributions",
  "FP1018A0AP", "nnontaxrev_oth", "Other non-tax revenue",
  
  # Capital revenue
  "FP1019A0AP", "nrev_cap", "Capital revenue",
  
  # Grants
  "FP1020A0AP", "ngrt",     "Total grants",
  "FP1021A0AP", "ngrt_cur", "Current grants",
  "FP1022A0AP", "ngrt_cap", "Capital grants",
  
  
  # ============================================================================
  # 2. GOVERNMENT EXPENDITURE
  # ============================================================================
  
  # Aggregate expenditure
  "FP1023A0AP", "ngexp_nlend", "Total expenditure and net lending",
  "FP1024A0AP", "ngexp",       "Total expenditure",
  "FP1025A0AP", "ngexp_cur",   "Current expenditure",
  
  # Current expenditure components
  "FP1026A0AP", "ngexp_wage",  "Wages and salaries",
  "FP1027A0AP", "ngexp_trf",   "Transfers and subsidies",
  "FP1028A0AP", "ngexp_sub",   "Subsidies to public enterprises",
  "FP1029A0AP", "ngexp_coth",  "Other current expenditure",
  
  # Public debt interest
  "FP1030A0AP", "nint",     "Total public debt interest",
  "FP1031A0AP", "nint_dom", "Domestic public debt interest",
  "FP1033A0AP", "nint_ext", "External public debt interest",
  
  # Capital expenditure
  "FP1034A0AP", "ngexp_cap",     "Capital expenditure",
  "FP1035A0AP", "ngexp_cap_dom", "Domestically financed capital expenditure",
  "FP1036A0AP", "ngexp_cap_ext", "Externally financed capital expenditure",
  
  # Other expenditure and net lending
  "FP1038A0AP", "ngexp_oth", "Other expenditure",
  "FP1039A0AP", "ngexp_spc", "Special accounts and Treasury correspondents",
  "FP1040A0AP", "nnlend",    "Net lending",
  
  
  # ============================================================================
  # 3. GOVERNMENT FISCAL BALANCES
  # ============================================================================
  
  # Current and overall fiscal balances
  "FP1041A0AP", "nbal_cur",     "Current fiscal balance",
  "FP1042A0AP", "nbal_exgrt",   "Overall balance excluding grants, commitment basis",
  "FP1043A0AP", "nbal_ingrt",   "Overall balance including grants, commitment basis",
  
  # Changes in arrears
  "FP1044A0AP", "narr_chg",     "Changes in arrears",
  "FP1045A0AP", "narr_dom_chg", "Changes in domestic expenditure arrears",
  "FP1048A0AP", "narr_ext_chg", "Committed and unpaid external debt expenditure",
  
  # Cash balance
  "FP1050A0AP", "nbal_cash", "Overall fiscal balance, cash basis",
  
  # Primary balances
  "FP1051A0AP", "npbal_cur",   "Current primary balance",
  "FP1052A0AP", "npbal_base",  "Basic primary balance",
  "FP1053A0AP", "npbal_exgrt", "Primary balance excluding grants",
  
  # Basic fiscal balance
  "FP1097A0AP", "nbal_base", "Basic fiscal balance",
  
  
  # ============================================================================
  # 4. GOVERNMENT FINANCING
  # ============================================================================
  
  # Aggregate financing
  "FP1055A0AP", "nfin",     "Total financing",
  "FP1056A0AP", "nfin_ext", "External financing",
  
  # External financing components
  "FP1057A0AP", "nfin_ext_draw",   "External loan disbursements",
  "FP1058A0AP", "nfin_ext_proj",   "External project loans",
  "FP1059A0AP", "nfin_ext_prog",   "External programme loans",
  "FP1060A0AP", "nfin_ext_amort",  "External debt amortization",
  "FP1061A0AP", "nfin_ext_arr",    "Changes in external amortization arrears",
  "FP1062A0AP", "nfin_ext_resch",  "External debt rescheduling",
  "FP1063A0AP", "nfin_ext_cancel", "External debt cancellation",
  "FP1064A0AP", "nfin_ext_oth",    "Other external financing",
  
  # Domestic financing
  "FP1065A0AP", "nfin_dom",      "Domestic financing",
  "FP1066A0AP", "nfin_dom_cb",   "Financing through the BCEAO",
  "FP1070A0AP", "nfin_dom_bank", "Banking sector financing",
  "FP1074A0AP", "nfin_dom_com",  "Commercial bank financing",
  
  # Non-bank financing
  "FP1082A0AP", "nfin_dom_nbank", "Non-bank financing",
  "FP1086A0AP", "nfin_dom_priv",  "Privatization proceeds",
  "FP1087A0AP", "nfin_dom_noth",  "Other non-bank financing",
  
  # IMF financing
  "FP1137A0AP", "nfin_imf_draw",  "IMF disbursements",
  "FP1138A0AP", "nfin_imf_repay", "IMF repayments",
  
  
  # ============================================================================
  # 5. STATISTICAL DISCREPANCIES
  # ============================================================================
  
  "FP1089A0AP", "ngfs_er_omi", "Net fiscal errors and omissions",
  
  
  # ============================================================================
  # 6. FISCAL PERFORMANCE INDICATORS
  # ============================================================================
  
  # Fiscal balances relative to GDP
  "FP1090A0AP", "sh_bal_exgrt", "Overall balance excluding grants to GDP",
  "FP1098A0AP", "sh_bal_ingrt", "Overall balance including grants to GDP",
  
  # Tax performance
  "FP1091A0AP", "sh_taxburden", "Tax burden ratio",
  "FP1092A0AP", "sh_taxrev",    "Tax revenue to GDP",
  
  # Current expenditure
  "FP1093A0AP", "sh_gexp_cur", "Current expenditure to GDP",
  
  # Domestically financed investment
  # Definitions and units require confirmation.
  "FP1094A0AP", "ginv_dom_1094", "Domestically financed investment - FP1094",
  "FP1095A0AP", "ginv_dom_1095", "Domestically financed investment - FP1095",
  
  # Primary balance relative to tax revenue
  "FP1096A0AP", "sh_pbal_base_tax", "Basic primary balance to tax revenue"
)

# ==============================================================================
# GOVERNMENT FINANCE ACCOUNT CLASSIFICATION
# ==============================================================================

id_vars <- c("country", "year")


# ------------------------------------------------------------------------------
# 1. Government revenue
# ------------------------------------------------------------------------------

gfs_revenue_vars <- c(
  
  # Aggregate revenue
  "nrev_grt", "nrev", "nrev_cur",
  
  # Tax revenue
  "ntaxrev", "ntaxrev_trd",
  "ntaxrev_oth", "ntaxrev_dir",
  
  # Non-tax revenue
  "nnontaxrev", "nnontaxrev_stb",
  "nnontaxrev_soc", "nnontaxrev_oth",
  
  # Capital revenue
  "nrev_cap",
  
  # Grants
  "ngrt", "ngrt_cur", "ngrt_cap"
)


# ------------------------------------------------------------------------------
# 2. Government expenditure
# ------------------------------------------------------------------------------

gfs_expenditure_vars <- c(
  
  # Aggregate expenditure
  "ngexp_nlend", "ngexp", "ngexp_cur",
  
  # Current expenditure
  "ngexp_wage", "ngexp_trf",
  "ngexp_sub", "ngexp_coth",
  
  # Debt interest
  "nint", "nint_dom", "nint_ext",
  
  # Capital expenditure
  "ngexp_cap", "ngexp_cap_dom", "ngexp_cap_ext",
  
  # Other expenditure and net lending
  "ngexp_oth", "ngexp_spc", "nnlend"
)


# ------------------------------------------------------------------------------
# 3. Fiscal balances
# ------------------------------------------------------------------------------

gfs_balance_vars <- c(
  
  # Overall and current balances
  "nbal_cur", "nbal_exgrt", "nbal_ingrt",
  
  # Changes in arrears
  "narr_chg", "narr_dom_chg", "narr_ext_chg",
  
  # Cash balance
  "nbal_cash",
  
  # Primary balances
  "npbal_cur", "npbal_base", "npbal_exgrt",
  
  # Basic fiscal balance
  "nbal_base"
)


# ------------------------------------------------------------------------------
# 4. Government financing
# ------------------------------------------------------------------------------

gfs_financing_vars <- c(
  
  # Total financing
  "nfin",
  
  # External financing
  "nfin_ext",
  "nfin_ext_draw",
  "nfin_ext_proj",
  "nfin_ext_prog",
  "nfin_ext_amort",
  "nfin_ext_arr",
  "nfin_ext_resch",
  "nfin_ext_cancel",
  "nfin_ext_oth",
  
  # Domestic financing
  "nfin_dom",
  "nfin_dom_cb",
  "nfin_dom_bank",
  "nfin_dom_com",
  
  # Non-bank financing
  "nfin_dom_nbank",
  "nfin_dom_priv",
  "nfin_dom_noth",
  
  # IMF financing
  "nfin_imf_draw",
  "nfin_imf_repay"
)


# ------------------------------------------------------------------------------
# 5. Statistical discrepancies
# ------------------------------------------------------------------------------

gfs_discrepancy_vars <- c(
  "ngfs_er_omi"
)


# ------------------------------------------------------------------------------
# 6. Fiscal performance indicators
# ------------------------------------------------------------------------------

gfs_derived_vars <- c(
  "sh_bal_exgrt",
  "sh_bal_ingrt",
  "sh_taxburden",
  "sh_taxrev",
  "sh_gexp_cur",
  "ginv_dom_1094",
  "ginv_dom_1095",
  "sh_pbal_base_tax"
)


# ------------------------------------------------------------------------------
# 7. Consolidate government finance classification
# ------------------------------------------------------------------------------

gfs_accounts_vars <- list(
  revenue      = gfs_revenue_vars,
  expenditure  = gfs_expenditure_vars,
  balance      = gfs_balance_vars,
  financing    = gfs_financing_vars,
  discrepancy  = gfs_discrepancy_vars,
  derived      = gfs_derived_vars
)