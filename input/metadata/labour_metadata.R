# ==============================================================================
# ILOSTAT | ISIC REV. 4 TO MACMOD CONCORDANCE
# ==============================================================================

isic_macmod_mapping <- tibble::tribble(
  ~isic, ~sector, ~industry, ~description,
  "A",   "pri",   "pri",     "Agriculture, forestry and fishing",
  "B",   "sec",   "min",     "Mining and quarrying",
  "C",   "sec",   "ind",     "Manufacturing",
  "D",   "sec",   "utl",     "Electricity and gas supply",
  "E",   "sec",   "utl",     "Water supply and waste management",
  "F",   "sec",   "con",     "Construction",
  "G",   "ter",   "trd",     "Wholesale and retail trade",
  "H",   "ter",   "trs",     "Transportation and storage",
  "I",   "ter",   "oms",     "Accommodation and food services",
  "J",   "ter",   "oms",     "Information and communication",
  "K",   "ter",   "oms",     "Financial and insurance activities",
  "L",   "ter",   "oms",     "Real estate activities",
  "M",   "ter",   "oms",     "Professional and technical activities",
  "N",   "ter",   "oms",     "Administrative and support services",
  "O",   "ter",   "res_ter", "Public administration",
  "P",   "ter",   "res_ter", "Education",
  "Q",   "ter",   "res_ter", "Health and social work",
  "R",   "ter",   "res_ter", "Arts and recreation",
  "S",   "ter",   "res_ter", "Other service activities",
  "T",   "ter",   "res_ter", "Household activities",
  "U",   "ter",   "res_ter", "Extraterritorial organizations"
)

ilo_country_mapping <- tibble::tribble(
  ~country, ~country_label,
  "BEN",    "Benin",
  "BFA",    "Burkina Faso",
  "CIV",    "Côte d'Ivoire",
  "GNB",    "Guinea-Bissau",
  "MLI",    "Mali",
  "NER",    "Niger",
  "SEN",    "Senegal",
  "TGO",    "Togo"
)

# ==============================================================================
# ILOSTAT | BROAD SECTOR TO MACMOD CONCORDANCE
# ==============================================================================

broad_sector_mapping <- tibble::tribble(
  ~activity,      ~sector,
  "Total",        "total",
  "Agriculture",  "pri",
  "Industry",     "sec",
  "Services",     "ter"
)