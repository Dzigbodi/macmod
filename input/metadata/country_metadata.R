# ==============================================================================
# COUNTRY CODE CONCORDANCE
# ==============================================================================
#
# Description:
#   Map original country prefixes to country names and standardized
#   ISO 3166-1 alpha-3 country codes.

country_mapping <- tibble::tribble(
  ~country_code, ~country_name,   ~Country,
  "AAA",         "Côte d'Ivoire", "CIV",
  "BBB",         "Benin",         "BEN",
  "CCC",         "Burkina Faso",  "BFA",
  "DDD",         "Mali",          "MLI",
  "HHH",         "Niger",         "NER",
  "KKK",         "Senegal",       "SEN",
  "SSS",         "Guinea-Bissau", "GNB",
  "TTT",         "Togo",          "TGO"
)
