# =============================================================================
# MACMOD - PACKAGE MANAGEMENT AND DEPENDENCIES
# =============================================================================

# -----------------------------------------------------------------------------
# 1. Define required packages
# -----------------------------------------------------------------------------

library_vec <- c(
  "tidyverse",
  "arrow",
  "openxlsx",
  "forecast"
)


# -----------------------------------------------------------------------------
# 2. Initialize the renv environment if necessary
# -----------------------------------------------------------------------------

if (!requireNamespace("renv", quietly = TRUE)) {
  install.packages("renv")
}

if (!file.exists("renv.lock")) {
  renv::init(bare = TRUE)
}


# -----------------------------------------------------------------------------
# 3. Identify and install missing packages
# -----------------------------------------------------------------------------

missing_packages <- setdiff(
  library_vec,
  rownames(installed.packages())
)

if (length(missing_packages) > 0L) {
  
  message(
    "Installing missing packages: ",
    paste(missing_packages, collapse = ", ")
  )
  
  renv::install(missing_packages)
  
} else {
  
  message("All required packages are already installed.")
  
}


# -----------------------------------------------------------------------------
# 4. Load required packages
# -----------------------------------------------------------------------------

invisible(
  lapply(library_vec, library, character.only = TRUE)
)


# -----------------------------------------------------------------------------
# 5. Update the project lockfile
# -----------------------------------------------------------------------------

renv::snapshot(
  type = "all",
  prompt = FALSE
)