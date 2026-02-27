# global.R
# Package loading, constants, and storage initialisation.
# Sourced once when the Shiny app starts.

# ---- Packages ----------------------------------------------------------------
library(shiny)
library(bslib)
library(shinyjs)
library(dplyr)
library(purrr)
library(tibble)
library(stringr)
library(yaml)
library(glue)
library(jsonlite)
library(zip)
library(DT)
library(uuid)

# Redshift backend packages — loaded only when the backend requires them
if (tolower(Sys.getenv("SKILLS_HUB_BACKEND", "rds")) == "redshift") {
  library(DBI)
  if (requireNamespace("RPostgres", quietly = TRUE)) {
    library(RPostgres)
  } else if (requireNamespace("odbc", quietly = TRUE)) {
    library(odbc)
  } else {
    stop("Redshift backend requires RPostgres or odbc package.")
  }
}

# ---- Source all R/ files -----------------------------------------------------
walk(
  list.files("R", pattern = "\\.R$", full.names = TRUE, recursive = FALSE),
  source
)

# ---- Constants ---------------------------------------------------------------
APP_TITLE     <- "Skills Hub"
APP_VERSION   <- "1.0.0"
FILE_TYPES    <- c("SKILL", "CONTEXT", "AGENT")
MAX_UPLOAD_MB <- 2
MAX_UPLOAD_BYTES <- MAX_UPLOAD_MB * 1024 * 1024

# ---- Theme -------------------------------------------------------------------
skills_theme_light <- bs_theme(
  version    = 5,
  bootswatch = "flatly",
  primary    = "#2E86AB",
  secondary  = "#57CC99",
  font_scale = 0.95
)

skills_theme_dark <- bs_theme(
  version    = 5,
  bootswatch = "darkly",
  primary    = "#2E86AB",
  font_scale = 0.95
)

# ---- Storage init ------------------------------------------------------------
init_storage()

# ---- Shiny options -----------------------------------------------------------
options(shiny.maxRequestSize = MAX_UPLOAD_BYTES)
