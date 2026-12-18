# =============================================================================
# General Factsheet: main workflow
# =============================================================================
#
# Open afsdp-factsheet-general.Rproj first, so that the working directory is
# the project folder and all paths below work.
#
# Source this file (Ctrl + Shift + S) to run the whole workflow: extract,
# transform, render. The download (Step 1) is inside if (FALSE) and is NOT run:
# run it by hand (select the line, Ctrl + Enter) when you want the latest data.
#
# Each step is a separate script in R/. The settings (countries, years, ...)
# are at the top of each script.
# =============================================================================

library(tidyverse)

t0 <- Sys.time()

run_step <- function(title, file) {
  message("\n==== ", title, " (", file, ") ====")
  t <- Sys.time()
  sys.source(file, envir = new.env())
  message("     done in ", format(round(Sys.time() - t, 1)))
}


# ---- Step 1. Download (not run) ---------------------------------------------
# Downloads the database and the reference tables into data/0_downloaded/.
# Only when you want the latest data: files are overwritten.

if (FALSE) {
  run_step("Step 1. Download", "R/0-Download_DB.R")
}


# ---- Step 2. Extract --------------------------------------------------------
# All countries and regions -> data/1_raw/db-general_factsheet.rds

run_step("Step 2. Extract", "R/1-Extract-general_factsheet.R")


# ---- Step 3. Transform ------------------------------------------------------
# Factsheet content, country by country
#   -> data/2_processed/db-general_factsheet-countries.rds
#   -> data/2_processed/status_overview.csv
# Set `countries` at the top of the script to compute only some countries.

run_step("Step 3. Transform", "R/2-Transform-country.R")


# ---- Step 4. Render ---------------------------------------------------------
# One HTML factsheet per country -> output/general_factsheet_report/<iso3c>.html
# Set `countries` at the top of the script to render only some countries.
# Two versions, same result: choose one with `render_parallel`.
#   R/3-Render-report-parallel.R  several countries at a time (n_workers)
#   R/3-Render-report.R           one country after the other (simpler to debug)

render_parallel <- TRUE
# render_parallel <- FALSE

if (render_parallel) {
  run_step("Step 4. Render (parallel)", "R/3-Render-report-parallel.R")
} else {
  run_step("Step 4. Render", "R/3-Render-report.R")
}


message("\nAll steps done in ", format(round(Sys.time() - t0, 1)))
