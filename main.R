# =============================================================================
# AFS Data Platform: main workflow
# =============================================================================
#
# Open afsdp_template.Rproj first, so that the working directory is the
# project folder and all paths below work.
#
# Each step is a separate script in R/. Ctrl + click (Cmd + click on Mac) on a
# file name to open it. The settings (country code, sub-indicators, ...) are
# at the top of each script.
#
# Run the steps one by one (Ctrl + Enter). You do not need to run Step 1 and
# Step 2 every time: once you have an .rds extract, start from Step 3.
# =============================================================================

library(tidyverse)


# ---- Step 1. Download -------------------------------------------------------
# Downloads the database and the reference tables into data/0_downloaded/.
# Run once, then only when you want the latest data (files are overwritten).

sys.source("R/0-Download_DB.R", envir = new.env())


# ---- Step 2. Extract (ETL) --------------------------------------------------
# Takes the data of one country, its regions and the World, and saves it as
# data/1_raw/afsdb-<iso3c>.rds.
# Change the country code at the top of the script.

sys.source("R/1-ETL.R", envir = new.env())


# ---- Step 3. Analyse --------------------------------------------------------
# Loads the .rds extract and draws an example chart in output/.

sys.source("R/2-Analysis.R", envir = new.env())


# ---- Your own steps ---------------------------------------------------------
# Add your own scripts here, for example:
# sys.source("R/3-My_report_tables.R", envir = new.env())
