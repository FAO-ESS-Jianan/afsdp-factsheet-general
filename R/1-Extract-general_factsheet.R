# =============================================================================
# Step 2. Extract for the General Factsheet
# =============================================================================
#
# What it does
#   Takes the countries of dim_area of the chosen categories (setting
#   country_categories, default FAO member nations) and ALL regions of
#   dim_region from the AFS Data Platform, and saves one .rds file,
#   data/1_raw/db-general_factsheet.rds:
#     - country_data   all values of these countries and of all regions (land
#                      use included). Column area_type: country, world,
#                      region, sub_region or intermediate_region.
#     - dim_area       only the countries kept: the transform and render steps
#                      take their list of countries from it
#     - dim_region, cfg_stage_tbl (as downloaded)
#
#   All kept countries are extracted, not only the one of a report: Outcome 1
#   compares the yields of a country with the lowest and highest values of
#   the other countries of its region (see R/2-transform/outcome1.R).
#
#   Example of selecting afterwards:
#     db$country_data |> filter(afs_m49_code == "152")
#
# When to run it
#   Once, and again after Step 1 (R/0-Download_DB.R) has downloaded new data.
#   Run from the project (afsdp_template.Rproj).
#
# Next step: R/2-Transform-country.R
#
# Limits of the database (checked against the framework in cfg_stage_tbl)
#   - Crops: only main food groups, no single crops (wheat, maize, ...).
#   - Livestock value: pig, cattle, sheep, eggs and chicken only. Milk has a
#     yield (N0072) but no value series.
#   - Land: no area for "Land area", "Forest land" or "Other land". Forest is
#     only available as a share of land area (665: 2015, 2020, 2025).
#   - Food supply by product (FBS: 642-657, 919) is in the framework but has
#     no values. Energy supply by food group: only all groups and fish.
#   - No coverage of all social protection, no population aged 15-24.
#   - Regional rows without an M49 code (e.g. World Bank "WLD", "LCN") are not
#     extracted, so World Bank sub-indicators have no regional or World values.
#
# Packages: tidyverse, arrow
# =============================================================================

library(arrow)
library(tidyverse)


# ---- 1. Settings: change these ----------------------------------------------

# Countries to keep, by their category in dim_area (column category):
#   "FAO MEMBER NATION", "FAO ASSOCIATE MEMBER", "NON FAO MEMBER", "TERRITORY".
# Only these countries are extracted, and the saved dim_area holds only them:
# the next steps (transform, render) take their list of countries from it.
# NULL keeps all countries.
country_categories <- c("FAO MEMBER NATION")

# Sub-indicators to keep. NULL keeps all of them. If you give a list, the
# Outcome 1 and land use sub-indicators below are added to it automatically.
uid_keep <- NULL

# Outcome 1 sub-indicators (see input/template/2_Outcome1_target_design_and_spec.pdf)
uid_o1 <- c(
  # A. Output, productivity and value addition
  "7", "972",                                   # crops, livestock gross production value (1000 Int$)
  "6",                                          # agriculture value added per worker
  "125",                                        # food, beverages and tobacco manufacturing value added
  # B. Production mix: value by group (1000 Int$) and yield
  "N0051", "N0052", "N0053", "N0054", "N0055",  # crops: cereals, fruit, roots, sugar, vegetables
  "N0067", "N0068", "N0069", "N0070", "N0071",  # livestock: pig, cattle, sheep, eggs, chicken
  "15", "16", "20", "21", "25",                 # crop yields (kg/ha)
  "34", "35", "36", "37", "38",                 # livestock yields
  # C. Other primary sectors
  "N0073", "N0074",                             # capture, aquaculture (tonnes)
  "N0075", "N0078",                             # roundwood (m3), planted forest (1000 ha)
  # D. Inputs and water
  "84", "85", "86",                             # fertilizer N, P2O5, K2O (kg/ha of cropland)
  "79",                                         # pesticides (kg/ha of cropland)
  "112", "115"                                  # agricultural share of water withdrawal, water use efficiency
)

# Land use sub-indicators (they are part of country_data)
uid_land <- c(
  "663",     # Agricultural land, area (1000 ha)
  "664",     # Cropland, area (1000 ha)
  "51",      # Permanent meadows and pastures, area (1000 ha)
  "665",     # Forest area, % of land area (SDG 15.1.1): a share, NOT an area
  "681",     # Annual forest area change rate (SDG 15.2.1)
  "N0078"    # Planted forest, area (1000 ha): only part of the forest land
)

# Years to keep (afs_year)
years <- c(2015, 2025)

# Data to remove, by area (M49) and source
exclude_data <- tribble(
  ~afs_m49_code, ~afs_source_code,
  "729",         "usda"        # Sudan: two different values per year
)

# Heavy JSON columns to leave out. DIMS and TIME_PERIOD are kept: they tell
# apart several rows of the same area and year (sex, age, month, ...).
json_cols_drop <- c("GEO", "SERIES", "ATTRS")

# Where the downloaded files are (Step 1)
file_loc <- list(
  stg_db        = "data/0_downloaded/exp_stg_long_tbl_merged.parquet",
  dim_area      = "data/0_downloaded/dim_ref_scope_country_tbl.csv",
  dim_region    = "data/0_downloaded/dim_ref_scope_region_tbl.parquet",
  cfg_stage_tbl = "data/0_downloaded/cfg_stage_tbl.csv"
)

# Where the extract is saved
out_file <- "data/1_raw/db-general_factsheet.rds"


# ---- 2. Read the reference tables and open the database ---------------------

missing_files <- unlist(file_loc)[!file.exists(unlist(file_loc))]
if (length(missing_files) > 0) {
  stop("File(s) not found: ", paste(missing_files, collapse = ", "),
       "\nRun Step 1 (download) first, and open the project from afsdp_template.Rproj.")
}

# CSV files are read as text, so that codes keep their leading zeros
dim_area      <- read_csv(file_loc$dim_area,      col_types = cols(.default = col_character()))
cfg_stage_tbl <- read_csv(file_loc$cfg_stage_tbl, col_types = cols(.default = col_character()))
dim_region    <- read_parquet(file_loc$dim_region)

# Keep only the countries of the chosen categories
if (!is.null(country_categories)) {
  unknown_cat <- setdiff(country_categories, dim_area$category)
  if (length(unknown_cat) > 0) warning("Category not in dim_area: ", paste(unknown_cat, collapse = ", "))
  dim_area <- dim_area |> filter(category %in% country_categories)
  if (nrow(dim_area) == 0) stop("No country left in dim_area: check country_categories.")
}
message("Countries kept: ", nrow(dim_area),
        if (is.null(country_categories)) " (all)" else paste0(" (", paste(country_categories, collapse = ", "), ")"))

# Only opens the file: nothing is loaded yet
stg_db <- open_dataset(file_loc$stg_db)

missing_o1 <- setdiff(uid_o1, cfg_stage_tbl$afs_uid)
if (length(missing_o1) > 0) warning("Outcome 1 afs_uid not in cfg_stage_tbl: ", paste(missing_o1, collapse = ", "))


# ---- 3. List of areas: all countries and all regions -------------------------

areas <- bind_rows(
  dim_area   |> transmute(afs_m49_code = m49_code,    area_type = "country"),
  dim_region |> transmute(afs_m49_code = region_code, area_type = region_type)
)
area_codes <- areas$afs_m49_code


# ---- 4. Country and regional data (land use included) -----------------------

# Filter before collect(): only these areas and years, only rows with a value
year_min <- years[1]
year_max <- years[2]

query <- stg_db |>
  filter(afs_m49_code %in% area_codes,
         afs_year >= year_min,
         afs_year <= year_max,
         !is.na(value))

if (!is.null(uid_keep)) {
  uid_query <- unique(c(uid_keep, uid_o1, uid_land))
  query <- query |> filter(afs_uid %in% uid_query)
}

# afs_value is the number; text values such as "<2.5" stay in the column value
# (afs_value is NA for them).
DF.country <- query |>
  select(-any_of(json_cols_drop)) |>
  collect() |>
  filter(!value %in% c("", "NaN")) |>
  anti_join(exclude_data, by = c("afs_m49_code", "afs_source_code")) |>
  left_join(areas, by = "afs_m49_code") |>
  relocate(area_type, .after = afs_m49_code) |>
  arrange(afs_m49_code, afs_uid, afs_year)


# ---- 5. Save ----------------------------------------------------------------

output <- list(
  country_data  = DF.country,
  dim_area      = dim_area,
  dim_region    = dim_region,
  cfg_stage_tbl = cfg_stage_tbl
)

dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
write_rds(output, out_file, compress = "gz")

message("Done. Saved: ", out_file)
