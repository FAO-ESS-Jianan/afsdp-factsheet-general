# =============================================================================
# Step 2. Extract for the General Factsheet
# =============================================================================
#
# What it does
#   Takes ALL countries of dim_area and ALL regions of dim_region from the AFS
#   Data Platform and saves one .rds file, data/1_raw/db-general_factsheet.rds:
#     - country_data   all values of all countries and regions (land use
#                      included). Column area_type: country, world, region,
#                      sub_region or intermediate_region.
#     - ranking_data   all countries, not cut to a top N:
#                        $crops, $livestock : value_order_in_world and
#                                             product_order_in_country
#                        $fishery           : value_order_in_world for capture
#                                             and aquaculture
#     - dim_area, dim_region, cfg_stage_tbl (as downloaded)
#
#   Example of selecting afterwards:
#     db$country_data           |> filter(afs_m49_code == "152")
#     db$ranking_data$crops     |> filter(afs_m49_code == "152",
#                                         product_order_in_country <= 3)
#
# When to run it
#   Once, and again after Step 1 (R/0-Download_DB.R) has downloaded new data.
#   Run from the project (afsdp_template.Rproj).
#
# Next step: R/2-Transform-country.R
#
# Limits of the database (checked against the framework in cfg_stage_tbl)
#   - Crops: only main food groups, no single crops (wheat, maize, ...).
#   - Livestock: cattle meat only (item 867), not "Beef and Buffalo Meat".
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

# Sub-indicators to keep. NULL keeps all of them. If you give a list, the
# ranking and land use sub-indicators below are added to it automatically.
uid_keep <- NULL

# Ranking: sub-indicators (afs_uid), all are production quantities in tonnes
uid_rank <- list(
  # N0057 Citrus fruit is not listed: it is already part of N0059 Fruit.
  # N0060 Oilcrops (cake eq.) is not listed: same crops as N0061 (oil eq.).
  crops = c(
    "N0056",   # Cereals, primary
    "N0058",   # Fibre crops, fibre equivalent
    "N0059",   # Fruit, primary
    "N0061",   # Oilcrops, oil equivalent
    "N0062",   # Pulses, total
    "N0063",   # Roots and tubers, total
    "N0064",   # Sugar crops, primary
    "N0065",   # Treenuts, total
    "N0066"    # Vegetables, primary
  ),
  livestock = c(
    "44",      # Meat of cattle
    "41",      # Meat of pig
    "40",      # Meat, poultry
    "39",      # Sheep and goat meat
    "43",      # Eggs, primary
    "42"       # Milk, total
  ),
  fishery = c(
    "N0073",   # Capture fisheries, all species (aquatic plants not included)
    "N0074"    # Aquaculture, all species (aquatic plants not included)
  )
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

# Years to keep (afs_year), applied to all data and therefore to the rankings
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

# Only opens the file: nothing is loaded yet
stg_db <- open_dataset(file_loc$stg_db)


# ---- 3. List of areas: all countries and all regions -------------------------

areas <- bind_rows(
  dim_area   |> transmute(afs_m49_code = m49_code,    area_type = "country"),
  dim_region |> transmute(afs_m49_code = region_code, area_type = region_type)
)
area_codes <- areas$afs_m49_code


# ---- 4. Country and regional data (land use included) -----------------------

uid_rank_all <- unlist(uid_rank, use.names = FALSE)

# Filter before collect(): only these areas and years, only rows with a value
year_min <- years[1]
year_max <- years[2]

query <- stg_db |>
  filter(afs_m49_code %in% area_codes,
         afs_year >= year_min,
         afs_year <= year_max,
         !is.na(value))

if (!is.null(uid_keep)) {
  uid_query <- unique(c(uid_keep, uid_rank_all, uid_land))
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


# ---- 5. Rankings (all countries) --------------------------------------------

# Only countries are ranked, no regional totals
rank_df <- DF.country |>
  filter(area_type == "country",
         afs_uid %in% uid_rank_all,
         !is.na(afs_value)) |>
  select(afs_m49_code, afs_iso3c, afs_area_name,
         afs_uid, afs_indicator_name, afs_subindicator_name,
         afs_year, afs_value, afs_unit, afs_flag, afs_source_code)

# Each country must have one row per sub-indicator and year
if (anyDuplicated(rank_df[c("afs_m49_code", "afs_uid", "afs_year")]) > 0) {
  stop("Several rows per country, sub-indicator and year in the ranking data.")
}

#' Rank countries within each sub-indicator
#'
#' For each country the latest year of the group of sub-indicators is used
#' (so countries may be compared across different years: see afs_year).
#' Zero production gets no rank.
rank_in_world <- function(df, uids) {
  df |>
    filter(afs_uid %in% uids) |>
    filter(afs_year == max(afs_year), .by = afs_m49_code) |>
    filter(afs_value > 0) |>
    arrange(afs_uid, desc(afs_value)) |>
    mutate(value_order_in_world = row_number(), .by = afs_uid)
}

#' Order the products of each country by quantity (1 = largest)
order_in_country <- function(df) {
  df |>
    arrange(afs_m49_code, desc(afs_value)) |>
    mutate(product_order_in_country = row_number(), .by = afs_m49_code)
}

df.ranking.crops <- rank_df |>
  rank_in_world(uid_rank$crops) |>
  order_in_country()

df.ranking.livestock <- rank_df |>
  rank_in_world(uid_rank$livestock) |>
  order_in_country()

df.ranking.fishery <- rank_df |>
  rank_in_world(uid_rank$fishery) |>
  arrange(afs_m49_code, afs_uid)


# ---- 6. Save ----------------------------------------------------------------

output <- list(
  country_data  = DF.country,
  ranking_data  = list(
    crops     = df.ranking.crops,
    livestock = df.ranking.livestock,
    fishery   = df.ranking.fishery
  ),
  dim_area      = dim_area,
  dim_region    = dim_region,
  cfg_stage_tbl = cfg_stage_tbl
)

dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
write_rds(output, out_file, compress = "gz")

message("Done. Saved: ", out_file)
