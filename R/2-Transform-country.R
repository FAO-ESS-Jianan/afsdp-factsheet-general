# =============================================================================
# Step 3. Transform: compute the factsheet content, country by country
# =============================================================================
#
# Input   data/1_raw/db-general_factsheet.rds   (from R/1-Extract-general_factsheet.R)
# Output  data/2_processed/db-general_factsheet-countries.rds
#           list named by iso3c; each element is one country:
#             $meta, $outcome1, $outcome2, $outcome3, $outcome4, $outcomeC
#           and each outcome is a list of blocks (p1, p2, ...)
#         data/2_processed/status_overview.csv
#           one row per country and block: status, latest year, note
#
#   Example:
#     db <- readRDS("data/2_processed/db-general_factsheet-countries.rds")
#     db$CHL$outcome1$p1$status
#     db$CHL$outcome1$p1$display
#
# The fields of a block and the status values are described at the top of
# R/2-transform/utils.R. The computations are in R/2-transform/outcome*.R.
#
# Run from the project (afsdp_template.Rproj).
# Packages: tidyverse
# =============================================================================

library(tidyverse)


# ---- 1. Settings: change these ----------------------------------------------

in_file     <- "data/1_raw/db-general_factsheet.rds"
out_file    <- "data/2_processed/db-general_factsheet-countries.rds"
status_file <- "data/2_processed/status_overview.csv"
script_dir  <- "R/2-transform"

# NULL = all countries of the extract (dim_area as saved by Step 2); or a test
# list such as c("CHL", "FRA")
countries <- NULL

# Links to the indicators on the AFS Data Platform (see R/2-transform/links.R)
link_settings <- list(
  url  = "https://data.review.fao.org/agrifood-systems-data/#/explore",
  from = 2015,
  to   = 2026
)


# ---- 2. Load functions and data ---------------------------------------------

for (f in c("utils.R", "targets.R", "outcome1.R", "outcome2.R", "outcome3.R", "outcome4.R",
            "outcome_cross.R", "links.R")) {
  source(file.path(script_dir, f), local = TRUE)
}

outcomes <- list(
  outcome1 = outcome1_blocks,
  outcome2 = outcome2_blocks,
  outcome3 = outcome3_blocks,
  outcome4 = outcome4_blocks,
  outcomeC = outcome_cross_blocks
)

# Sub-indicators of each block (for $uid and $links)
uids <- list(
  outcome1 = outcome1_uids,
  outcome2 = outcome2_uids,
  outcome3 = outcome3_uids,
  outcome4 = outcome4_uids,
  outcomeC = outcome_cross_uids
)

if (!file.exists(in_file)) stop(in_file, " not found: run R/1-Extract-general_factsheet.R first.")
db <- read_rds(in_file)

indicators <- indicator_table(db$cfg_stage_tbl)
missing_uids <- setdiff(unlist(uids), indicators$uid)
if (length(missing_uids) > 0) {
  warning("afs_uid not in cfg_stage_tbl: ", paste(missing_uids, collapse = ", "))
}


# ---- 3. Prepare the data: one list per area, split by sub-indicator ---------

data_by_area <- db$country_data |>
  transmute(
    area = afs_m49_code, uid = afs_uid,
    year = as.integer(afs_year), text = value, value = afs_value,
    unit = afs_unit, source = afs_source_code, flag = afs_flag,
    period = TIME_PERIOD
  ) |>
  select(area, uid, all_of(names(empty_series)))

data_by_area <- split(select(data_by_area, -area), data_by_area$area)
data_by_area <- map(data_by_area, \(d) split(select(d, -uid), d$uid))


# ---- 4. Country context -----------------------------------------------------

na_if_null <- function(x) if (length(x) == 0) NA_character_ else x

country_context <- function(iso) {
  a <- filter(db$dim_area, iso3c == iso)
  if (nrow(a) != 1) stop("Country not found in dim_area: ", iso)

  region_name <- function(code) na_if_null(db$dim_region$region_name[db$dim_region$region_code %in% code])
  reg_code <- a$m49_region_code
  sub_code <- a$m49_sub_region_code
  int_code <- a$m49_intermediate_region_code

  # Data of the countries of a region (the country itself included), named by
  # M49 code: used by Outcome 1 for the lowest and highest yields of the region
  peers_of <- function(code_col, code) {
    if (is.na(code)) return(list())
    codes <- db$dim_area$m49_code[db$dim_area[[code_col]] %in% code]
    compact(data_by_area[codes])
  }

  list(
    meta = list(
      iso3c = iso, m49_code = a$m49_code, name = a$list_name_en,
      region     = list(code = a$m49_region_code, name = a$m49_region_name),
      sub_region = list(code = sub_code, name = a$m49_sub_region_name),
      intermediate_region = list(code = int_code, name = a$m49_intermediate_region_name),
      has_data   = !is.null(data_by_area[[a$m49_code]]),
      generated_on = Sys.Date()
    ),
    data = list(
      country    = data_by_area[[a$m49_code]],
      world      = data_by_area[["001"]],
      region     = if (is.na(reg_code)) NULL else data_by_area[[reg_code]],
      sub_region = if (is.na(sub_code)) NULL else data_by_area[[sub_code]],
      intermediate_region = if (is.na(int_code)) NULL else data_by_area[[int_code]]
    ),
    areas = list(
      world      = list(code = "001", name = region_name("001")),
      region     = list(code = reg_code, name = a$m49_region_name),
      sub_region = list(code = sub_code, name = a$m49_sub_region_name),
      intermediate_region = list(code = int_code, name = a$m49_intermediate_region_name)
    ),
    peers = list(
      region              = peers_of("m49_region_code", reg_code),
      sub_region          = peers_of("m49_sub_region_code", sub_code),
      intermediate_region = peers_of("m49_intermediate_region_code", int_code)
    )
  )
}


# ---- 5. Compute -------------------------------------------------------------

# An error in one block is recorded in that block; the others still run
run_block <- function(block_fun, ctx) {
  tryCatch(block_fun(ctx), error = function(e) new_block("error", conditionMessage(e)))
}

run_country <- function(iso) {
  ctx <- country_context(iso)
  computed <- map(outcomes, \(blocks) map(blocks, \(f) check_block(run_block(f, ctx))))
  computed <- imap(computed, \(blocks, outcome) {
    add_links(blocks, uids[[outcome]], indicators, ctx$meta$m49_code, link_settings)
  })
  c(list(meta = ctx$meta), computed)
}

# The countries come from the extract: dim_area holds only the countries kept
# by R/1-Extract-general_factsheet.R (setting country_categories)
if (is.null(countries)) countries <- sort(db$dim_area$iso3c)
not_extracted <- setdiff(countries, db$dim_area$iso3c)
if (length(not_extracted) > 0) {
  stop("Not in the extract (see country_categories in R/1-Extract-general_factsheet.R): ",
       paste(not_extracted, collapse = ", "))
}

message("Computing ", length(countries), " countries ...")
result <- map(set_names(countries), run_country, .progress = TRUE)


# ---- 6. Status overview -----------------------------------------------------

status_overview <- imap(result, function(country, iso) {
  imap(country[names(outcomes)], function(blocks, outcome) {
    tibble(
      iso3c = iso, name = country$meta$name, outcome = outcome, block = names(blocks),
      status = map_chr(blocks, "status"),
      latest_year = map_int(blocks, \(b) as.integer(b$years$latest)),
      note = map_chr(blocks, "note")
    )
  }) |> list_rbind()
}) |> list_rbind()


# ---- 7. Save ----------------------------------------------------------------

dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
write_rds(result, out_file, compress = "gz")
write_excel_csv(status_overview, status_file, na = "")

print(count(status_overview, status))
if (any(status_overview$status == "error")) {
  warning("Some blocks failed: see status 'error' in ", status_file)
}
message("Done. Saved: ", out_file)
