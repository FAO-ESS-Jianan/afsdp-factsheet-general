# =============================================================================
# Outcome 1: Pre- and post-production
# =============================================================================

# Number of crop and livestock products shown (largest quantity first)
TOP_N_PRODUCTS <- 3

# Short product names for the report
PRODUCT_LABELS <- c(
  "N0056" = "Cereals",       "N0058" = "Fibre crops",      "N0059" = "Fruit",
  "N0061" = "Oilcrops",      "N0062" = "Pulses",           "N0063" = "Roots and tubers",
  "N0064" = "Sugar crops",   "N0065" = "Treenuts",         "N0066" = "Vegetables",
  "39" = "Sheep and goat meat", "40" = "Poultry meat",     "41" = "Pig meat",
  "42" = "Milk",             "43" = "Eggs",                "44" = "Cattle meat",
  "N0073" = "Capture",       "N0074" = "Aquaculture"
)


# p1: Value of agricultural production = crops (7) + livestock (972)
o1_p1 <- function(ctx) {
  crops     <- get_series(ctx$data$country, "7")
  livestock <- get_series(ctx$data$country, "972")
  if (nrow(crops) == 0 && nrow(livestock) == 0) return(block_no_data())

  # Only years with both parts, so that the total is never understated
  total <- inner_join(crops, livestock, by = "year", suffix = c("", "_lv")) |>
    mutate(value = value + value_lv) |>
    select(all_of(names(empty_series)))
  if (nrow(total) == 0) return(block_no_data("Only crops or only livestock is available"))

  m <- summarise_series(total)
  s <- block_status("ok", if (is.na(m$change_pct)) "change over time" else character(),
                    "Sum of crops (7) and livestock (972) gross production value")
  new_block(
    s$status, s$note,
    values = list(latest_value = m$latest_value, change_pct = m$change_pct,
                  time_series = m$series),
    display = list(value = fmt_num(m$latest_value, 0), unit = "thousand Int$",
                   year = as.character(m$latest_year), change = fmt_change(m$change_pct),
                   direction = direction(m$change_pct), since = as.character(m$baseline_year)),
    latest_year = m$latest_year, baseline_year = m$baseline_year,
    unit = m$unit, source = m$source, flag = m$flag
  )
}

# p2: Agriculture value added per worker
o1_p2 <- function(ctx) {
  simple_block(ctx, "6", unit_label = "US$", digits = 1, trend = TRUE)
}

# Ranking blocks (crops, livestock, fishery)
ranking_block <- function(df, top_n = Inf) {
  if (nrow(df) == 0) return(block_no_data("No production recorded for this country"))

  values <- df |>
    arrange(desc(afs_value)) |>
    slice_head(n = top_n) |>
    transmute(uid = afs_uid, item = unname(PRODUCT_LABELS[afs_uid]),
              value = afs_value, rank = value_order_in_world, year = afs_year)

  display <- values |>
    transmute(item, value = fmt_num(value / 1e6, 2), unit = "million tonnes",
              rank = ordinal(rank), year = as.character(year))

  new_block(
    "ok", values = list(items = values), display = list(items = display),
    latest_year = max(values$year), unit = first(df$afs_unit),
    source = first(df$afs_source_code), flag = NA_character_
  )
}

# p3.1 / p3.2: main crop and livestock products with their world rank
o1_p3.1 <- function(ctx) ranking_block(ctx$ranking$crops,     TOP_N_PRODUCTS)
o1_p3.2 <- function(ctx) ranking_block(ctx$ranking$livestock, TOP_N_PRODUCTS)

# p3.3: capture fisheries and aquaculture
o1_p3.3 <- function(ctx) {
  b <- ranking_block(ctx$ranking$fishery)
  if (b$status == "ok" && nrow(b$values$items) < 2) {
    gone <- setdiff(c("Capture", "Aquaculture"), b$values$items$item)
    b[c("status", "note")] <- block_status("ok", missing = gone)[c("status", "note")]
  }
  b
}

# p4: Value added of food, beverages and tobacco manufacturing
o1_p4 <- function(ctx) {
  simple_block(ctx, "125", unit_label = "USD million", digits = 1)
}

# p5: Water use efficiency in agriculture (SDG 6.4.1)
o1_p5 <- function(ctx) {
  simple_block(ctx, "115", unit_label = "USD per m3", digits = 2, compare = TRUE)
}

outcome1_blocks <- list(
  p1 = o1_p1, p2 = o1_p2,
  p3.1 = o1_p3.1, p3.2 = o1_p3.2, p3.3 = o1_p3.3,
  p4 = o1_p4, p5 = o1_p5
)

# Sub-indicators (afs_uid) of each block, used for the links to the AFS Data
# Platform (see R/2-transform/links.R). Names are short labels, shown when a
# source line lists several indicators of the same source.
outcome1_uids <- list(
  p1   = c(crops = "7", livestock = "972"),
  p2   = "6",
  p3.1 = c(crops = "N0056", "N0058", "N0059", "N0061", "N0062", "N0063", "N0064", "N0065", "N0066"),
  p3.2 = c(livestock = "44", "41", "40", "39", "43", "42"),
  p3.3 = c(capture = "N0073", aquaculture = "N0074"),
  p4   = "125",
  p5   = "115"
)
