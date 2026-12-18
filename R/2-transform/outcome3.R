# =============================================================================
# Outcome 3: Protected environment and natural resources
# =============================================================================
#
# Design and rules: input/template/2_Outcome3_target_design_and_spec.pdf
# (mockup input/template/General_Outcome3_ASM_12_15_26.html)
#   A  a1_2  agricultural land donut and composition table (A1, A2)
#      a3    agricultural land area trend
#   B  b1    forest area ring; b2, b3 key biodiversity areas protected
#            (terrestrial, freshwater); b4 fish stocks; b2 to b4 with targets
#   C  c1    cropland nutrient use efficiency (N, P, K) with regional marker
#      c2, c3  water stress, total and caused by agriculture, position lines
#   D  d1    agrifood systems emissions; d2 by component; d3 intensity of the
#            three most emission-intensive products
#
# Rules used here (helpers in R/2-transform/utils.R)
#   R3  land changes: trend_class(), always drawn in grey by the report
#   R4  emission change: trend_class(), red up, green down
#   R5  emissions intensity: rank by the latest value, first three with data
#   R7  each element uses the latest year of its own series
#   Region: compare_region() (sub-region, else region), values
#   only as published by the platform, never computed
#
# Not in the platform: the shares of arable land and permanent crops (open
# point 3). Their rows have status "no_uid" and the report asks to replace
# the indicator. When the platform adds them, fill share_uid and area_uid
# in O3_LAND.


# ---- Settings ----------------------------------------------------------------

# A1, A2: categories of agricultural land. share_uid: share of agricultural
# land (%); area_uid: area (1000 ha). NA = no afs_uid in the platform.
O3_LAND <- tribble(
  ~key,              ~label,                           ~share_uid, ~area_uid, ~color,
  "pastures",        "Permanent meadows and pastures", "52",       "51",      "#A9D179",
  "arable",          "Arable land",                    NA,         NA,        "#5E9E3A",
  "permanent_crops", "Permanent crops",                NA,         NA,        "#1E4620"
)

# C1: nutrients, in the order of the page
O3_NUTRIENTS <- c(Nitrogen = "671", Phosphorus = "A6711", Potassium = "A6712")

# D2: components, from the bottom layer to the top one
O3_COMPONENTS <- tribble(
  ~key,       ~label,                     ~uid,  ~color,
  "farm",     "Farm gate",                "691", "#2A4C33",
  "luc",      "Land-use change",          "692", "#BFCB94",
  "prepost",  "Pre- and post-production", "693", "#5E7D4C"
)
O3_EMISSIONS_TOTAL <- "690"

# D3: products of the emissions intensity series (kg CO2eq per kg)
O3_INTENSITY <- c(
  "Rice" = "697", "Chicken meat" = "698", "Cereals excluding rice" = "699",
  "Hen eggs" = "700", "Cattle milk" = "701", "Cattle meat" = "702",
  "Buffalo meat" = "703", "Pig meat" = "704", "Sheep meat" = "705", "Goat meat" = "706"
)
O3_INTENSITY_N <- 3


#' Unit of a series stored in thousands (1000 ha, kt): millions with one
#' decimal, or thousands when the value is below 0.1 million (small countries
#' would otherwise read 0.0)
o3_scale <- function(v, big, small) {
  if (!is.na(v) && abs(v) / 1000 < 0.1) list(scale = 1, unit = small, short = "k")
  else list(scale = 1000, unit = big, short = "M")
}


# ---- A. Land -------------------------------------------------------------------

# a1_2: agricultural land (663) and its categories, in the latest year of 663.
# Share and area of each category are read from their own series, not computed.
o3_a1_2 <- function(ctx) {
  total_s <- filter(get_series(ctx$data$country, "663"), !is.na(value))
  if (nrow(total_s) == 0) return(block_no_data())
  year <- max(total_s$year)
  total <- value_in(total_s, year)

  rows <- pmap(O3_LAND, function(key, label, share_uid, area_uid, color) {
    out <- list(key = key, label = label, color = color, status = "no_uid",
                share_pct = NA_real_, area = NA_real_, change_pct = NA_real_)
    if (is.na(share_uid)) return(out)
    area_s <- get_series(ctx$data$country, area_uid)
    out$share_pct <- value_in(get_series(ctx$data$country, share_uid), year)
    out$area <- value_in(area_s, year)
    base <- value_in(area_s, BASELINE_YEAR)
    if (!is.na(out$area) && !is.na(base) && base != 0 && BASELINE_YEAR < year) {
      out$change_pct <- (out$area - base) / abs(base) * 100
    }
    out$status <- if (is.na(out$share_pct)) "no_data" else "ok"
    out
  }) |>
    bind_rows() |>
    mutate(order = case_when(status == "ok" ~ 0, status == "no_data" ~ 1, TRUE ~ 2)) |>
    arrange(order, desc(share_pct)) |>
    select(-order)

  missing <- c(
    if (any(rows$status == "no_uid")) paste("no afs_uid for", paste(rows$label[rows$status == "no_uid"], collapse = " and ")),
    rows$label[rows$status == "no_data"]
  )
  st <- block_status("ok", missing)
  obs <- last_row(total_s)
  sc <- o3_scale(total, "million hectares", "thousand hectares")

  new_block(
    st$status, st$note,
    values = list(total = total, categories = rows, scale = sc$scale),
    display = list(
      value = fmt_num(total / sc$scale, 1), unit = sc$unit, year = as.character(year),
      area_unit = if (sc$scale == 1) "kha" else "Mha",
      since = as.character(BASELINE_YEAR),
      rows = rows |> transmute(
        key, label, color, status,
        share = if_else(is.na(share_pct), NA_character_, paste0(fmt_num(share_pct, 0), "%")),
        area = fmt_num(area / sc$scale, if (sc$scale == 1) 1 else 2),
        change = fmt_change0(change_pct), trend = trend_class(change_pct)
      )
    ),
    latest_year = year, baseline_year = BASELINE_YEAR,
    unit = obs$unit, source = obs$source, flag = obs$flag
  )
}

# a3: agricultural land area from 2015 (change in grey, rule R3)
o3_a3 <- function(ctx) {
  s <- get_series(ctx$data$country, "663")
  sc <- o3_scale(last(s$value[!is.na(s$value)]) %||% NA_real_, "million hectares", "thousand hectares")
  b <- trend_block(s, scale = sc$scale, digits = 1, unit_label = sc$unit)
  b$values$scale <- sc$scale
  b
}


# ---- B. Forests and biodiversity -----------------------------------------------

#' Ring (rule R1): latest value with one decimal and its 2030 target
ring_block <- function(ctx, uid) {
  b <- simple_block(ctx, uid, unit_label = "%", digits = 1)
  add_target(b, uid, b$values$latest_value %||% NA_real_, b$values$latest_text %||% NA_character_)
}

# b1: forest area, no target; the first value available since 2015 below
o3_b1 <- function(ctx) {
  b <- simple_block(ctx, "665", unit_label = "%", digits = 1)
  if (!b$status %in% c("ok", "partial")) return(b)
  s <- filter(get_series(ctx$data$country, "665"), !is.na(value), year >= BASELINE_YEAR)
  first <- slice_head(s, n = 1)
  if (nrow(first) == 1 && first$year < b$years$latest) {
    b$values$first_value <- first$value
    b$display$first <- paste0(fmt_num(first$value, 1), "%")
    b$display$first_year <- as.character(first$year)
    b$years$baseline <- first$year
  }
  b
}

o3_b2 <- function(ctx) ring_block(ctx, "680")
o3_b3 <- function(ctx) ring_block(ctx, "679")
# b4: latest value only, no trend (the series has breaks)
o3_b4 <- function(ctx) ring_block(ctx, "683")


# ---- C. Soil and water ----------------------------------------------------------

# c1: cropland nutrient use efficiency. Regional marker (rule R10) only when
# the reference region has a published value in the same year.
o3_c1 <- function(ctx) {
  rows <- imap(O3_NUTRIENTS, function(uid, name) {
    m <- metric(ctx, uid)
    if (!m$status %in% c("ok")) return(NULL)
    tibble(key = uid, label = name, value = m$latest_value, year = m$latest_year,
           unit = m$unit, source = m$source, flag = m$flag)
  }) |> compact() |> bind_rows()
  if (nrow(rows) == 0) return(block_no_data())
  # One region for the three nutrients: sub-region, else region
  region <- compare_region(ctx, rows$key, rows$year)
  rows$region_value <- map2_dbl(rows$key, rows$year, \(u, y) region_value(ctx, u, y, region))

  missing <- c(setdiff(names(O3_NUTRIENTS), rows$label),
               if (all(is.na(rows$region_value))) "regional value")
  st <- block_status("ok", missing)
  year <- max(rows$year)
  has_region <- any(!is.na(rows$region_value))

  new_block(
    st$status, st$note,
    values = list(nutrients = select(rows, key, label, value, year, region_value)),
    display = list(
      year = as.character(year),
      region_name = if (has_region) region$name else NA_character_,
      rows = rows |> transmute(
        label, width = pmin(100, pmax(0, value)), value = paste0(fmt_num(value, 0), "%"),
        year = as.character(year),
        region = if_else(is.na(region_value), NA_character_, paste0(fmt_num(region_value, 0), "%")),
        region_pos = pmin(100, pmax(0, region_value))
      )
    ),
    latest_year = year, unit = rows$unit[1], source = rows$source[1], flag = rows$flag[1]
  )
}

#' Water stress (c2, c3): latest value and the position line with the
#' reference region and the World (rule R2); no threshold, no change
water_stress_block <- function(ctx, uid) {
  b <- simple_block(ctx, uid, unit_label = "%", digits = 1)
  if (!b$status %in% c("ok", "partial")) return(b)
  line <- position_line(ctx, uid, b$years$latest, b$values$latest_value, digits = 1, suffix = "%")
  b$values$line <- line
  gone <- setdiff(c("region", "world"), line$key %||% character())
  if (length(gone) > 0) {
    st <- block_status("ok", paste(gone, "value"))
    b$status <- st$status
    b$note <- st$note
  }
  b
}
o3_c2 <- function(ctx) water_stress_block(ctx, "675")
o3_c3 <- function(ctx) water_stress_block(ctx, "676")


# ---- D. Greenhouse gas emissions --------------------------------------------------

# d1: agrifood systems emissions, kt -> million tonnes (rule R9), change since
# 2015 coloured by the report (rule R4)
o3_d1 <- function(ctx) {
  s <- get_series(ctx$data$country, O3_EMISSIONS_TOTAL)
  sc <- o3_scale(last(s$value[!is.na(s$value)]) %||% NA_real_, "million tonnes CO2eq", "thousand tonnes CO2eq")
  trend_block(s, scale = sc$scale, digits = 1, unit_label = sc$unit)
}

# d2: stacked area of the three components from 2015, and their share of the
# total (690) in the latest year. No chart when a component is missing.
o3_d2 <- function(ctx) {
  comp <- pmap(O3_COMPONENTS, function(key, label, uid, color) {
    get_series(ctx$data$country, uid) |>
      filter(!is.na(value), year >= BASELINE_YEAR) |>
      transmute(year, key = key, value)
  }) |> bind_rows()
  gone <- setdiff(O3_COMPONENTS$key, comp$key)
  if (length(gone) == length(O3_COMPONENTS$key)) return(block_no_data())
  if (length(gone) > 0) {
    return(block_no_data(paste("Missing component:", paste(O3_COMPONENTS$label[O3_COMPONENTS$key %in% gone], collapse = ", "))))
  }

  wide <- comp |>
    pivot_wider(names_from = key, values_from = value) |>
    filter(if_all(all_of(O3_COMPONENTS$key), \(x) !is.na(x))) |>
    arrange(year)
  if (nrow(wide) == 0) return(block_no_data("No year with all three components"))
  year <- max(wide$year)

  total_s <- get_series(ctx$data$country, O3_EMISSIONS_TOTAL)
  total <- value_in(total_s, year)
  latest <- unlist(wide[wide$year == year, O3_COMPONENTS$key])
  share <- if (is.na(total) || total <= 0) rep(NA_real_, length(latest)) else latest / total * 100

  sc <- o3_scale(if (is.na(total)) sum(latest) else total, "Mt", "kt")
  rows <- O3_COMPONENTS |>
    mutate(value = latest[key], share_pct = share,
           share = paste0(fmt_num(share_pct, 0), "%"), mt = paste(fmt_num(value / sc$scale, 1), sc$unit))
  st <- block_status("ok", if (is.na(total)) "total emissions in the latest year" else character())
  obs <- last_row(get_series(ctx$data$country, "691"))

  new_block(
    st$status, st$note,
    values = list(time_series = wide, components = select(rows, key, label, color, value, share_pct)),
    display = list(
      from = as.character(min(wide$year)), year = as.character(year),
      # legend: largest story first (pre- and post-production, land-use change, farm gate)
      rows = rows[match(c("prepost", "luc", "farm"), rows$key), c("key", "label", "color", "share", "mt")]
    ),
    latest_year = year, baseline_year = min(wide$year),
    unit = obs$unit, source = obs$source, flag = obs$flag
  )
}

#' One decimal from 1, two decimals below 1 (D3)
fmt_intensity <- function(x) ifelse(abs(x) >= 1, fmt_num(x, 1), fmt_num(x, 2))

# d3: the three most emission-intensive products (rule R5)
o3_d3 <- function(ctx) {
  rows <- imap(O3_INTENSITY, function(uid, name) {
    s <- filter(get_series(ctx$data$country, uid), !is.na(value), year >= BASELINE_YEAR)
    if (nrow(s) == 0) return(NULL)
    m <- change_since_base(s)
    tibble(uid = uid, label = name, latest_value = m$latest_value, latest_year = m$latest_year,
           first_value = s$value[1], first_year = s$year[1], change_pct = m$change_pct,
           series = list(select(s, year, value)), unit = last(s$unit), source = last(s$source))
  }) |> compact() |> bind_rows()
  if (nrow(rows) == 0) return(block_no_data())

  rows <- rows |> arrange(desc(latest_value)) |> slice_head(n = O3_INTENSITY_N)
  missing <- c(
    if (nrow(rows) < O3_INTENSITY_N) sprintf("only %d products with data", nrow(rows)),
    if (any(is.na(rows$change_pct))) paste("value of", BASELINE_YEAR, "for", paste(rows$label[is.na(rows$change_pct)], collapse = ", "))
  )
  st <- block_status("ok", missing)

  new_block(
    st$status, st$note,
    values = list(products = rows |> select(uid, label, latest_value, latest_year, first_value,
                                            first_year, change_pct, series)),
    display = list(
      from = as.character(min(rows$first_year)), year = as.character(max(rows$latest_year)),
      rows = rows |> transmute(label, value = fmt_intensity(latest_value), first = fmt_intensity(first_value),
                               trend = trend_class(change_pct), year = as.character(latest_year))
    ),
    latest_year = max(rows$latest_year), baseline_year = min(rows$first_year),
    unit = rows$unit[1], source = rows$source[1]
  )
}


# ---- Blocks ---------------------------------------------------------------------

outcome3_blocks <- list(
  a1_2 = o3_a1_2, a3 = o3_a3,
  b1 = o3_b1, b2 = o3_b2, b3 = o3_b3, b4 = o3_b4,
  c1 = o3_c1, c2 = o3_c2, c3 = o3_c3,
  d1 = o3_d1, d2 = o3_d2, d3 = o3_d3
)

# Sub-indicators (afs_uid) of each block, see outcome1_uids
outcome3_uids <- list(
  a1_2 = c(`agricultural land` = "663", pastures = "51", `pastures share` = "52"),
  a3   = c(`agricultural land` = "663"),
  b1   = c(forest = "665"),
  b2   = c(`terrestrial key biodiversity areas` = "680"),
  b3   = c(`freshwater key biodiversity areas` = "679"),
  b4   = c(`fish stocks` = "683"),
  c1   = setNames(unname(O3_NUTRIENTS), c("nutrient use efficiency", rep("", length(O3_NUTRIENTS) - 1))),
  c2   = c(`water stress` = "675"),
  c3   = c(`water stress, agriculture` = "676"),
  d1   = c(`agrifood systems emissions` = "690"),
  d2   = setNames(c(O3_COMPONENTS$uid, "690"), c("emissions by component", rep("", nrow(O3_COMPONENTS)))),
  d3   = setNames(unname(O3_INTENSITY), c("emissions intensity", rep("", length(O3_INTENSITY) - 1)))
)
