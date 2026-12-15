# =============================================================================
# Outcome 1: Pre- and post-production
# =============================================================================
#
# Design and rules: input/template/2_Outcome1_target_design_and_spec.pdf
#   A  a1, a2, a3        output, productivity and value addition (KPI cards)
#   B  b_crops, b_livestock   production mix: share of value, yield against
#                        the region, yield change
#   C  c_fish, c_forest  other primary sectors
#   D  d_fert, d_pest, d_water_share, d_water_eff   inputs and water
#
# Rules used here (helpers in R/2-transform/utils.R)
#   R1  groups sorted by share, only those with at least MIN_SHARE % are
#       shown; the rest goes to the "Other" row
#   R2  yield strip from the lowest to the highest country value of the
#       region, markers at least MIN_GAP % apart
#   R3  trend_class(): up above +2 %, down below -2 %, else stable
#   R4  change_since_base(): point to point from 2015 to the latest year


# ---- Settings ----------------------------------------------------------------

MIN_SHARE <- 1   # R1, percent of the sector total
MIN_GAP   <- 4   # R2, percent of the strip

# Product groups: value series (1000 Int$) and the yield series paired with it
# (spec, open point 3: chicken value with poultry yield, sheep value with
# sheep and goat yield). Milk has no value series: it is part of "Other".
O1_CROPS <- tribble(
  ~group,             ~value_uid, ~yield_uid,
  "Cereals",          "N0051",    "15",
  "Fruit",            "N0052",    "16",
  "Roots and tubers", "N0053",    "20",
  "Sugar crops",      "N0054",    "21",
  "Vegetables",       "N0055",    "25"
)
O1_LIVESTOCK <- tribble(
  ~group,         ~value_uid, ~yield_uid,
  "Pig meat",     "N0067",    "34",
  "Cattle meat",  "N0068",    "35",
  "Sheep meat",   "N0069",    "36",
  "Eggs",         "N0070",    "37",
  "Chicken meat", "N0071",    "38"
)

# Yield as stored -> yield as shown, and the unit expected in the data (a
# note is added to the block when the unit of the data does not match)
YIELD_SCALE <- tribble(
  ~yield_uid, ~scale, ~unit_pattern,
  "15", 1 / 1000, "^kg/ha",  # crops: kg/ha -> tonnes per hectare
  "16", 1 / 1000, "^kg/ha",
  "20", 1 / 1000, "^kg/ha",
  "21", 1 / 1000, "^kg/ha",
  "25", 1 / 1000, "^kg/ha",
  "34", 1,        "^kg",     # livestock: kg per animal
  "35", 1,        "^kg",
  "36", 1,        "^kg",
  "37", 1 / 1000, "^g( |/|$)",   # eggs: g -> kg per hen
  "38", 1 / 1000, "^g( |/|$)"    # poultry: g -> kg per animal
)


# ---- Helpers -------------------------------------------------------------------

#' Value of a series in one year (NA if missing)
value_in <- function(s, y) {
  v <- s$value[s$year == y & !is.na(s$value)]
  if (length(v) == 0) NA_real_ else v[1]
}

#' Last non-missing row of a series (unit, source, flag of the block)
last_row <- function(s) slice_tail(filter(s, !is.na(value)), n = 1)

#' KPI block: latest value, trend from 2015 and change (A1, A2, A3, D2)
#' @param s      series (year, value, unit, source, flag)
#' @param scale  stored value / scale = shown value
trend_block <- function(s, scale = 1, digits = 1, unit_label = NA_character_,
                        remark = NA_character_) {
  s <- filter(s, !is.na(value))
  if (nrow(s) == 0) return(block_no_data())
  m <- change_since_base(s)
  obs <- last_row(s)
  st <- block_status("ok", if (is.na(m$change_pct)) sprintf("value of %d", BASELINE_YEAR) else character(), remark)
  new_block(
    st$status, st$note,
    values = list(latest_value = m$latest_value, baseline_value = m$baseline_value,
                  change_pct = m$change_pct, trend = trend_class(m$change_pct),
                  time_series = m$series),
    display = list(value = fmt_num(m$latest_value / scale, digits), unit = unit_label,
                   year = as.character(m$latest_year),
                   baseline = fmt_num(m$baseline_value / scale, digits),
                   change = fmt_change0(m$change_pct), trend = trend_class(m$change_pct),
                   since = if (is.na(m$baseline_year)) NA_character_ else as.character(m$baseline_year)),
    latest_year = m$latest_year, baseline_year = m$baseline_year,
    unit = obs$unit, source = obs$source, flag = obs$flag
  )
}


# ---- A. Output, productivity and value addition ---------------------------------

# a1: gross production value = crops (7) + livestock (972), 1000 Int$ -> billion
o1_a1 <- function(ctx) {
  crops     <- filter(get_series(ctx$data$country, "7"),   !is.na(value))
  livestock <- filter(get_series(ctx$data$country, "972"), !is.na(value))
  if (nrow(crops) == 0 && nrow(livestock) == 0) return(block_no_data())

  # Only years with both parts, so that the total is never understated
  total <- inner_join(crops, select(livestock, year, value_lv = value), by = "year") |>
    mutate(value = value + value_lv) |>
    select(all_of(names(empty_series)))
  if (nrow(total) == 0) return(block_no_data("Only crops or only livestock is available"))

  trend_block(total, scale = 1e6, digits = 1, unit_label = "billion Int$",
              remark = "Sum of crops (7) and livestock (972) gross production value")
}

# a2: agriculture value added per worker, constant 2015 US$
o1_a2 <- function(ctx) {
  trend_block(get_series(ctx$data$country, "6"), scale = 1, digits = 0, unit_label = "US$")
}

# a3: value added of food, beverages and tobacco manufacturing, million -> billion USD
o1_a3 <- function(ctx) {
  trend_block(get_series(ctx$data$country, "125"), scale = 1000, digits = 1, unit_label = "billion USD")
}


# ---- B. Production mix ---------------------------------------------------------

#' Region of the yield comparison: the intermediate region (e.g. South America)
#' when it has yield data, otherwise the sub-region
yield_region <- function(ctx, yield_uids) {
  has_yields <- function(level) {
    d <- ctx$data[[level]]
    !is.null(d) && any(yield_uids %in% names(d))
  }
  levels <- c("intermediate_region", "sub_region")
  levels <- levels[vapply(levels, function(l) !is.na(ctx$areas[[l]]$code %||% NA), logical(1))]
  if (length(levels) == 0) return(NULL)
  chosen <- Find(has_yields, levels) %||% levels[1]
  c(list(level = chosen), ctx$areas[[chosen]])
}

#' Rule R2: marker positions (0-100) on a strip from lo to hi; markers less
#' than MIN_GAP apart are moved apart symmetrically
strip_positions <- function(country, region, lo, hi) {
  pos <- function(v) if (is.na(v)) NA_real_ else if (hi > lo) (v - lo) / (hi - lo) * 100 else 50
  pc <- pos(country)
  pr <- pos(region)
  if (!is.na(pc) && !is.na(pr) && abs(pc - pr) < MIN_GAP) {
    mid  <- (pc + pr) / 2
    sign <- if (country >= region) 1 else -1
    pc <- mid + sign * MIN_GAP / 2
    pr <- mid - sign * MIN_GAP / 2
    # keep both on the strip
    shift <- max(0, -min(pc, pr)) - max(0, max(pc, pr) - 100)
    pc <- pc + shift
    pr <- pr + shift
  }
  c(country = pc, region = pr)
}

#' One sector panel (crops or livestock)
sector_block <- function(ctx, total_uid, groups, other_label) {
  total_s <- filter(get_series(ctx$data$country, total_uid), !is.na(value))
  if (nrow(total_s) == 0) return(block_no_data())
  total <- change_since_base(total_s)
  year  <- total$latest_year
  obs   <- last_row(total_s)

  region  <- yield_region(ctx, groups$yield_uid)
  peers   <- if (is.null(region)) list() else ctx$peers[[region$level]]
  reg_dat <- if (is.null(region)) NULL else ctx$data[[region$level]]

  notes <- character()
  rows <- pmap(groups, function(group, value_uid, yield_uid) {
    value <- value_in(get_series(ctx$data$country, value_uid), year)
    ys    <- filter(get_series(ctx$data$country, yield_uid), !is.na(value))
    sc    <- YIELD_SCALE[YIELD_SCALE$yield_uid == yield_uid, ]

    unit_in <- if (nrow(ys) > 0) trimws(tolower(dplyr::last(ys$unit))) else NA_character_
    if (!is.na(unit_in) && !str_detect(unit_in, sc$unit_pattern)) {
      notes <<- c(notes, sprintf("Check the unit of yield %s: %s", yield_uid, unit_in))
    }

    ym <- change_since_base(ys)
    y_year  <- ym$latest_year
    country <- ym$latest_value * sc$scale
    reg_val <- if (is.na(y_year)) NA_real_ else value_in(get_series(reg_dat, yield_uid), y_year) * sc$scale

    # R2: lowest and highest country values of the region, same year
    rng <- c(NA_real_, NA_real_)
    peer_vals <- numeric()
    p <- c(country = NA_real_, region = NA_real_)
    if (!is.na(country)) {
      peer_vals <- vapply(peers, function(pd) value_in(get_series(pd, yield_uid), y_year), numeric(1)) * sc$scale
      rng <- range(c(peer_vals, country, reg_val), na.rm = TRUE)
      p <- strip_positions(country, reg_val, rng[1], rng[2])
    }

    tibble(
      group = group, value_uid = value_uid, yield_uid = yield_uid,
      value = value, share_pct = value / total$latest_value * 100,
      yield = country, yield_year = y_year, region_yield = reg_val,
      strip_min = rng[1], strip_max = rng[2],
      n_peers = sum(!is.na(peer_vals)),
      pos_country = p[["country"]], pos_region = p[["region"]],
      yield_change_pct = ym$change_pct
    )
  }) |> list_rbind()

  # R1: groups with a value and at least MIN_SHARE %, largest first
  shown <- rows |>
    filter(!is.na(value), share_pct >= MIN_SHARE) |>
    arrange(desc(share_pct)) |>
    mutate(trend = trend_class(yield_change_pct), is_other = FALSE)

  other_value <- total$latest_value - sum(shown$value)
  other_share <- other_value / total$latest_value * 100
  if (isTRUE(other_share >= MIN_SHARE)) {
    shown <- bind_rows(shown, tibble(group = other_label, value = other_value,
                                     share_pct = other_share, is_other = TRUE))
  }

  display_rows <- shown |>
    transmute(
      item = group, other = is_other,
      share = paste0(fmt_num(share_pct, 0), "%"),
      yield = fmt_yield(yield), region_yield = fmt_yield(region_yield),
      pos_country = round(pos_country, 1), pos_region = round(pos_region, 1),
      change = fmt_change0(yield_change_pct), trend = trend_class(yield_change_pct)
    )

  missing <- c(
    if (is.na(total$change_pct)) "change of the total",
    if (is.null(region)) "region" else if (all(is.na(shown$region_yield[!shown$is_other]))) "regional yields",
    if (any(is.na(shown$yield[!shown$is_other]))) "some yields"
  )
  remark <- if (length(notes)) paste(unique(notes), collapse = ". ") else NA_character_
  st <- block_status("ok", missing, remark)

  new_block(
    st$status, st$note,
    values = list(
      total = list(latest_value = total$latest_value, change_pct = total$change_pct,
                   trend = trend_class(total$change_pct), time_series = total$series),
      groups = shown, region = region
    ),
    display = list(
      value = fmt_num(total$latest_value / 1e6, 2), unit = "billion Int$",
      year = as.character(year), change = fmt_change0(total$change_pct),
      trend = trend_class(total$change_pct),
      since = if (is.na(total$baseline_year)) NA_character_ else as.character(total$baseline_year),
      region_name = region$name %||% NA_character_,
      rows = display_rows
    ),
    latest_year = year, baseline_year = total$baseline_year,
    unit = obs$unit, source = obs$source, flag = obs$flag
  )
}

o1_b_crops     <- function(ctx) sector_block(ctx, "7",   O1_CROPS,     "Other crops")
o1_b_livestock <- function(ctx) sector_block(ctx, "972", O1_LIVESTOCK, "Other (incl. milk)")


# ---- C. Other primary sectors --------------------------------------------------

#' Rows with latest quantity and change since 2015 (fisheries, forestry)
#' @param items tibble: key, label, uid, scale, digits, unit_label
rows_block <- function(ctx, items) {
  rows <- pmap(items, function(key, label, uid, scale, digits, unit_label) {
    s <- filter(get_series(ctx$data$country, uid), !is.na(value))
    m <- change_since_base(s)
    obs <- if (nrow(s) > 0) last_row(s) else NULL
    tibble(key = key, label = label, uid = uid,
           value = m$latest_value, year = m$latest_year, change_pct = m$change_pct,
           display_value = fmt_num(m$latest_value / scale, digits), unit_label = unit_label,
           source = obs$source %||% NA_character_, unit = obs$unit %||% NA_character_)
  }) |> list_rbind()

  have <- !is.na(rows$value)
  if (!any(have)) return(block_no_data())
  st <- block_status("ok", missing = c(rows$label[!have],
                                       if (any(have & is.na(rows$change_pct))) "change since 2015"))
  new_block(
    st$status, st$note,
    values = list(rows = select(rows, key, label, uid, value, year, change_pct)),
    display = list(rows = transmute(rows, key, label, value = display_value, unit = unit_label,
                                    year = as.character(year),
                                    change = fmt_change0(change_pct), trend = trend_class(change_pct))),
    latest_year = max(rows$year, na.rm = TRUE),
    baseline_year = if (any(!is.na(rows$change_pct))) BASELINE_YEAR else NA_integer_,
    unit = first(na.omit(rows$unit)), source = first(na.omit(rows$source))
  )
}

o1_c_fish <- function(ctx) {
  rows_block(ctx, tribble(
    ~key,          ~label,        ~uid,    ~scale, ~digits, ~unit_label,
    "capture",     "Capture",     "N0073", 1e6,    2,       "million tonnes",
    "aquaculture", "Aquaculture", "N0074", 1e6,    2,       "million tonnes"
  ))
}

o1_c_forest <- function(ctx) {
  rows_block(ctx, tribble(
    ~key,             ~label,           ~uid,    ~scale, ~digits, ~unit_label,
    "roundwood",      "Roundwood",      "N0075", 1e6,    1,       "million m&sup3;",
    "planted_forest", "Planted forest", "N0078", 1000,   2,       "million ha"
  ))
}


# ---- D. Inputs and water ---------------------------------------------------------

#' Whole numbers from 10, one decimal below 10
fmt_input <- function(x) ifelse(abs(x) < 10, fmt_num(x, 1), fmt_num(x, 0))

# d_fert: fertilizer use per nutrient, kg per hectare of cropland
o1_d_fert <- function(ctx) {
  nutrients <- tribble(
    ~key, ~label,                        ~uid,
    "N",  "N",                           "84",
    "P",  "P<sub>2</sub>O<sub>5</sub>",  "85",
    "K",  "K<sub>2</sub>O",              "86"
  )
  parts <- pmap(nutrients, function(key, label, uid) {
    s <- filter(get_series(ctx$data$country, uid), !is.na(value), year >= BASELINE_YEAR)
    if (nrow(s) == 0) return(NULL)
    list(key = key, label = label, series = select(s, year, value),
         first_year = first(s$year), first_value = first(s$value),
         latest_year = last(s$year), latest_value = last(s$value),
         unit = last(s$unit), source = last(s$source))
  })
  names(parts) <- nutrients$key
  gone <- nutrients$label[vapply(parts, is.null, logical(1))]
  parts <- compact(parts)
  if (length(parts) == 0) return(block_no_data())

  st <- block_status("ok", missing = gsub("<[^>]+>", "", gone))
  new_block(
    st$status, st$note,
    values = list(nutrients = map(parts, \(p) p[c("key", "label", "series", "first_year",
                                                  "first_value", "latest_year", "latest_value")])),
    display = list(
      nutrients = map(parts, \(p) list(label = p$label, first = fmt_input(p$first_value),
                                       latest = fmt_input(p$latest_value))),
      year = as.character(max(map_int(parts, "latest_year"))),
      since = as.character(min(map_int(parts, "first_year")))
    ),
    latest_year = max(map_int(parts, "latest_year")),
    baseline_year = min(map_int(parts, "first_year")),
    unit = parts[[1]]$unit, source = parts[[1]]$source
  )
}

# d_pest: pesticide use, kg per hectare of cropland
o1_d_pest <- function(ctx) {
  trend_block(get_series(ctx$data$country, "79"), scale = 1, digits = 1, unit_label = "kg/ha")
}

# d_water_share: agricultural share of total water withdrawal (%)
o1_d_water_share <- function(ctx) simple_block(ctx, "112", unit_label = "%", digits = 1)

# d_water_eff: water use efficiency in agriculture (USD per m3)
o1_d_water_eff <- function(ctx) simple_block(ctx, "115", unit_label = "USD", digits = 2)


# ---- Blocks and their sub-indicators ---------------------------------------------

outcome1_blocks <- list(
  a1 = o1_a1, a2 = o1_a2, a3 = o1_a3,
  b_crops = o1_b_crops, b_livestock = o1_b_livestock,
  c_fish = o1_c_fish, c_forest = o1_c_forest,
  d_fert = o1_d_fert, d_pest = o1_d_pest,
  d_water_share = o1_d_water_share, d_water_eff = o1_d_water_eff
)

# Sub-indicators (afs_uid) of each block, used for the links to the AFS Data
# Platform (see R/2-transform/links.R). Names are short labels, shown when a
# source line or the annex lists several indicators of the same source.
#' Value and yield sub-indicators of a sector, labelled "value" and "yield"
#' (the first uid of each indicator carries the label)
sector_uids <- function(total_uid, groups) {
  u <- c(total_uid, groups$value_uid, groups$yield_uid)
  names(u) <- c("value", rep("", nrow(groups)), "yield", rep("", nrow(groups) - 1))
  u
}

outcome1_uids <- list(
  a1          = c(crops = "7", livestock = "972"),
  a2          = "6",
  a3          = "125",
  b_crops     = sector_uids("7",   O1_CROPS),
  b_livestock = sector_uids("972", O1_LIVESTOCK),
  c_fish      = c(capture = "N0073", aquaculture = "N0074"),
  c_forest    = c(roundwood = "N0075", "planted forest" = "N0078"),
  d_fert      = c("84", "85", "86"),
  d_pest      = "79",
  d_water_share = "112",
  d_water_eff = "115"
)
