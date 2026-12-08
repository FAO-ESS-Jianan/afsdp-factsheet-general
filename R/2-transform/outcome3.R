# =============================================================================
# Outcome 3: Protected environment and natural resources
# =============================================================================

# SDG 6.4.2 low water stress threshold (percent)
WATER_STRESS_THRESHOLD <- 25


# p1_2_3: Agricultural land and its composition (cropland, meadows and pastures),
# and forest as a share of land area.
# No total land area in the platform, so no land use donut in Mha.
o3_p1_2_3 <- function(ctx) {
  uids <- c(agricultural_land = "663", cropland = "664", pastures = "51")
  s <- map(uids, \(u) get_series(ctx$data$country, u))
  if (nrow(s$agricultural_land) == 0) return(block_no_data())

  # Same baseline and latest year for all parts that the country has
  have <- keep(s, \(x) nrow(x) > 0)
  years <- reduce(map(have, "year"), intersect)
  if (length(years) == 0) return(block_no_data("No year with all land series"))
  latest <- max(years)
  baseline <- min(years)

  at <- function(x, y) if (y %in% x$year) x$value[x$year == y] else NA_real_
  parts <- map(s, function(x) {
    now <- at(x, latest)
    before <- at(x, baseline)
    list(
      value = now,
      change_pct = if (baseline < latest && !is.na(before) && before != 0) (now - before) / before * 100 else NA_real_
    )
  })
  total <- parts$agricultural_land$value
  parts <- map(parts, \(p) c(p, share_pct = if (!is.na(total) && total > 0) p$value / total * 100 else NA_real_))

  # Forest: only a share of land area, with its own years (2015, 2020, 2025).
  # The relative change of the share is the change of the forest area, as long
  # as the land area stays the same.
  forest <- metric(ctx, "665")

  missing <- c(
    setdiff(names(uids), names(have)),
    if (baseline == latest) "change over time",
    if (forest$status == "no_data") "forest share"
  )
  st <- block_status("ok", missing)

  new_block(
    st$status, st$note,
    values = c(parts, list(forest = list(
      share_of_land_pct = forest$latest_value, change_pct = forest$change_pct,
      latest_year = forest$latest_year, baseline_year = forest$baseline_year))),
    display = c(
      list(year = as.character(latest), since = as.character(baseline)),
      map(parts, \(p) list(
        value = fmt_num(p$value / 1000, 2), unit = "Mha",
        share = fmt_num(p$share_pct, 0), change = fmt_change(p$change_pct),
        direction = direction(p$change_pct))),
      list(forest = list(
        share_of_land = fmt_num(forest$latest_value, 1), unit = "% of land area",
        change = fmt_change(forest$change_pct), direction = direction(forest$change_pct),
        year = as.character(forest$latest_year), since = as.character(forest$baseline_year)))
    ),
    latest_year = latest, baseline_year = baseline,
    unit = "1000 ha", source = s$agricultural_land$source[1]
  )
}

# p4: Water stress, all sectors (SDG 6.4.2)
o3_p4 <- function(ctx) {
  b <- simple_block(ctx, "675", unit_label = "%", digits = 1, compare = TRUE)
  if (b$status %in% c("no_data", "threshold")) return(b)

  below <- b$values$latest_value < WATER_STRESS_THRESHOLD
  b$values$threshold <- WATER_STRESS_THRESHOLD
  b$values$below_threshold <- below
  b$display$position <- if (below) "Below" else "Above"
  b
}

# p5: Agricultural share of total water withdrawal
o3_p5 <- function(ctx) {
  simple_block(ctx, "112", unit_label = "%", digits = 1, compare = TRUE)
}

# p6_7: Agrifood system emissions: total and by stage
o3_p6_7 <- function(ctx) {
  total <- metric(ctx, "690")
  if (total$status == "no_data") return(block_no_data())

  stages <- c("Farm gate" = "691", "Land-use change" = "692", "Pre- and post-production" = "693")
  ts <- imap(stages, \(u, name) get_series(ctx$data$country, u) |>
               transmute(year, item = name, value)) |>
    list_rbind()

  gone <- setdiff(names(stages), ts$item[ts$year == total$latest_year])
  s <- block_status("ok", gone)

  new_block(
    s$status, s$note,
    values = list(latest_value = total$latest_value, change_pct = total$change_pct,
                  total_series = total$series, time_series = ts),
    # data are in kt; kt / 1000 = million tonnes
    display = list(value = fmt_num(total$latest_value / 1000, 1),
                   unit = "million tonnes CO2eq", year = as.character(total$latest_year),
                   change = fmt_change(total$change_pct), since = as.character(total$baseline_year)),
    latest_year = total$latest_year, baseline_year = total$baseline_year,
    unit = total$unit, source = total$source, flag = total$flag
  )
}

# p8: Two largest on-farm emission sources
o3_p8 <- function(ctx) {
  sources <- c("Crops" = "695", "Livestock" = "696", "Agricultural land" = "694")
  m <- map(sources, \(u) metric(ctx, u))
  have <- keep(m, \(x) x$status == "ok")
  if (length(have) == 0) return(block_no_data())

  latest <- max(map_int(have, "latest_year"))
  current <- keep(have, \(x) x$latest_year == latest)

  values <- imap(current, \(x, name) tibble(
    item = name, latest_value = x$latest_value, change_pct = x$change_pct,
    baseline_year = x$baseline_year)) |>
    list_rbind() |>
    arrange(desc(latest_value)) |>
    slice_head(n = 2)

  s <- block_status("ok", setdiff(names(sources), names(current)))
  new_block(
    s$status, s$note,
    values = list(sources = values),
    display = list(
      sources = values |>
        transmute(item, value = fmt_num(latest_value, 0), unit = "thousand tonnes CO2eq",
                  change = fmt_change(change_pct), direction = map_chr(change_pct, direction),
                  since = as.character(baseline_year)),
      year = as.character(latest)),
    latest_year = latest, unit = "kt", source = current[[1]]$source
  )
}

outcome3_blocks <- list(
  p1_2_3 = o3_p1_2_3, p4 = o3_p4, p5 = o3_p5, p6_7 = o3_p6_7, p8 = o3_p8
)

# Sub-indicators (afs_uid) of each block, see outcome1_uids
outcome3_uids <- list(
  p1_2_3 = c(`agricultural land` = "663", cropland = "664", pastures = "51", forest = "665"),
  p4     = "675",
  p5     = "112",
  p6_7   = c("690", "691", "692", "693"),
  p8     = c("694", "695", "696")
)
