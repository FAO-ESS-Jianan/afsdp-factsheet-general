# =============================================================================
# Cross-cutting areas (only the items used in the report template)
#   s*: socio-economic profile tiles      p*: resilience, means of implementation
# =============================================================================

# s2: GDP growth
oc_s2 <- function(ctx) simple_block(ctx, "N0015", unit_label = "%")

# s4: GDP per capita, PPP
oc_s4 <- function(ctx) simple_block(ctx, "N0012", unit_label = "USD PPP", digits = 0)

# s9: Food exports and imports, % of merchandise trade
oc_s9 <- function(ctx) {
  m <- list(exports = metric(ctx, "N0049"), imports = metric(ctx, "N0050"))
  s <- parts_status(map(m, "status"))
  if (s$status == "no_data") return(block_no_data())

  new_block(
    s$status, s$note,
    values = map(m, \(x) list(status = x$status, latest_value = x$latest_value,
                              latest_year = x$latest_year)),
    display = map(m, \(x) list(value = fmt_latest(x, 1), unit = "% of total",
                               year = as.character(x$latest_year))),
    latest_year = max(map_int(m, "latest_year"), na.rm = TRUE),
    unit = "%", source = "wb_wdi"
  )
}

# s10: Value added of agriculture, forestry and fishing
oc_s10 <- function(ctx) simple_block(ctx, "N0020", unit_label = "USD million", digits = 0)

# s15: Population
oc_s15 <- function(ctx) {
  simple_block(ctx, "N0003", unit_label = "million", digits = 1, scale = 1e6)
}

# s16: Rural population, % of total
oc_s16 <- function(ctx) simple_block(ctx, "N0009", unit_label = "% of total")

# s17: Young population (15-24)
oc_s17 <- function(ctx) {
  block_not_available("No 5-year age groups in the platform (only 0-14 and 15-64)")
}

# Monthly food price inflation: nothing at all, or no complete year
no_inflation_block <- function(ctx) {
  if (is.null(ctx$data$country[["N0019"]])) block_no_data() else block_no_data("No year with 12 months of data")
}

# s23: Food price inflation, annual mean of the monthly values
oc_s23 <- function(ctx) {
  s <- get_annual_from_monthly(ctx$data$country, "N0019")
  if (nrow(s) == 0) return(no_inflation_block(ctx))

  m <- summarise_series(s)
  new_block(
    "ok", "Mean of the 12 months; incomplete years are left out",
    values = list(latest_value = m$latest_value),
    display = list(value = fmt_num(m$latest_value, 1), unit = "%",
                   year = as.character(m$latest_year)),
    latest_year = m$latest_year, unit = m$unit, source = m$source, flag = m$flag
  )
}

# p1: Food price inflation over time
oc_p1 <- function(ctx) {
  s <- get_annual_from_monthly(ctx$data$country, "N0019")
  if (nrow(s) == 0) return(no_inflation_block(ctx))

  st <- block_status("ok", if (nrow(s) < 2) "time series" else character())
  new_block(
    st$status, st$note,
    values = list(time_series = select(s, year, value)),
    latest_year = max(s$year), baseline_year = min(s$year),
    unit = s$unit[1], source = s$source[1]
  )
}

# p2-p5: pending in the old report (agricultural losses, dietary sourcing
# flexibility, breeds at risk, genetic resources): not computed for now
oc_pending <- function(ctx) block_not_available("Pending in the old report: not computed for now")

# p6: Agriculture share of government expenditure and share of GDP over time
oc_p6 <- function(ctx) {
  series <- c("Public Expenditure" = "828", "Share of GDP" = "827")
  s <- map(series, \(u) get_series(ctx$data$country, u) |> filter(!is.na(value)))
  have <- keep(s, \(x) nrow(x) > 0)
  if (length(have) == 0) return(block_no_data())

  ts <- imap(have, \(x, name) transmute(x, series = name, year, value)) |> list_rbind()
  st <- block_status("ok", setdiff(names(series), names(have)))
  new_block(
    st$status, st$note,
    values = list(time_series = ts),
    latest_year = max(ts$year), baseline_year = min(ts$year),
    unit = "%", source = have[[1]]$source[1]
  )
}

# p7: Agriculture orientation index: country, sub-region and World over time
oc_p7 <- function(ctx) {
  country <- get_series(ctx$data$country, "826") |> filter(!is.na(value))
  if (nrow(country) == 0) return(block_no_data())

  line <- function(data, name) {
    get_series(data, "826") |> filter(!is.na(value)) |> transmute(area = name, year, value)
  }
  ts <- bind_rows(
    transmute(country, area = ctx$meta$name, year, value),
    line(ctx$data$sub_region, ctx$areas$sub_region$name),
    line(ctx$data$world, ctx$areas$world$name)
  )

  missing <- c(
    if (!isTRUE(ctx$areas$sub_region$name %in% ts$area)) "sub_region series",
    if (!ctx$areas$world$name %in% ts$area) "world series"
  )
  st <- block_status("ok", missing)
  new_block(
    st$status, st$note,
    values = list(time_series = ts),
    latest_year = max(country$year), baseline_year = min(country$year),
    unit = "index", source = country$source[1]
  )
}

outcome_cross_blocks <- list(
  s2 = oc_s2, s4 = oc_s4, s9 = oc_s9, s10 = oc_s10, s15 = oc_s15, s16 = oc_s16,
  s17 = oc_s17, s23 = oc_s23,
  p1 = oc_p1, p2 = oc_pending, p3 = oc_pending, p4 = oc_pending, p5 = oc_pending,
  p6 = oc_p6, p7 = oc_p7
)

# Sub-indicators (afs_uid) of each block, see outcome1_uids
outcome_cross_uids <- list(
  s2  = c(`GDP growth` = "N0015"),
  s4  = c(`GDP per capita` = "N0012"),
  s9  = c(`food exports` = "N0049", `food imports` = "N0050"),
  s10 = c(`AFF value added` = "N0020"),
  s15 = c(population = "N0003"),
  s16 = c(`rural population` = "N0009"),
  s23 = c(`food inflation` = "N0019"),
  p1  = c(`food inflation` = "N0019"),
  p6  = c(expenditure = "828", `share of GDP` = "827"),
  p7  = "826"
)
