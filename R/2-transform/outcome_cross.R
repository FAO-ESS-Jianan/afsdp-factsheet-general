# =============================================================================
# Cross-cutting page: Outcome 5 (resilience), Outcome 6 (means of
# implementation, with trade) and the socio-economic indicators
# =============================================================================
#
# Design and rules: input/template/2_CrossCutting_target_design_and_spec.pdf
# (mockup input/template/General_CrossCutting_ASM_12_15_26.html)
#   A  a1  food price anomalies (bars by year); a2 dietary sourcing
#          flexibility; a3 direct agricultural loss from disasters
#   B  b1  agriculture orientation index; b2 government effectiveness;
#          b3 civil society participation; b4 to b6 account, Internet, mobile
#   C  c1  food trade balance and export to import ratio (C1, C2); c3
#          exports and imports over time; c4, c5 main food groups exported
#          and imported
#   D  d1 to d10  socio-economic indicators
#
# Rules used here (helpers in R/2-transform/utils.R)
#   R3  category of each year of the food price anomalies
#   R4  disaster loss: latest year with a value above zero
#   R5  orientation index: scale from 0 to 2 (or the next whole number above
#       the index) and the sentence comparing its two components
#   R7  trade balance and ratio, latest year with exports and imports
#   R8  main food groups: share of the total, at least 1%, first four
#   R12 neutral page: no region or World (the design has none), no trend
#   Units: small countries get million (or thousand) in place of billion
#   (or million), so that no value reads 0.0


# ---- Settings ----------------------------------------------------------------

# A1 (rule R3): categories of the indicator of food price anomalies
O5_ANOMALY <- tribble(
  ~key,       ~label,                            ~from, ~color,
  "normal",   "Normal, below 0.5",               -Inf,  "#F3C9CB",
  "moderate", "Moderately high, 0.5 to below 1", 0.5,   "#E47176",
  "abnormal", "Abnormally high, 1 or more",      1,     "#A8262A"
)

# C4, C5 (rule R8): food groups, exports and imports
O6_GROUPS <- tribble(
  ~label,                       ~export_uid, ~import_uid,
  "Cereals",                    "846",       "862",
  "Dairy products",             "847",       "863",
  "Fruit",                      "848",       "864",
  "Meat and meat preparations", "849",       "865",
  "Pulses",                     "850",       "866",
  "Roots and tubers",           "851",       "867",
  "Sugar crops",                "852",       "868",
  "Vegetables",                 "853",       "869"
)
O6_GROUP_MIN_SHARE <- 1
O6_GROUP_N <- 4
O6_EXPORTS <- "943"
O6_IMPORTS <- "942"

# R7: ratio band in which exports and imports "differ by"
O6_BALANCE_BAND <- c(0.95, 1.05)


# ---- Helpers -------------------------------------------------------------------

#' Unit of trade values (series in 1000 USD), from the largest value shown:
#' billion USD from 1 billion, million USD from 1 million, thousand USD below
trade_unit <- function(max_thousand) {
  if (!is.na(max_thousand) && max_thousand >= 1e6) list(scale = 1e6, unit = "billion USD", digits = 1)
  else if (!is.na(max_thousand) && max_thousand >= 1e3) list(scale = 1e3, unit = "million USD", digits = 0)
  else list(scale = 1, unit = "thousand USD", digits = 0)
}

#' Latest value of one series, as a block with the given format
latest_value_block <- function(ctx, uid, digits = 1, unit_label = "") {
  simple_block(ctx, uid, unit_label = unit_label, digits = digits)
}


# ---- A. Outcome 5. Increased resilience -------------------------------------------

# a1: indicator of food price anomalies, one bar per year (rule R3)
oc_a1 <- function(ctx) {
  s <- filter(get_series(ctx$data$country, "798"), !is.na(value), year >= BASELINE_YEAR)
  if (nrow(s) == 0) return(block_no_data())
  cat_of <- function(v) O5_ANOMALY$key[findInterval(v, O5_ANOMALY$from)]
  bars <- transmute(s, year, value, category = cat_of(value))
  obs <- last_row(s)
  new_block(
    "ok",
    values = list(bars = bars),
    display = list(from = as.character(min(s$year)), year = as.character(max(s$year))),
    latest_year = max(s$year), baseline_year = min(s$year),
    unit = obs$unit, source = obs$source, flag = obs$flag
  )
}

# a2: dietary sourcing flexibility index, 0 to 1, two decimals
oc_a2 <- function(ctx) latest_value_block(ctx, "804", digits = 2)

# a3: direct agricultural loss attributed to disasters (rule R4): latest year
# with a value above zero. Unit CU_USD read as million USD (to be confirmed
# with the platform team, open point 1).
oc_a3 <- function(ctx) {
  s <- filter(get_series(ctx$data$country, "793"), !is.na(value), value > 0)
  if (nrow(s) == 0) {
    return(block_no_data(if (is.null(ctx$data$country[["793"]])) "No data for this country between 2015 and 2025"
                         else "No year with a loss above zero"))
  }
  last <- slice_tail(s, n = 1)
  new_block(
    "ok", "Unit CU_USD read as million USD (to be confirmed)",
    values = list(latest_value = last$value),
    display = list(value = fmt_num(last$value, 0), unit = "million USD, current", year = as.character(last$year)),
    latest_year = last$year, unit = last$unit, source = last$source, flag = last$flag
  )
}


# ---- B. Outcome 6. Better means of implementation ------------------------------------

# b1: agriculture orientation index (rule R5)
oc_b1 <- function(ctx) {
  m <- metric(ctx, "826")
  if (m$status != "ok") return(block_no_data())
  y <- m$latest_year
  idx <- m$latest_value
  spend <- value_in(get_series(ctx$data$country, "828"), y)
  gdp <- value_in(get_series(ctx$data$country, "827"), y)
  scale_max <- if (idx > 2) ceiling(idx) else 2
  word <- if (round(idx, 2) == 1) "same" else if (idx < 1) "smaller" else "larger"
  st <- block_status("ok", if (is.na(spend) || is.na(gdp)) "the two shares in the year of the index" else character())
  new_block(
    st$status, st$note,
    values = list(latest_value = idx, expenditure = spend, gdp = gdp, scale_max = scale_max),
    display = list(value = fmt_num(idx, 2), year = as.character(y), word = word,
                   expenditure = if (is.na(spend)) NA_character_ else paste0(fmt_num(spend, 2), "%"),
                   gdp = if (is.na(gdp)) NA_character_ else paste0(fmt_num(gdp, 2), "%"),
                   scale_max = as.character(scale_max)),
    latest_year = y, unit = m$unit, source = m$source, flag = m$flag
  )
}

# b2: government effectiveness index, 0 to 100 (scale to be confirmed)
oc_b2 <- function(ctx) latest_value_block(ctx, "824", digits = 1)
# b3: civil society participation index, 0 to 1
oc_b3 <- function(ctx) latest_value_block(ctx, "820", digits = 2)
# b4 to b6: account at a financial institution, Internet, mobile telephone
oc_b4 <- function(ctx) latest_value_block(ctx, "830", unit_label = "%")
oc_b5 <- function(ctx) latest_value_block(ctx, "835", unit_label = "%")
oc_b6 <- function(ctx) latest_value_block(ctx, "836", unit_label = "%")


# ---- C. Trade (food excluding fish) ---------------------------------------------------

#' Exports and imports in the latest year with both (rule R7.1)
trade_year <- function(ctx) {
  ex <- filter(get_series(ctx$data$country, O6_EXPORTS), !is.na(value))
  im <- filter(get_series(ctx$data$country, O6_IMPORTS), !is.na(value))
  both <- inner_join(select(ex, year, exports = value, source), select(im, year, imports = value), by = "year")
  if (nrow(both) == 0) return(NULL)
  slice_max(both, year, n = 1)
}

# c1: food trade balance (C1) and export to import ratio (C2)
oc_c1 <- function(ctx) {
  t <- trade_year(ctx)
  if (is.null(t)) return(block_no_data())
  balance <- t$exports - t$imports
  ratio <- if (t$imports > 0) t$exports / t$imports else NA_real_
  wording <- if (is.na(ratio) || ratio > O6_BALANCE_BAND[2]) "exports_exceed"
             else if (ratio < O6_BALANCE_BAND[1]) "imports_exceed" else "differ"
  u <- trade_unit(abs(balance))
  st <- block_status("ok", if (is.na(ratio)) "ratio (no imports)" else character())
  new_block(
    st$status, st$note,
    values = list(exports = t$exports, imports = t$imports, balance = balance, ratio = ratio),
    display = list(value = fmt_num(abs(balance) / u$scale, u$digits), unit = u$unit,
                   wording = wording, ratio = fmt_num(ratio, 2), year = as.character(t$year)),
    latest_year = t$year, unit = "1000 USD", source = t$source
  )
}

# c3: food exports and imports over time, axis from zero
oc_c3 <- function(ctx) {
  get <- function(uid) filter(get_series(ctx$data$country, uid), !is.na(value), year >= BASELINE_YEAR)
  ex <- get(O6_EXPORTS); im <- get(O6_IMPORTS)
  if (nrow(ex) == 0 && nrow(im) == 0) return(block_no_data())
  u <- trade_unit(max(c(ex$value, im$value)))
  digits <- u$digits
  line <- function(s) if (nrow(s) == 0) NULL else list(
    series = transmute(s, year, value = value / u$scale),
    first = fmt_num(s$value[1] / u$scale, digits), latest = fmt_num(last(s$value) / u$scale, digits))
  st <- block_status("ok", c(if (nrow(ex) == 0) "exports", if (nrow(im) == 0) "imports"))
  years <- c(ex$year, im$year)
  new_block(
    st$status, st$note,
    values = list(exports = line(ex), imports = line(im)),
    display = list(unit = u$unit, from = as.character(min(years)), year = as.character(max(years))),
    latest_year = max(years), baseline_year = min(years), unit = "1000 USD",
    source = c(ex$source, im$source)[1]
  )
}

#' Main food groups (rule R8) of one flow, in the year of the balance
food_groups_block <- function(ctx, uid_col, total_uid) {
  t <- trade_year(ctx)
  if (is.null(t)) return(block_no_data())
  total <- if (total_uid == O6_EXPORTS) t$exports else t$imports
  if (is.na(total) || total <= 0) return(block_no_data("No trade in the year of the balance"))
  rows <- O6_GROUPS |>
    mutate(value = map_dbl(.data[[uid_col]], \(u) value_in(get_series(ctx$data$country, u), t$year)),
           share = value / total * 100) |>
    filter(!is.na(value), share >= O6_GROUP_MIN_SHARE) |>
    arrange(desc(value)) |>
    slice_head(n = O6_GROUP_N)
  if (nrow(rows) == 0) return(block_no_data(sprintf("No food group with %s%% or more", O6_GROUP_MIN_SHARE)))
  u <- trade_unit(max(rows$value))
  new_block(
    "ok",
    values = list(groups = select(rows, label, value, share)),
    display = list(
      year = as.character(t$year), unit = u$unit,
      rows = transmute(rows, label, width = value / max(value) * 100,
                       value = fmt_num(value / u$scale, u$digits + 1),
                       share = paste0(fmt_num(share, 1), "%"))
    ),
    latest_year = t$year, unit = "1000 USD", source = t$source
  )
}
oc_c4 <- function(ctx) food_groups_block(ctx, "export_uid", O6_EXPORTS)
oc_c5 <- function(ctx) food_groups_block(ctx, "import_uid", O6_IMPORTS)


# ---- D. Socio-economic indicators (latest value only) ----------------------------------

# d1: population, million (thousand below 0.1 million)
oc_d1 <- function(ctx) {
  b <- latest_value_block(ctx, "N0003")
  if (!b$status %in% c("ok", "partial")) return(b)
  v <- b$values$latest_value
  big <- v >= 1e5
  b$display$value <- fmt_num(v / if (big) 1e6 else 1e3, 1)
  b$display$unit <- if (big) "million" else "thousand"
  b
}
oc_d2 <- function(ctx) latest_value_block(ctx, "N0009", unit_label = "%")
oc_d3 <- function(ctx) latest_value_block(ctx, "N0012", digits = 0)
oc_d4 <- function(ctx) latest_value_block(ctx, "N0015", unit_label = "%")
oc_d5 <- function(ctx) latest_value_block(ctx, "N0018", unit_label = "%")

# d6: food price inflation, mean of the 12 monthly values of the latest year
# with 12 months; incomplete years are left out
oc_d6 <- function(ctx) {
  s <- get_annual_from_monthly(ctx$data$country, "N0019")
  if (nrow(s) == 0) {
    return(if (is.null(ctx$data$country[["N0019"]])) block_no_data() else block_no_data("No year with 12 months of data"))
  }
  m <- summarise_series(s)
  new_block(
    "ok", "Mean of the 12 months; incomplete years are left out",
    values = list(latest_value = m$latest_value),
    display = list(value = fmt_num(m$latest_value, 1), unit = "%", year = as.character(m$latest_year)),
    latest_year = m$latest_year, unit = m$unit, source = m$source, flag = m$flag
  )
}
oc_d7 <- function(ctx) latest_value_block(ctx, "N0021", unit_label = "%")
oc_d8 <- function(ctx) latest_value_block(ctx, "N0027", unit_label = "%")
oc_d9 <- function(ctx) latest_value_block(ctx, "N0049", unit_label = "%")
oc_d10 <- function(ctx) latest_value_block(ctx, "N0050", unit_label = "%")


# ---- Blocks ---------------------------------------------------------------------

outcome_cross_blocks <- list(
  a1 = oc_a1, a2 = oc_a2, a3 = oc_a3,
  b1 = oc_b1, b2 = oc_b2, b3 = oc_b3, b4 = oc_b4, b5 = oc_b5, b6 = oc_b6,
  c1 = oc_c1, c3 = oc_c3, c4 = oc_c4, c5 = oc_c5,
  d1 = oc_d1, d2 = oc_d2, d3 = oc_d3, d4 = oc_d4, d5 = oc_d5,
  d6 = oc_d6, d7 = oc_d7, d8 = oc_d8, d9 = oc_d9, d10 = oc_d10
)

# Sub-indicators (afs_uid) of each block, see outcome1_uids
outcome_cross_uids <- list(
  a1  = c(`food price anomalies` = "798"),
  a2  = c(`dietary sourcing flexibility` = "804"),
  a3  = c(`agricultural loss from disasters` = "793"),
  b1  = c(`orientation index` = "826", "828", "827"),
  b2  = c(`government effectiveness` = "824"),
  b3  = c(`civil society participation` = "820"),
  b4  = c(account = "830"),
  b5  = c(Internet = "835"),
  b6  = c(`mobile telephone` = "836"),
  c1  = c(`food exports` = O6_EXPORTS, `food imports` = O6_IMPORTS),
  c3  = c(`food exports` = O6_EXPORTS, `food imports` = O6_IMPORTS),
  c4  = c(`food groups exported` = O6_GROUPS$export_uid[1], O6_GROUPS$export_uid[-1]),
  c5  = c(`food groups imported` = O6_GROUPS$import_uid[1], O6_GROUPS$import_uid[-1]),
  d1  = c(population = "N0003"),
  d2  = c(`rural population` = "N0009"),
  d3  = c(`GDP per capita` = "N0012"),
  d4  = c(`GDP growth` = "N0015"),
  d5  = c(`GDP deflator` = "N0018"),
  d6  = c(`food price inflation` = "N0019"),
  d7  = c(`AFF value added` = "N0021"),
  d8  = c(`rural youth employment` = "N0027"),
  d9  = c(`food exports` = "N0049"),
  d10 = c(`food imports` = "N0050")
)
