# =============================================================================
# Outcome 4: Livelihoods, poverty and inequality
# =============================================================================
#
# Design and rules: input/template/2_Outcome4_target_design_and_spec.pdf
# (mockup input/template/General_Outcome4_ASM_12_15_26.html)
#   A  a1  share of agrifood systems employment and number of people
#      a2  structure of agrifood systems employment (agriculture, off-farm)
#      a3  share of agriculture in total employment, line
#      a4  informal employment, total, men and women
#   B  b1  people employed in agriculture by sex; b2 young people (15 to 24)
#   C  c1  poverty headcount at three lines; c2 gender income gap; c3 Gini
#   D  d1  agricultural holdings by size; d2 access to electricity;
#      d3  farm infrastructure index; d4 coverage of essential health
#          services; d5 mean years of schooling
#   E  e1  labour market programs; e2 adequacy of benefits; e3 remittances
#
# Rules used here (helpers in R/2-transform/utils.R)
#   R1  neutral page: no comparison with regions or the World (the design has
#       none), no targets, no adjectives
#   R2  only b1 and b2 have a change (percentage points, grey); a1, e1, e2
#       show their first value since 2015; the rest the latest value only
#   R5  shares of women, men and young people from the numbers of people
#   R7  gender income gap = (1 - women / men) x 100, latest year with both
#   R9  size groups of holdings
#   R13 each element uses the latest year of its own series


# ---- Settings ----------------------------------------------------------------

# C1: poverty lines (2021 PPP), in the order of the legend
O4_POVERTY <- tribble(
  ~key,  ~label,           ~uid,  ~color,
  "p300", "USD 3.00 a day", "733", "#D9363B",
  "p420", "USD 4.20 a day", "734", "#EFA0A3",
  "p830", "USD 8.30 a day", "735", "#9AA3AA"
)

# D1 (rule R9): size classes of holdings, with the uid of the number of
# holdings and of their area (ha). `covers`: classes that a wider class
# overlaps; the wider class is used only when all of them are empty.
O4_HOLDINGS <- tribble(
  ~class,       ~group,   ~number_uid, ~area_uid, ~covers,
  "0-<1",       "small",  "762",       "745",     NA,
  "1-<2",       "small",  "763",       "760",     NA,
  "2-<3",       "small",  "764",       "746",     NA,
  "3-<4",       "small",  "766",       "748",     NA,
  "4-<5",       "small",  "767",       "749",     NA,
  "2-<5",       "small",  "765",       "747",     "2-<3,3-<4,4-<5",
  "5-<10",      "medium", "768",       "750",     NA,
  "10-<20",     "medium", "769",       "751",     NA,
  "20-<50",     "medium", "770",       "752",     NA,
  "50-<100",    "large",  "771",       "753",     NA,
  "100-<200",   "large",  "773",       "754",     NA,
  "200-<500",   "large",  "774",       "755",     NA,
  "500-<1000",  "large",  "775",       "756",     NA,
  "1000-<2500", "large",  "777",       "758",     NA,
  ">=2500",     "large",  "778",       "759",     NA,
  ">=1000",     "large",  "776",       "757",     "1000-<2500,>=2500"
)
O4_GROUPS <- tribble(
  ~group,   ~label,   ~range,               ~color,
  "small",  "Small",  "under 5 ha",         "#D9363B",
  "medium", "Medium", "5 to under 50 ha",   "#EC8E91",
  "large",  "Large",  "50 ha and more",     "#F6CFD0"
)


# ---- Helpers -------------------------------------------------------------------

#' First value of a series from 2015, when it is older than the latest one
#' (A1, E1, E2: "22.1% in 2015")
first_value <- function(ctx, uid, latest_year) {
  s <- filter(get_series(ctx$data$country, uid), !is.na(value), year >= BASELINE_YEAR)
  if (nrow(s) == 0 || is.na(latest_year) || s$year[1] >= latest_year) return(NULL)
  list(value = s$value[1], year = s$year[1])
}

#' Change in percentage points with its sign: "+6.1 pp"
fmt_pp <- function(x) {
  if (is.na(x)) return(NA_character_)
  r <- round(x, 1) + 0
  paste0(if (r > 0) "+" else if (r < 0) "-" else "", fmt_num(abs(r), 1), " pp")
}

#' Share (%) of `part_uid` in `total_uid` in their latest common year, and its
#' change in percentage points since 2015 (rule R2: grey; the stable band is
#' tested on the relative change)
share_of <- function(ctx, part_uid, total_uid) {
  part <- filter(get_series(ctx$data$country, part_uid), !is.na(value))
  total <- filter(get_series(ctx$data$country, total_uid), !is.na(value), value > 0)
  both <- inner_join(select(part, year, part = value), select(total, year, total = value), by = "year")
  if (nrow(both) == 0) return(NULL)
  both <- mutate(both, share = part / total * 100)
  now <- slice_max(both, year, n = 1)
  base <- filter(both, year == BASELINE_YEAR)
  pp <- if (nrow(base) == 1 && BASELINE_YEAR < now$year) now$share - base$share else NA_real_
  rel <- if (!is.na(pp) && base$share > 0) pp / base$share * 100 else NA_real_
  list(year = now$year, share = now$share, pp = pp, trend = trend_class(rel),
       source = last(part$source), unit = "%")
}

#' Number of people (series in thousands): "1.68 million", or "45.3 thousand"
#' below 0.1 million
fmt_people <- function(thousands) {
  if (is.na(thousands)) return(list(value = NA_character_, unit = NA_character_))
  if (thousands >= 100) list(value = fmt_num(thousands / 1000, 2), unit = "million")
  else list(value = fmt_num(thousands, 1), unit = "thousand")
}

#' Latest value only (rule R2) of one series
latest_block <- function(ctx, uid, digits = 1, unit_label = "%") {
  simple_block(ctx, uid, unit_label = unit_label, digits = digits)
}


# ---- A. Employment ---------------------------------------------------------------

# a1: share of agrifood systems employment (718), first value since 2015, and
# the number of people (944, thousands)
o4_a1 <- function(ctx) {
  b <- latest_block(ctx, "718")
  if (!b$status %in% c("ok", "partial")) return(b)
  f <- first_value(ctx, "718", b$years$latest)
  people <- metric(ctx, "944")
  p <- fmt_people(people$latest_value)
  b$values$people <- people$latest_value
  b$display$first <- if (is.null(f)) NA_character_ else paste0(fmt_num(f$value, 1), "%")
  b$display$first_year <- if (is.null(f)) NA_character_ else as.character(f$year)
  b$display$people <- p$value
  b$display$people_unit <- p$unit
  b$display$people_year <- as.character(people$latest_year)
  if (people$status == "no_data") {
    st <- block_status("ok", "number of people")
    b$status <- st$status; b$note <- st$note
  }
  b
}

# a2: structure of agrifood systems employment: off-farm = 719, agriculture =
# 100 - 719 (rule R4). Check: 944 - N0090 should equal 709.
o4_a2 <- function(ctx) {
  m <- metric(ctx, "719")
  if (m$status != "ok") return(block_no_data())
  agri <- 100 - m$latest_value
  y <- m$latest_year
  afs <- value_in(get_series(ctx$data$country, "944"), y)
  off <- value_in(get_series(ctx$data$country, "N0090"), y)
  ag  <- value_in(get_series(ctx$data$country, "709"), y)
  remark <- if (!any(is.na(c(afs, off, ag))) && ag > 0 && abs((afs - off) / ag - 1) > 0.01) {
    sprintf("Check: 944 - N0090 = %s, 709 = %s (%d)", fmt_num(afs - off, 1), fmt_num(ag, 1), y)
  } else NA_character_
  st <- block_status("ok", remark = remark)
  new_block(
    st$status, st$note,
    values = list(agriculture = agri, off_farm = m$latest_value),
    display = list(agriculture = paste0(fmt_num(agri, 1), "%"), off_farm = paste0(fmt_num(m$latest_value, 1), "%"),
                   year = as.character(y)),
    latest_year = y, unit = m$unit, source = m$source, flag = m$flag
  )
}

# a3: share of agriculture in total employment (715), all years, no change
o4_a3 <- function(ctx) {
  trend_block(get_series(ctx$data$country, "715"), digits = 1, unit_label = "%", change = FALSE)
}

# a4: informal employment (SDG 8.3.1, whole economy), men and women in the
# same year as the total; no change over time (series with breaks)
o4_a4 <- function(ctx) {
  b <- latest_block(ctx, "N0033")
  if (!b$status %in% c("ok", "partial")) return(b)
  y <- b$years$latest
  men <- value_in(get_series(ctx$data$country, "N0035"), y)
  women <- value_in(get_series(ctx$data$country, "N0034"), y)
  b$values$men <- men
  b$values$women <- women
  b$display$men <- if (is.na(men)) NA_character_ else paste0(fmt_num(men, 1), "%")
  b$display$women <- if (is.na(women)) NA_character_ else paste0(fmt_num(women, 1), "%")
  gone <- c(if (is.na(men)) "men", if (is.na(women)) "women")
  if (length(gone) > 0) {
    st <- block_status("ok", gone)
    b$status <- st$status; b$note <- st$note
  }
  b
}


# ---- B. Who works in agriculture --------------------------------------------------

# b1: women and men among people employed in agriculture (711, 710 / 709)
o4_b1 <- function(ctx) {
  w <- share_of(ctx, "711", "709")
  if (is.null(w)) return(block_no_data())
  men <- value_in(get_series(ctx$data$country, "710"), w$year)
  total <- value_in(get_series(ctx$data$country, "709"), w$year)
  men_share <- if (is.na(men) || is.na(total)) NA_real_ else men / total * 100
  st <- block_status("ok", c(if (is.na(men_share)) "men", if (is.na(w$pp)) sprintf("value of %d", BASELINE_YEAR)))
  new_block(
    st$status, st$note,
    values = list(women = w$share, men = men_share, change_pp = w$pp),
    display = list(women = paste0(fmt_num(w$share, 1), "%"),
                   men = if (is.na(men_share)) NA_character_ else paste0(fmt_num(men_share, 1), "%"),
                   change = fmt_pp(w$pp), trend = w$trend, since = as.character(BASELINE_YEAR),
                   year = as.character(w$year)),
    latest_year = w$year, baseline_year = if (is.na(w$pp)) NA_integer_ else BASELINE_YEAR,
    unit = "%", source = w$source
  )
}

# b2: young people aged 15 to 24 among people employed in agriculture (712 / 709)
o4_b2 <- function(ctx) {
  y <- share_of(ctx, "712", "709")
  if (is.null(y)) {
    if (metric(ctx, "712")$status == "no_data" && metric(ctx, "709")$status != "no_data") {
      return(block_no_data("Missing: people aged 15 to 24 employed in agriculture (only the total is published)"))
    }
    return(block_no_data())
  }
  st <- block_status("ok", if (is.na(y$pp)) sprintf("value of %d", BASELINE_YEAR) else character())
  new_block(
    st$status, st$note,
    values = list(latest_value = y$share, change_pp = y$pp),
    display = list(value = paste0(fmt_num(y$share, 1), "%"), change = fmt_pp(y$pp), trend = y$trend,
                   since = as.character(BASELINE_YEAR), year = as.character(y$year)),
    latest_year = y$year, baseline_year = if (is.na(y$pp)) NA_integer_ else BASELINE_YEAR,
    unit = "%", source = y$source
  )
}


# ---- C. Poverty, earnings and inequality --------------------------------------------

# c1: poverty headcount ratio at the three lines (rule R6), all years with data
o4_c1 <- function(ctx) {
  lines <- pmap(O4_POVERTY, function(key, label, uid, color) {
    s <- filter(get_series(ctx$data$country, uid), !is.na(value))
    if (nrow(s) == 0) return(NULL)
    list(key = key, label = label, color = color, series = select(s, year, value),
         first = fmt_num(s$value[1], 1), latest = paste0(fmt_num(last(s$value), 1), "%"),
         source = last(s$source))
  }) |> compact()
  if (length(lines) == 0) return(block_no_data())
  years <- unlist(map(lines, \(l) l$series$year))
  st <- block_status("ok", setdiff(O4_POVERTY$label, map_chr(lines, "label")))
  new_block(
    st$status, st$note,
    values = list(lines = lines),
    display = list(from = as.character(min(years)), year = as.character(max(years))),
    latest_year = max(years), baseline_year = min(years), unit = "%", source = lines[[1]]$source
  )
}

# c2: gender income gap (rule R7): average hourly earnings of employees,
# women (738) against men (737), latest year with both; amounts never shown
o4_c2 <- function(ctx) {
  men <- filter(get_series(ctx$data$country, "737"), !is.na(value), value > 0)
  women <- filter(get_series(ctx$data$country, "738"), !is.na(value))
  both <- inner_join(select(men, year, men = value, source), select(women, year, women = value), by = "year")
  if (nrow(both) == 0) return(block_no_data())
  now <- slice_max(both, year, n = 1)
  gap <- (1 - now$women / now$men) * 100
  new_block(
    "ok",
    values = list(latest_value = gap),
    display = list(value = fmt_num(abs(gap), 1), year = as.character(now$year),
                   # women earn less (gap > 0) or more (gap < 0) than men
                   word = if (gap < 0) "more" else "less"),
    latest_year = now$year, unit = "%", source = now$source
  )
}

# c3: Gini index, latest value on a 0 to 100 scale line (rule R8)
o4_c3 <- function(ctx) latest_block(ctx, "740", digits = 1, unit_label = "")


# ---- D. Land, infrastructure and services -------------------------------------------

# d1: holdings by size group (rule R9), latest census year of the number of
# holdings; the area from the same year
o4_d1 <- function(ctx) {
  read_classes <- function(uid_col) {
    O4_HOLDINGS |>
      mutate(series = map(.data[[uid_col]], \(u) filter(get_series(ctx$data$country, u), !is.na(value))))
  }
  num <- read_classes("number_uid")
  years <- unlist(map(num$series, "year"))
  if (length(years) == 0) return(block_no_data())
  year <- max(years)

  # Values of one census year, without double counting (rule R9.3)
  class_values <- function(tab) {
    v <- map_dbl(tab$series, \(s) value_in(s, year))
    names(v) <- tab$class
    for (i in which(!is.na(tab$covers))) {
      narrow <- strsplit(tab$covers[i], ",")[[1]]
      if (any(!is.na(v[narrow]))) v[tab$class[i]] <- NA_real_
    }
    g <- tapply(v, tab$group, \(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE))
    unname(as.numeric(g[O4_GROUPS$group]))
  }
  n_groups <- class_values(num)
  n_total <- sum(n_groups, na.rm = TRUE)
  if (n_total <= 0) return(block_no_data())
  a_groups <- class_values(read_classes("area_uid"))
  a_total <- sum(a_groups, na.rm = TRUE)
  has_area <- a_total > 0

  #' Hectares: million with one decimal from 1 million, two below; thousand
  #' below 0.01 million
  fmt_ha <- function(ha) {
    if (is.na(ha)) return(NA_character_)
    if (ha >= 1e6) paste(fmt_num(ha / 1e6, 1), "million hectares")
    else if (ha >= 1e4) paste(fmt_num(ha / 1e6, 2), "million hectares")
    else paste(fmt_num(ha / 1e3, 1), "thousand hectares")
  }
  groups <- O4_GROUPS |>
    mutate(number = n_groups, number_share = number / n_total * 100,
           area = if (has_area) a_groups else NA_real_,
           area_share = if (has_area) area / a_total * 100 else NA_real_)
  missing <- c(O4_GROUPS$label[is.na(n_groups)], if (!has_area) "area of holdings")
  st <- block_status("ok", missing)
  src <- last(num$series[[which.max(map_int(num$series, nrow))]]$source)

  new_block(
    st$status, st$note,
    values = list(groups = groups, number_total = n_total, area_total = if (has_area) a_total else NA_real_),
    display = list(
      year = as.character(year), has_area = has_area,
      groups = groups |> transmute(
        group, label, range, color,
        width = coalesce(number_share, 0),
        number_share = if_else(is.na(number_share), NA_character_, paste0(fmt_num(number_share, 1), "%")),
        area_share = if_else(is.na(area_share), NA_character_, paste0(fmt_num(area_share, 1), "%")),
        area = map_chr(area, fmt_ha)
      )
    ),
    latest_year = year, unit = "No", source = src
  )
}

# d2: access to electricity, rural (730) and urban (729); a row without data
# is left out
o4_d2 <- function(ctx) {
  rows <- imap(c(Rural = "730", Urban = "729"), function(uid, name) {
    m <- metric(ctx, uid)
    if (m$status != "ok") return(NULL)
    tibble(key = tolower(name), label = name, value = m$latest_value, year = m$latest_year, source = m$source)
  }) |> compact() |> bind_rows()
  if (nrow(rows) == 0) return(block_no_data())
  st <- block_status("ok", setdiff(c("Rural", "Urban"), rows$label))
  new_block(
    st$status, st$note,
    values = list(rows = select(rows, key, label, value, year)),
    display = list(year = as.character(max(rows$year)),
                   rows = transmute(rows, key, label, width = pmin(100, pmax(0, value)),
                                    value = paste0(fmt_num(value, 1), "%"), year = as.character(year))),
    latest_year = max(rows$year), unit = "%", source = rows$source[1]
  )
}

# d3: farm infrastructure index (0 to 100, rule R8)
o4_d3 <- function(ctx) latest_block(ctx, "N0091", digits = 1, unit_label = "")
# d4: coverage of essential health services index (SDG 3.8.1; N0092 is named
# "Farm infrastructure index" in the platform by mistake)
o4_d4 <- function(ctx) latest_block(ctx, "N0092", digits = 0, unit_label = "")
# d5: mean years of schooling, both sexes; no target on this page (rule R1)
o4_d5 <- function(ctx) latest_block(ctx, "720", digits = 1, unit_label = "years")


# ---- E. Social protection -------------------------------------------------------------

#' Ring (rule R10) with the first value since 2015
ring_first_block <- function(ctx, uid, whole_if_integer = FALSE) {
  b <- latest_block(ctx, uid)
  if (!b$status %in% c("ok", "partial")) return(b)
  digits <- function(x) if (whole_if_integer && isTRUE(abs(x - round(x)) < 1e-9)) 0 else 1
  v <- b$values$latest_value
  b$display$value <- fmt_num(v, digits(v))
  f <- first_value(ctx, uid, b$years$latest)
  b$display$first <- if (is.null(f)) NA_character_ else paste0(fmt_num(f$value, digits(f$value)), "%")
  b$display$first_year <- if (is.null(f)) NA_character_ else as.character(f$year)
  b
}

# e1: population covered by labour market programs (784)
o4_e1 <- function(ctx) ring_first_block(ctx, "784", whole_if_integer = TRUE)
# e2: adequacy of benefits (787)
o4_e2 <- function(ctx) ring_first_block(ctx, "787")

# e3: remittances, % of GDP: two decimals below 1%, one from 1%; always shown
o4_e3 <- function(ctx) {
  b <- latest_block(ctx, "724")
  if (!b$status %in% c("ok", "partial")) return(b)
  v <- b$values$latest_value
  b$display$value <- fmt_num(v, if (abs(v) < 1) 2 else 1)
  b
}


# ---- Blocks ---------------------------------------------------------------------

outcome4_blocks <- list(
  a1 = o4_a1, a2 = o4_a2, a3 = o4_a3, a4 = o4_a4,
  b1 = o4_b1, b2 = o4_b2,
  c1 = o4_c1, c2 = o4_c2, c3 = o4_c3,
  d1 = o4_d1, d2 = o4_d2, d3 = o4_d3, d4 = o4_d4, d5 = o4_d5,
  e1 = o4_e1, e2 = o4_e2, e3 = o4_e3
)

# Sub-indicators (afs_uid) of each block, see outcome1_uids
outcome4_uids <- list(
  a1 = c(`agrifood systems employment` = "718", people = "944"),
  a2 = c(`off-farm agrifood employment` = "719"),
  a3 = c(`agricultural employment` = "715"),
  a4 = c(`informal employment` = "N0033", "N0035", "N0034"),
  b1 = c(`agricultural employment by sex` = "709", "710", "711"),
  b2 = c(`young people` = "712", "709"),
  c1 = c(`poverty headcount ratio` = "733", "734", "735"),
  c2 = c(`hourly earnings` = "737", "738"),
  c3 = c(gini = "740"),
  d1 = c(`holdings, number` = O4_HOLDINGS$number_uid[1], O4_HOLDINGS$number_uid[-1],
         `holdings, area` = O4_HOLDINGS$area_uid[1], O4_HOLDINGS$area_uid[-1]),
  d2 = c(`electricity, rural` = "730", `electricity, urban` = "729"),
  d3 = c(`farm infrastructure index` = "N0091"),
  d4 = c(`coverage of essential health services` = "N0092"),
  d5 = c(`mean years of schooling` = "720"),
  e1 = c(`labour market programs` = "784"),
  e2 = c(`adequacy of benefits` = "787"),
  e3 = c(remittances = "724")
)
