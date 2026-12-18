# =============================================================================
# Outcome 2: Food, nutrition and health
# =============================================================================
#
# Design and rules: input/template/2_Outcome2_target_design_and_spec.pdf
#   A  a1, a2, a3       hunger and food insecurity
#   B  b1 ... b5        food supply and healthy diets
#   C  c1, c2, c3       the state of nutrition
#   D  d1, d2           safe water and food waste
#
# Rules used here (helpers in R/2-transform/utils.R)
#   R1  "1 in N": N = 100 / prevalence, rounded (icons drawn when N <= 10)
#   R2  undernourishment "<2.5": read the text value; the green note gives the
#       first year of the latest continuous run of "<2.5"
#   R3  position_line(): country, region (compare_region()) and World
#   R4  "Target met" when the latest value meets the 2030 target
#   R7  no change over time on this page: trend lines only (b1, b5)
#   R8  each element uses the latest year of its own series
#
# 2030 targets: TARGETS in R/2-transform/targets.R (same for every country).
# Blocks with a target get values$target and display$target, display$target_met.


# ---- Settings ----------------------------------------------------------------

# R1: people icons are drawn only up to this N
ONE_IN_N_ICONS_MAX <- 10

# B2: kcal per gram
KCAL_PER_G <- c(carbohydrates = 4, fat = 9, protein = 4)


# ---- Helpers -------------------------------------------------------------------

#' TRUE for text values such as "<2.5" (afs_value empty)
is_below_text <- function(s) is.na(s$value) & grepl("^\\s*<", s$text %||% "")

#' Latest value of a series, one decimal (or its threshold text) and its year
latest_part <- function(ctx, uid, digits = 1, scale = 1) {
  m <- metric(ctx, uid)
  list(status = m$status, value = m$latest_value, year = m$latest_year,
       display = if (m$status == "no_data") NA_character_ else fmt_latest(m, digits, scale),
       source = m$source, unit = m$unit)
}

#' Food insecurity column (A2, A3): prevalence, people affected (same year,
#' thousands -> millions), men and women
fi_block <- function(ctx, uid_prev, uid_number, uid_men, uid_women, one_in_n = FALSE) {
  m <- metric(ctx, uid_prev)
  if (m$status == "no_data") return(block_no_data())

  number <- value_in(get_series(ctx$data$country, uid_number), m$latest_year) / 1000
  men    <- latest_part(ctx, uid_men)
  women  <- latest_part(ctx, uid_women)

  n <- if (one_in_n && m$status == "ok" && m$latest_value > 0) round(100 / m$latest_value) else NA_real_
  if (isTRUE(n < 2)) n <- NA_real_

  missing <- c(if (is.na(number)) "number of people",
               if (men$status == "no_data") "men", if (women$status == "no_data") "women")
  st <- block_status(m$status, missing)
  b <- new_block(
    st$status, st$note,
    values = list(latest_value = m$latest_value, number_million = number, one_in_n = n,
                  men = men$value, women = women$value),
    display = list(
      value = fmt_latest(m, 1), year = as.character(m$latest_year),
      one_in_n = fmt_num(n, 0), icons = !is.na(n) && n <= ONE_IN_N_ICONS_MAX,
      number = fmt_num(number, 1),
      men = men$display, women = women$display
    ),
    latest_year = m$latest_year, unit = m$unit, source = m$source, flag = m$flag
  )
  add_target(b, uid_prev, m$latest_value, m$latest_text)
}

#' Hero number with a position line against region and World (B4, C1, C2)
line_block <- function(ctx, uid, digits = 1, suffix = "") {
  m <- metric(ctx, uid)
  if (m$status == "no_data") return(block_no_data())
  line <- if (m$status == "ok") position_line(ctx, uid, m$latest_year, m$latest_value, digits, suffix) else NULL
  st <- block_status(m$status, if (is.null(line)) "region and World values" else character())
  new_block(
    st$status, st$note,
    values = list(latest_value = m$latest_value, line = line),
    display = list(value = fmt_latest(m, digits), year = as.character(m$latest_year)),
    latest_year = m$latest_year, unit = m$unit, source = m$source, flag = m$flag
  )
}


# ---- A. Hunger and food insecurity -----------------------------------------------

# a1: prevalence of undernourishment (128) and number of people (129, millions)
o2_a1 <- function(ctx) {
  s <- get_series(ctx$data$country, "128")
  s <- s[!is.na(s$value) | !is.na(s$text), ]
  if (nrow(s) == 0) return(block_no_data())
  latest <- slice_tail(s, n = 1)
  below <- is_below_text(latest)

  since <- NA_integer_
  if (below) {
    # R2: first year of the latest continuous run of "<2.5"
    lt <- is_below_text(s)
    i <- nrow(s)
    while (i > 1 && lt[i - 1] && s$year[i - 1] == s$year[i] - 1) i <- i - 1
    since <- s$year[i]
  }

  number <- if (below || is.na(latest$value)) NA_real_ else
    value_in(get_series(ctx$data$country, "129"), latest$year)
  missing <- if (!below && is.na(number)) "number of people" else character()
  st <- block_status(if (below || !is.na(latest$value)) "ok" else "threshold", missing)

  b <- new_block(
    st$status, st$note,
    values = list(latest_value = latest$value, below_threshold = below,
                  since_year = since, number_million = number),
    display = list(
      value = if (is.na(latest$value)) trimws(latest$text) else fmt_num(latest$value, 1),
      year = as.character(latest$year),
      since = if (is.na(since)) NA_character_ else as.character(since),
      number = fmt_num(number, 1)
    ),
    latest_year = latest$year, unit = latest$unit, source = latest$source, flag = latest$flag
  )
  add_target(b, "128", latest$value, latest$text)
}

# a2: moderate or severe food insecurity, "1 in N" (130, 139, 131, 132)
o2_a2 <- function(ctx) fi_block(ctx, "130", "139", "131", "132", one_in_n = TRUE)

# a3: severe food insecurity (133, 136, 134, 135)
o2_a3 <- function(ctx) fi_block(ctx, "133", "136", "134", "135")


# ---- B. Food supply and healthy diets --------------------------------------------

# b1: dietary energy supply, kcal/capita/day, with trend line from 2015
o2_b1 <- function(ctx) {
  trend_block(get_series(ctx$data$country, "171"), digits = 0,
              unit_label = "kcal/capita/day", change = FALSE)
}

# b2: sources of dietary energy: carbohydrates (192), fat (191), protein (183)
# in grams, energy (171) in kcal; latest year with all four
o2_b2 <- function(ctx) {
  uids <- c(energy = "171", carbohydrates = "192", fat = "191", protein = "183")
  series <- map(uids, \(u) filter(get_series(ctx$data$country, u), !is.na(value)))
  if (all(map_int(series, nrow) == 0)) return(block_no_data())
  years <- Reduce(intersect, map(series, "year"))
  if (length(years) == 0) {
    gone <- names(uids)[map_int(series, nrow) == 0]
    return(block_no_data(paste("Missing:", paste(if (length(gone)) gone else "a common year", collapse = ", "))))
  }
  year <- max(years)
  v <- map_dbl(series, \(s) value_in(s, year))
  if (v[["energy"]] <= 0) return(block_no_data("Energy supply is zero"))

  shares <- v[names(KCAL_PER_G)] * KCAL_PER_G / v[["energy"]] * 100
  parts <- tibble(
    key   = c(names(KCAL_PER_G), "other"),
    label = c("Carbohydrates", "Fat", "Protein", "Other"),
    share_pct = c(shares, max(0, 100 - sum(shares)))
  )
  new_block(
    "ok",
    values = list(parts = parts, grams = v[names(KCAL_PER_G)], energy = v[["energy"]]),
    display = list(parts = mutate(parts, text = paste0(fmt_num(share_pct, 0), "%")),
                   year = as.character(year)),
    latest_year = year, unit = "% of dietary energy supply", source = last_row(series$energy)$source
  )
}

# b3: minimum dietary diversity, women aged 15 to 49 years
o2_b3 <- function(ctx) {
  b <- simple_block(ctx, "149", unit_label = "%", digits = 1)
  add_target(b, "149", b$values$latest_value %||% NA_real_, b$values$latest_text %||% NA_character_)
}

# b4: cost of a healthy diet, PPP dollars per person per day, position line
o2_b4 <- function(ctx) line_block(ctx, "658", digits = 2)

# b5: population that cannot afford a healthy diet, with trend line
o2_b5 <- function(ctx) {
  trend_block(get_series(ctx$data$country, "659"), digits = 1, unit_label = "%", change = FALSE)
}


# ---- C. The state of nutrition ---------------------------------------------------

o2_c1 <- function(ctx) line_block(ctx, "147", digits = 1, suffix = "%")  # obesity in adults
o2_c2 <- function(ctx) line_block(ctx, "145", digits = 1, suffix = "%")  # anaemia in women

# c3: children under five: stunting (142), wasting (143), overweight (144)
o2_c3 <- function(ctx) {
  rings <- tribble(
    ~key,         ~label,       ~uid,
    "stunting",   "Stunting",   "142",
    "wasting",    "Wasting",    "143",
    "overweight", "Overweight", "144"
  )
  parts <- pmap(rings, function(key, label, uid) {
    p <- latest_part(ctx, uid)
    # R4: target and "Target met" from targets.R; stunting has a relative
    # target (vs baseline) that is not tested, so it always shows its value
    t <- target_check(uid, p$value)
    met <- p$status == "ok" && isTRUE(t$met)
    tibble(key = key, label = label, uid = uid, target = t$text %||% "", status = p$status,
           value = p$value, year = p$year, text = p$display, target_met = met,
           source = p$source)
  }) |> list_rbind()

  have <- parts$status != "no_data"
  if (!any(have)) return(block_no_data())
  st <- block_status("ok", missing = parts$label[!have])
  yrs <- parts$year[have]
  common <- as.integer(names(which.max(table(yrs))))

  new_block(
    st$status, st$note,
    values = list(rings = select(parts, key, uid, value, year, target_met)),
    display = list(rings = select(parts, key, label, target, text, year, target_met, status),
                   year = as.character(common)),
    latest_year = max(yrs), unit = "%", source = first(na.omit(parts$source))
  )
}


# ---- D. Safe water and food waste ------------------------------------------------

# d1: safely managed drinking water, total (636) and urban (A6361)
o2_d1 <- function(ctx) {
  total <- metric(ctx, "636")
  if (total$status == "no_data") {
    # The block shows the total; urban areas alone are not shown
    if (metric(ctx, "A6361")$status != "no_data") {
      return(block_no_data("Missing: total population (only urban areas are published)"))
    }
    return(block_no_data())
  }
  urban <- latest_part(ctx, "A6361")
  st <- block_status(total$status, if (urban$status == "no_data") "urban areas" else character())
  b <- new_block(
    st$status, st$note,
    values = list(latest_value = total$latest_value, urban = urban$value),
    display = list(value = fmt_latest(total, 1), year = as.character(total$latest_year),
                   urban = urban$display, urban_year = as.character(urban$year)),
    latest_year = total$latest_year, unit = total$unit, source = total$source, flag = total$flag
  )
  add_target(b, "636", total$latest_value, total$latest_text)
}

# d2: food waste per person per year, kg (no change over time). A value of 0
# cannot be true (every household wastes some food): it is taken as no data.
o2_d2 <- function(ctx) {
  m <- metric(ctx, "662")
  if (isTRUE(m$latest_value == 0)) {
    return(block_no_data(sprintf("Value 0 published for %d: taken as no data (to be confirmed)", m$latest_year)))
  }
  simple_block(ctx, "662", unit_label = "kg", digits = 1)
}


# ---- Blocks and their sub-indicators ---------------------------------------------

outcome2_blocks <- list(
  a1 = o2_a1, a2 = o2_a2, a3 = o2_a3,
  b1 = o2_b1, b2 = o2_b2, b3 = o2_b3, b4 = o2_b4, b5 = o2_b5,
  c1 = o2_c1, c2 = o2_c2, c3 = o2_c3,
  d1 = o2_d1, d2 = o2_d2
)

# Sub-indicators (afs_uid) of each block, see outcome1_uids
outcome2_uids <- list(
  a1 = c(prevalence = "128", number = "129"),
  a2 = c(`moderate or severe food insecurity` = "130", "139", "131", "132"),
  a3 = c(`severe food insecurity` = "133", "136", "134", "135"),
  b1 = c(`dietary energy supply` = "171"),
  b2 = c(carbohydrates = "192", fat = "191", protein = "183", energy = "171"),
  b3 = c(`dietary diversity` = "149"),
  b4 = c(`cost of a healthy diet` = "658"),
  b5 = c(`unaffordability` = "659"),
  c1 = c(obesity = "147"),
  c2 = c(anaemia = "145"),
  c3 = c(stunting = "142", wasting = "143", overweight = "144"),
  d1 = c(total = "636", urban = "A6361"),
  d2 = c(`food waste` = "662")
)
