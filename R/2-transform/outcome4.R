# =============================================================================
# Outcome 4: Livelihoods, poverty and inequality
# =============================================================================

# Years of schooling benchmark
SCHOOLING_BENCHMARK <- 12

# Net migration rate: no % change if the baseline rate is smaller than this
# (per 1,000 people) or the sign changes, as the % would be meaningless
MIN_BASELINE_RATE <- 0.5


# Share of employment, shown as "1 in N" (p1: agriculture, p3: agrifood systems)
one_in_n_block <- function(ctx, uid) {
  add_one_in_n(simple_block(ctx, uid, unit_label = "%", digits = 1, trend = TRUE, compare = TRUE))
}
o4_p1 <- function(ctx) one_in_n_block(ctx, "715")
o4_p3 <- function(ctx) one_in_n_block(ctx, "718")

# p2: Women employed in agriculture, compared with men: (F - M) / M
o4_p2 <- function(ctx) {
  female <- get_series(ctx$data$country, "711")
  male   <- get_series(ctx$data$country, "710")
  if (nrow(female) == 0) return(block_no_data())

  m <- summarise_series(female)
  men <- male$value[male$year == m$latest_year]
  men <- if (length(men) == 1) men else NA_real_
  diff <- if (!is.na(men) && men > 0) (m$latest_value - men) / men * 100 else NA_real_

  s <- block_status(m$status, if (is.na(diff)) "comparison with men" else character())
  new_block(
    s$status, s$note,
    values = list(female = m$latest_value, male = men, diff_than_men_pct = diff),
    display = list(
      value = fmt_num(m$latest_value, if (isTRUE(m$latest_value < 10)) 1 else 0),
      unit = "thousand", year = as.character(m$latest_year),
      compare_men = if (is.na(diff)) NA_character_ else
        sprintf("%s%% %s than men", fmt_num(abs(diff), 1), if (diff > 0) "more" else "less")),
    latest_year = m$latest_year, unit = m$unit, source = m$source, flag = m$flag
  )
}

# p4: Mean years of schooling, total and by sex
o4_p4 <- function(ctx) {
  uids <- c("Total" = "720", "Females" = "721", "Males" = "722")
  school <- imap(uids, \(u, name) get_series(ctx$data$country, u) |>
                transmute(year, sex = name, value, unit, source)) |>
    list_rbind() |>
    filter(!is.na(value))
  if (nrow(school) == 0) return(block_no_data())

  # Latest year with all three; if there is none, the latest year with any
  per_year <- count(school, year)
  full <- per_year$year[per_year$n == length(uids)]
  latest <- if (length(full) > 0) max(full) else max(school$year)
  now <- filter(school, year == latest)

  total <- now$value[now$sex == "Total"]
  total <- if (length(total) == 1) total else NA_real_
  s <- block_status("ok", setdiff(names(uids), now$sex))

  new_block(
    s$status, s$note,
    values = list(
      by_sex = select(now, sex, value, year),
      total = total, benchmark = SCHOOLING_BENCHMARK,
      below_benchmark = if (is.na(total)) NA else total < SCHOOLING_BENCHMARK),
    display = list(
      by_sex = transmute(now, sex, value = fmt_num(value, 1)),
      unit = "years", year = as.character(latest),
      benchmark_word = if (is.na(total)) NA_character_ else
        if (total < SCHOOLING_BENCHMARK) "below" else "at or above"),
    latest_year = latest, unit = "years", source = now$source[1]
  )
}

# p5: Crude net migration rate per 1,000 people = net migration / population
o4_p5 <- function(ctx) {
  migration  <- get_series(ctx$data$country, "726")
  population <- get_series(ctx$data$country, "N0003")

  rate <- inner_join(migration, select(population, year, pop = value), by = "year") |>
    mutate(value = value / pop * 1000) |>
    select(all_of(names(empty_series)))
  if (nrow(rate) == 0) return(block_no_data())

  m <- summarise_series(rate)
  change_abs <- m$latest_value - m$baseline_value
  if (!is.na(m$change_pct) &&
      (abs(m$baseline_value) < MIN_BASELINE_RATE || sign(m$baseline_value) != sign(m$latest_value))) {
    m$change_pct <- NA_real_
  }
  s <- block_status("ok", if (is.na(m$change_pct)) "% change" else character(),
                    "Computed as net migration (726) / population (N0003) x 1000")
  new_block(
    s$status, s$note,
    values = list(latest_value = m$latest_value, change_pct = m$change_pct,
                  change_abs = change_abs, time_series = m$series),
    display = list(
      value = fmt_num(abs(m$latest_value), 1), unit = "per 1,000 people",
      year = as.character(m$latest_year),
      flow = if (m$latest_value >= 0) "entered the country than left it" else "left the country than entered it",
      change = fmt_change(m$change_pct), direction = direction(m$change_pct),
      since = as.character(m$baseline_year)),
    latest_year = m$latest_year, baseline_year = m$baseline_year,
    unit = "per 1000", source = m$source
  )
}

# p6: Poverty headcount, main line USD 3.0 a day (2021 PPP), plus 4.2 and 8.3
o4_p6 <- function(ctx) {
  b <- simple_block(ctx, "733", unit_label = "%", digits = 1)
  if (b$status == "no_data") return(b)

  lines <- c("USD 3.0" = "733", "USD 4.2" = "734", "USD 8.3" = "735")
  b$values$by_line <- imap(lines, function(u, name) {
    m <- metric(ctx, u)
    tibble(line = name, value = m$latest_value, year = m$latest_year)
  }) |> list_rbind()
  b$display$line <- "USD 3.0 a day (2021 PPP)"
  b
}

# p7: Gini index: up to 30 low, 30-50 moderate, above 50 high
o4_p7 <- function(ctx) {
  b <- simple_block(ctx, "740", unit_label = "", digits = 1)
  if (b$status != "ok") return(b)

  level <- as.character(cut(b$values$latest_value, c(-Inf, 30, 50, Inf),
                            labels = c("low", "moderate", "high")))
  b$values$inequality_level <- level
  b$display$inequality_level <- level
  b
}

# p8: Social protection coverage
o4_p8 <- function(ctx) {
  block_not_available(paste(
    "No coverage of all social protection and labour in the platform",
    "(only adequacy of benefits and labour market programme coverage)."
  ))
}

outcome4_blocks <- list(
  p1 = o4_p1, p2 = o4_p2, p3 = o4_p3, p4 = o4_p4,
  p5 = o4_p5, p6 = o4_p6, p7 = o4_p7, p8 = o4_p8
)

# Sub-indicators (afs_uid) of each block, see outcome1_uids
outcome4_uids <- list(
  p1 = c(`agriculture employment` = "715"),
  p2 = c(`agriculture employment` = "710", "711"),
  p3 = c(`agrifood systems employment` = "718"),
  p4 = c("720", "721", "722"),
  p5 = c(`net migration` = "726", population = "N0003"),
  p6 = c("733", "734", "735"),
  p7 = "740"
)
