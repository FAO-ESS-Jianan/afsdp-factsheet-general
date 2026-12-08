# =============================================================================
# Outcome 2: Food, nutrition and health
# =============================================================================

# SDG target for children under 5 (percent): below it, show "TARGET MET"
CHILD_TARGET <- 3


# p1: Moderate or severe food insecurity, total ("1 in N people")
o2_p1 <- function(ctx) {
  add_one_in_n(simple_block(ctx, "130", unit_label = "%", digits = 1, trend = TRUE, compare = TRUE))
}

# p2_3: Food insecurity of men and women
o2_p2_3 <- function(ctx) {
  m <- list(male = metric(ctx, "131"), female = metric(ctx, "132"))
  s <- parts_status(map(m, "status"))
  if (s$status == "no_data") return(block_no_data())

  new_block(
    s$status, s$note,
    values = map(m, \(x) list(
      status = x$status, latest_value = x$latest_value, change_pct = x$change_pct,
      latest_year = x$latest_year, baseline_year = x$baseline_year)),
    display = map(m, \(x) list(
      value = fmt_latest(x, 1), unit = "%", year = as.character(x$latest_year),
      change = fmt_change(x$change_pct), direction = direction(x$change_pct),
      since = as.character(x$baseline_year))),
    latest_year = max(map_int(m, "latest_year"), na.rm = TRUE),
    unit = "%", source = "faostat_sdgb"
  )
}

# p4: Number of moderately or severely food insecure people (thousands in data)
o2_p4 <- function(ctx) {
  simple_block(ctx, "139", unit_label = "million people", digits = 2, scale = 1000)
}

# p5: Food supply composition (top 5 food groups)
o2_p5 <- function(ctx) {
  block_not_available(paste(
    "The platform only has total energy supply (171) and fish (341).",
    "The food supply series by product (650-657, 919) are empty in the download."
  ))
}

# p6: Cost of a healthy diet
o2_p6 <- function(ctx) {
  simple_block(ctx, "658", unit_label = "USD PPP per person per day", digits = 2)
}

# p7: Prevalence of undernourishment (can be published as "<2.5")
o2_p7 <- function(ctx) {
  simple_block(ctx, "128", unit_label = "%", digits = 1)
}

# p8: Unaffordability of a healthy diet: share and (estimated) number of people
o2_p8 <- function(ctx) {
  share <- metric(ctx, "659")
  if (share$status == "no_data") return(block_no_data())

  # Number of people = prevalence x population of the same year
  pop <- get_series(ctx$data$country, "N0003")
  pop <- pop$value[pop$year == share$latest_year]
  millions <- if (length(pop) == 1) share$latest_value / 100 * pop / 1e6 else NA_real_

  s <- block_status(share$status,
                    if (is.na(millions)) "number of people" else character(),
                    "Number of people is an estimate: prevalence x population")
  new_block(
    s$status, s$note,
    values = list(prevalence = share$latest_value, number_million = millions,
                  number_is_estimate = TRUE),
    display = list(prevalence = fmt_latest(share, 1), prevalence_unit = "%",
                   number = fmt_num(millions, 1), number_unit = "million people",
                   year = as.character(share$latest_year)),
    latest_year = share$latest_year, unit = share$unit,
    source = share$source, flag = share$flag
  )
}

# p9: Adult obesity
o2_p9 <- function(ctx) {
  simple_block(ctx, "147", unit_label = "%", digits = 1, compare = TRUE)
}

# p10: Anaemia among women aged 15-49
o2_p10 <- function(ctx) {
  simple_block(ctx, "145", unit_label = "%", digits = 1, compare = TRUE)
}

# p11-p13: Children under 5, with the "TARGET MET" rule
child_block <- function(ctx, uid) {
  b <- simple_block(ctx, uid, unit_label = "%", digits = 1)
  if (b$status != "ok") return(b)

  met <- b$values$latest_value < CHILD_TARGET
  b$values$sdg_target <- CHILD_TARGET
  b$values$target_met <- met
  b$display$headline  <- if (met) "TARGET MET" else paste0(b$display$value, "%")
  b
}
o2_p11 <- function(ctx) child_block(ctx, "143")  # wasting
o2_p12 <- function(ctx) child_block(ctx, "144")  # overweight
o2_p13 <- function(ctx) child_block(ctx, "142")  # stunting

outcome2_blocks <- list(
  p1 = o2_p1, p2_3 = o2_p2_3, p4 = o2_p4, p5 = o2_p5, p6 = o2_p6, p7 = o2_p7,
  p8 = o2_p8, p9 = o2_p9, p10 = o2_p10, p11 = o2_p11, p12 = o2_p12, p13 = o2_p13
)

# Sub-indicators (afs_uid) of each block, see outcome1_uids
outcome2_uids <- list(
  p1   = "130",
  p2_3 = c("131", "132"),
  p4   = "139",
  p6   = c(cost = "658"),
  p7   = "128",
  p8   = c(unaffordability = "659", population = "N0003"),
  p9   = "147",
  p10  = "145",
  p11  = c(`wasting and overweight` = "143"),
  p12  = c(`wasting and overweight` = "144"),
  p13  = c(stunting = "142")
)
