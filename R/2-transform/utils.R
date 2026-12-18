# =============================================================================
# Shared helpers for the transform step (sourced by R/2-Transform-country.R)
# =============================================================================
#
# Every block returned to the report has the same fields:
#   status    "ok"            all values are there
#             "partial"       main value is there, something else is missing
#             "threshold"     only a text value such as "<2.5" is published
#             "no_data"       the platform has the indicator, not this country
#             "not_available" the platform does not have the indicator, or the block is
#                             not computed for now (see note)
#             "no_uid"        the design asks for an indicator that has no
#                             afs_uid: the report asks to replace it
#                             (block_no_uid(); also used for a part of a block)
#             "error"         the computation failed (see note)
#   note      why the status is not "ok" (or a remark on how it was computed)
#   values    raw numbers and time series (for charts and rules)
#   display   formatted text, ready for the report
#   years     latest and baseline year
#   unit, source, flag   of the underlying series
#   compare   world and sub_region, each with its own status
#   uid       sub-indicators (afs_uid) of the block
#   links     indicators of the block with their AFS Data Platform url
#             (added by R/2-Transform-country.R, see R/2-transform/links.R)
#
# Changes (change_pct, diff_pct) are always percentages: 12.3 means +12.3%.


# ---- Formatting -------------------------------------------------------------

#' Number with thousands separator; NA stays NA
fmt_num <- function(x, digits = 1) {
  out <- formatC(round(x, digits) + 0, format = "f", digits = digits, big.mark = ",")
  out[is.na(x)] <- NA_character_
  out
}

#' Percentage change with sign: "+12.3%", "-4.0%"
fmt_change <- function(x, digits = 1) {
  out <- paste0(ifelse(round(x, digits) > 0, "+", ""), fmt_num(x, digits), "%")
  out[is.na(x)] <- NA_character_
  out
}

#' "up", "down" or "flat" (for arrows and wording)
direction <- function(x) {
  if (length(x) != 1 || is.na(x)) return(NA_character_)
  if (x > 0) "up" else if (x < 0) "down" else "flat"
}

#' 1 -> "1st", 22 -> "22nd"
ordinal <- function(n) {
  n <- as.integer(round(n))
  suffix <- ifelse(n %% 100 %in% 11:13, "th",
                   c("th", "st", "nd", "rd", rep("th", 6))[n %% 10 + 1])
  out <- paste0(n, suffix)
  out[is.na(n)] <- NA_character_
  out
}

#' Whole-number change with sign: "+10%", "-3%", "0%" (Outcome 1)
fmt_change0 <- function(x) {
  r <- round(x) + 0
  out <- paste0(ifelse(r > 0, "+", ""), fmt_num(r, 0), "%")
  out[is.na(x)] <- NA_character_
  out
}

#' Rule R3: "up" above +2%, "down" below -2%, else "stable" (unrounded value)
STABLE_BAND <- 2
trend_class <- function(x) {
  out <- ifelse(x > STABLE_BAND, "up", ifelse(x < -STABLE_BAND, "down", "stable"))
  out[is.na(x)] <- NA_character_
  out
}

#' Yield: one decimal below 100, none from 100
fmt_yield <- function(x) {
  out <- ifelse(abs(x) < 100, fmt_num(x, 1), fmt_num(x, 0))
  out[is.na(x)] <- NA_character_
  out
}

#' Unit for a quantity, chosen from its size so that small countries do not
#' show "0.0 billion": the largest of billion, million and thousand that keeps
#' the value at 1 or more, else the plain unit.
#' @param x      the value as stored (NA: the largest step is used)
#' @param unit   the plain unit, e.g. "Int$", "tonnes", "m&sup3;"
#' @param stored size of one stored unit (1000 for data in 1000 Int$)
#' @param steps  the steps allowed, largest first
#' @return list(scale, label): stored value / scale = shown value
auto_unit <- function(x, unit, stored = 1, steps = c(billion = 1e9, million = 1e6, thousand = 1e3)) {
  steps <- c(steps, setNames(1, ""))
  real <- abs(x) * stored
  k <- if (is.na(real)) 1 else which(real >= steps)[1]
  if (is.na(k)) k <- length(steps)
  list(scale = steps[[k]] / stored, label = trimws(paste(names(steps)[k], unit)), plain = k == length(steps))
}

#' Threshold text ("<100") divided by `scale`: "<0.1"
scale_threshold <- function(text, scale = 1, digits = 1) {
  number <- suppressWarnings(as.numeric(str_remove_all(text, "[<>,\\s]")))
  if (is.na(number)) return(text)
  paste0(str_extract(text, "^[<>]"), fmt_num(number / scale, digits))
}


# ---- Reading series ---------------------------------------------------------

empty_series <- tibble(
  year = integer(), value = numeric(), text = character(), unit = character(),
  source = character(), flag = character(), period = character()
)

#' One sub-indicator of one area, sorted by year
#' @param data  list of tibbles named by afs_uid (one area), may be NULL
get_series <- function(data, uid) {
  s <- data[[uid]]
  if (is.null(s)) return(empty_series)
  if (anyDuplicated(s$year)) stop("Several rows per year for afs_uid ", uid)
  arrange(s, year)
}

#' Annual mean of a monthly series; years with fewer than 12 months are dropped
get_annual_from_monthly <- function(data, uid) {
  s <- data[[uid]]
  if (is.null(s)) return(empty_series)
  s |>
    summarise(
      n_months = n_distinct(period), value = mean(value),
      unit = first(unit), source = first(source), flag = first(flag),
      .by = year
    ) |>
    filter(n_months == 12) |>
    mutate(text = as.character(value), period = NA_character_) |>
    select(all_of(names(empty_series))) |>
    arrange(year)
}

#' Latest value, baseline (earliest year) and change of a series
summarise_series <- function(s) {
  if (nrow(s) == 0) {
    return(list(
      status = "no_data",
      latest_year = NA_integer_, latest_value = NA_real_, latest_text = NA_character_,
      baseline_year = NA_integer_, baseline_value = NA_real_, change_pct = NA_real_,
      series = tibble(year = integer(), value = numeric()),
      unit = NA_character_, source = NA_character_, flag = NA_character_
    ))
  }

  latest   <- slice_tail(s, n = 1)
  numbers  <- filter(s, !is.na(value))
  baseline <- slice_head(numbers, n = 1)

  has_change <- !is.na(latest$value) && nrow(numbers) >= 2 &&
    baseline$year < latest$year && baseline$value != 0

  list(
    status         = if (is.na(latest$value)) "threshold" else "ok",
    latest_year    = latest$year,
    latest_value   = latest$value,
    latest_text    = if (is.na(latest$value)) latest$text else NA_character_,
    baseline_year  = if (has_change) baseline$year else NA_integer_,
    baseline_value = if (has_change) baseline$value else NA_real_,
    # abs(): the sign shows the direction also for series that can be negative
    change_pct     = if (has_change) (latest$value - baseline$value) / abs(baseline$value) * 100 else NA_real_,
    series         = select(numbers, year, value),
    unit           = latest$unit,
    source         = latest$source,
    flag           = latest$flag
  )
}

#' Value of a series in one year (NA if missing)
value_in <- function(s, y) {
  v <- s$value[s$year == y & !is.na(s$value)]
  if (length(v) == 0) NA_real_ else v[1]
}

#' Last non-missing row of a series (unit, source, flag of the block)
last_row <- function(s) slice_tail(filter(s, !is.na(value)), n = 1)

#' Block with the latest value and the series from BASELINE_YEAR (trend line),
#' and the change since BASELINE_YEAR (Outcome 1 KPI cards, trend lines of
#' Outcome 2)
#' @param s      series (year, value, unit, source, flag)
#' @param scale  stored value / scale = shown value
#' @param change FALSE when the page shows no change: a missing baseline value
#'               then does not make the block "partial"
trend_block <- function(s, scale = 1, digits = 1, unit_label = NA_character_,
                        remark = NA_character_, change = TRUE) {
  s <- filter(s, !is.na(value))
  if (nrow(s) == 0) return(block_no_data())
  m <- change_since_base(s)
  obs <- last_row(s)
  missing <- if (change && is.na(m$change_pct)) sprintf("value of %d", BASELINE_YEAR) else character()
  st <- block_status("ok", missing, remark)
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
    latest_year = m$latest_year,
    # without change: first year of the trend line (for the annex)
    baseline_year = if (change) m$baseline_year else as.integer(min(m$series$year)),
    unit = obs$unit, source = obs$source, flag = obs$flag
  )
}

#' summarise_series() of one sub-indicator of the country
metric <- function(ctx, uid) summarise_series(get_series(ctx$data$country, uid))

#' Rule R4: change from the fixed baseline year to the latest year (point to
#' point). NA when either year has no number.
BASELINE_YEAR <- 2015L
change_since_base <- function(s, base = BASELINE_YEAR) {
  s <- filter(s, !is.na(value))
  out <- list(latest_year = NA_integer_, latest_value = NA_real_,
              baseline_year = NA_integer_, baseline_value = NA_real_, change_pct = NA_real_,
              series = tibble(year = integer(), value = numeric()))
  if (nrow(s) == 0) return(out)
  s <- arrange(s, year)
  latest <- slice_tail(s, n = 1)
  out$latest_year  <- latest$year
  out$latest_value <- latest$value
  out$series       <- s |> filter(year >= base) |> select(year, value)
  b <- s[s$year == base, ]
  if (nrow(b) == 1 && base < latest$year && b$value != 0) {
    out$baseline_year  <- base
    out$baseline_value <- b$value
    out$change_pct     <- (latest$value - b$value) / abs(b$value) * 100
  }
  out
}

#' Formatted latest value of a metric (the threshold text if there is no number)
fmt_latest <- function(m, digits = 1, scale = 1) {
  if (m$status == "threshold") return(scale_threshold(m$latest_text, scale, digits))
  fmt_num(m$latest_value / scale, digits)
}


# ---- Comparison with World and sub-region -----------------------------------

#' Country value against one region, SAME year as the country value
compare_one <- function(ctx, uid, level, year, country_value, digits = 1) {
  area <- ctx$areas[[level]]
  out <- list(
    status = "no_data", area_code = area$code, area_name = area$name,
    year = year, value = NA_real_, text = NA_character_,
    ratio = NA_real_, diff_pct = NA_real_,
    display = list(value = NA_character_, times = NA_character_, percent = NA_character_)
  )
  if (is.na(year)) return(out)

  row <- get_series(ctx$data[[level]], uid)
  row <- row[row$year == year, ]
  if (nrow(row) == 0) return(out)

  if (is.na(row$value)) {
    out$status <- "threshold"
    out$text <- row$text
    out$display$value <- row$text
    return(out)
  }

  out$status <- "ok"
  out$value <- row$value
  out$display$value <- fmt_num(row$value, digits)

  if (!is.na(country_value) && row$value > 0 && country_value >= 0) {
    r <- country_value / row$value
    out$ratio <- r
    out$diff_pct <- (r - 1) * 100

    # "2.10x less than World" / "56.3% less than World"
    if (round(r, 2) == 1) {
      out$display$times <- out$display$percent <- paste("about the same as", area$name)
    } else {
      word <- if (r > 1) "more" else "less"
      if (r > 0) {
        out$display$times <- sprintf("%sx %s than %s", fmt_num(max(r, 1 / r), 2), word, area$name)
      }
      out$display$percent <- sprintf("%s%% %s than %s", fmt_num(abs(out$diff_pct), 1), word, area$name)
    }
  }
  out
}

#' Comparison of a metric with World and the sub-region of the country
compare_areas <- function(ctx, uid, m, digits = 1) {
  list(
    world      = compare_one(ctx, uid, "world",      m$latest_year, m$latest_value, digits),
    sub_region = compare_one(ctx, uid, "sub_region", m$latest_year, m$latest_value, digits)
  )
}


# ---- Reference region (whole factsheet) --------------------------------------

REGION_LEVELS <- c("sub_region", "region")

#' TRUE when the area has a published number for at least one sub-indicator
#' (in its year, when years are given: one year, or one per uid)
area_has_value <- function(data, uids, years = NULL) {
  if (is.null(data) || length(uids) == 0) return(FALSE)
  if (!is.null(years)) years <- rep_len(years, length(uids))
  any(vapply(seq_along(uids), function(i) {
    if (is.null(years)) any(!is.na(get_series(data, uids[i])$value))
    else !is.na(years[i]) && !is.na(value_in(get_series(data, uids[i]), years[i]))
  }, logical(1)))
}

#' Region compared with the country: the M49 sub-region (e.g. Latin America
#' and the Caribbean, Western Europe); when the sub-region has no published
#' value for the element, the M49 region (e.g. Americas, Europe). Regional
#' values are never computed: when neither has a value, there is no region
#' (NULL). Without uids, the first level the country belongs to.
#' @param uids  sub-indicators of the element
#' @param years year(s) of the country values (NULL: any year)
#' @return list(level, code, name) or NULL
compare_region <- function(ctx, uids = NULL, years = NULL) {
  for (level in REGION_LEVELS) {
    area <- ctx$areas[[level]]
    if (is.null(area) || is.na(area$code %||% NA)) next
    if (is.null(uids) || area_has_value(ctx$data[[level]], uids, years)) {
      return(c(list(level = level), area))
    }
  }
  NULL
}

#' Value of a region (default: compare_region() for this uid and year) for one
#' sub-indicator in one year, as published by the platform; NA when none
region_value <- function(ctx, uid, year, region = compare_region(ctx, uid, year)) {
  if (is.null(region) || is.na(year)) return(NA_real_)
  value_in(get_series(ctx$data[[region$level]], uid), year)
}

#' Position line (Outcome 2, rule R3): country, region and World on one line.
#' The scale runs from the lowest to the highest value, padded by `pad` of the
#' range at each end. Labels closer than `min_gap` (% of the line) are moved
#' apart symmetrically; markers keep their true position. Areas without a value
#' in the country's year are left off; with fewer than two values there is no
#' line (NULL).
#' @return tibble key, label, value, text, pos, label_pos (0-100)
position_line <- function(ctx, uid, year, country_value, digits = 1, suffix = "",
                          pad = 0.22, min_gap = 25) {
  if (is.na(year) || is.na(country_value)) return(NULL)
  region <- compare_region(ctx, uid, year)
  pts <- tibble(
    key   = c("country", "region", "world"),
    label = c(ctx$meta$name, region$name %||% NA_character_, ctx$areas$world$name %||% "World"),
    value = c(country_value,
              region_value(ctx, uid, year, region),
              value_in(get_series(ctx$data$world, uid), year))
  ) |> filter(!is.na(value))
  if (nrow(pts) < 2) return(NULL)

  lo <- min(pts$value); hi <- max(pts$value)
  span <- hi - lo
  if (span == 0) span <- max(abs(hi), 1)
  lo <- lo - pad * span; hi <- hi + pad * span
  pts$pos <- (pts$value - lo) / (hi - lo) * 100

  # labels: push neighbours apart until all gaps are at least min_gap
  lp <- pts$pos
  o <- order(lp)
  for (k in 1:20) {
    moved <- FALSE
    for (i in seq_along(o)[-1]) {
      a <- o[i - 1]; b <- o[i]
      gap <- lp[b] - lp[a]
      if (gap < min_gap) {
        d <- (min_gap - gap) / 2
        lp[a] <- lp[a] - d; lp[b] <- lp[b] + d
        moved <- TRUE
      }
    }
    if (!moved) break
  }
  shift <- max(0, 5 - min(lp)) - max(0, max(lp) - 95)
  pts$label_pos <- lp + shift
  pts$text <- paste0(fmt_num(pts$value, digits), suffix)
  pts
}


# ---- "1 in N" ---------------------------------------------------------------

#' Add "1 in N people" to a block holding a share in percent. Shares above about
#' two thirds would read "1 in 1": no N then, the report shows the percentage.
add_one_in_n <- function(b) {
  if (b$status %in% c("no_data", "threshold", "error")) return(b)
  share <- b$values$latest_value
  n <- if (share > 0) round(100 / share) else NA_real_
  if (isTRUE(n < 2)) n <- NA_real_
  b$values$one_in_n  <- n
  b$display$one_in_n <- fmt_num(n, 0)
  b
}


# ---- Building blocks --------------------------------------------------------

new_block <- function(status, note = NA_character_, values = list(), display = list(),
                      latest_year = NA_integer_, baseline_year = NA_integer_,
                      unit = NA_character_, source = NA_character_, flag = NA_character_,
                      compare = list()) {
  list(
    status = status, note = note, values = values, display = display,
    years = list(latest = latest_year, baseline = baseline_year),
    unit = unit, source = source, flag = flag, compare = compare
  )
}

block_no_data <- function(note = "No data for this country between 2015 and 2025") {
  new_block("no_data", note)
}
block_not_available <- function(note) new_block("not_available", note)

#' The design asks for an indicator that has no afs_uid in the platform: the
#' report says so, so that the indicator is replaced
#' @param what name of the missing indicator(s)
block_no_uid <- function(what) new_block("no_uid", paste("No afs_uid for:", paste(what, collapse = ", ")))

#' Status and note of a block from its main status and the missing parts
block_status <- function(main = "ok", missing = character(), remark = NA_character_) {
  status <- if (main == "ok" && length(missing) > 0) "partial" else main
  notes <- c(
    if (main == "threshold") "Value only published as a threshold",
    if (length(missing) > 0) paste("Missing:", paste(missing, collapse = ", ")),
    if (!is.na(remark)) remark
  )
  list(status = status, note = if (length(notes)) paste(notes, collapse = ". ") else NA_character_)
}

#' Add a remark to the note of a block (keeps what is there)
add_remark <- function(b, remark) {
  if (length(remark) == 0 || all(is.na(remark))) return(b)
  b$note <- paste(c(if (!is.na(b$note %||% NA)) b$note, remark), collapse = ". ")
  b
}

# Latest years before this one are called old in the note of the block
OLD_YEAR <- 2020L

#' Remarks added to every block after it is computed (R/2-Transform-country.R),
#' for the points a reader or a reviewer should know about:
#'   - the source flags the value U (low reliability)
#'   - the latest value is from before OLD_YEAR
check_block <- function(b) {
  if (!b$status %in% c("ok", "partial", "threshold")) return(b)
  if (any(b$flag %in% "U")) {
    b$values$low_reliability <- TRUE
    b <- add_remark(b, "Value flagged U (low reliability) by the source")
  }
  y <- suppressWarnings(as.integer(b$years$latest))
  if (length(y) == 1 && !is.na(y) && y < OLD_YEAR) {
    b <- add_remark(b, sprintf("Latest data from %d", y))
  }
  b
}

#' Status of a block made of several parts (named list of metric statuses)
parts_status <- function(parts, remark = NA_character_) {
  st <- unlist(parts)
  if (all(st == "no_data")) return(block_status("no_data", remark = remark))
  s <- block_status("ok", missing = names(st)[st == "no_data"], remark = remark)
  if (s$status == "ok" && any(st == "threshold")) s <- block_status("threshold", remark = remark)
  s
}

#' Standard block for a single sub-indicator
#' @param unit_label  unit as written in the report
#' @param trend       add change since the baseline year and the time series
#' @param compare     add World and sub-region comparison
simple_block <- function(ctx, uid, unit_label, digits = 1, scale = 1,
                         trend = FALSE, compare = FALSE, remark = NA_character_) {
  m <- metric(ctx, uid)
  if (m$status == "no_data") return(block_no_data())

  values  <- list(latest_value = m$latest_value, latest_text = m$latest_text)
  display <- list(value = fmt_latest(m, digits, scale), unit = unit_label,
                  year = as.character(m$latest_year))
  missing <- character()

  if (trend) {
    values$change_pct  <- m$change_pct
    values$time_series <- m$series
    display$change    <- fmt_change(m$change_pct)
    display$direction <- direction(m$change_pct)
    display$since     <- as.character(m$baseline_year)
    if (m$status == "ok" && is.na(m$change_pct)) missing <- c(missing, "change over time")
  }

  cmp <- list()
  if (compare) {
    cmp <- compare_areas(ctx, uid, m, digits)
    gone <- names(cmp)[map_chr(cmp, "status") == "no_data"]
    if (length(gone) > 0) missing <- c(missing, paste(gone, "comparison"))
  }

  s <- block_status(m$status, missing, remark)
  new_block(
    s$status, s$note, values, display,
    latest_year = m$latest_year,
    baseline_year = if (trend) m$baseline_year else NA_integer_,
    unit = m$unit, source = m$source, flag = m$flag, compare = cmp
  )
}
