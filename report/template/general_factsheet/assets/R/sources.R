# =============================================================================
# Source lines ("Source: ...") and page footers, from input/factsheet_sources.csv
# =============================================================================
#
# Columns of the CSV
#   afs_source_code  source code of the data (the `source` of a block, e.g.
#                    faostat_qv). Empty is allowed on a row that has a block.
#   block            optional. A block of the data (outcome1.p1, outcome2.p6,
#                    ...) or a group used by the report (outcomeC.profile,
#                    outcome3.p6_7.chart). Empty = default row of the code.
#   source_note      text printed after "Source: " under the block.
#   reference        text listed under "Sources." in the page footer.
#
# How a block finds its row
#   1. the row with the same block, if its afs_source_code is empty or the
#      same as the block's source (so a block whose data moves to another
#      source falls back to step 2);
#   2. otherwise the default row of its afs_source_code (block empty).
#   The footer reference is the one of the row found, or of the default row
#   of the code when that is empty.
#
# Placeholders in source_note
#   {year}        latest year of the block
#   {baseline}    baseline year of the block
#   {country}     country name
#   {sub_region}  sub-region name (comparisons)
#   A placeholder with no value is dropped with the "to"/"and"/"," around it.

load_sources <- function(file) {
  if (!file.exists(file)) stop(file, " not found.")
  s <- utils::read.csv(file, colClasses = "character", na.strings = c("", "NA"),
                       encoding = "UTF-8", check.names = FALSE, strip.white = TRUE)
  need <- c("afs_source_code", "block", "source_note")
  miss <- setdiff(need, names(s))
  if (length(miss) > 0) stop(file, ": missing column(s) ", paste(miss, collapse = ", "))
  if (!"reference" %in% names(s)) s$reference <- NA_character_
  s
}

# Block from its path: "outcome1.p3.1" -> file_dat$outcome1$p3.1
get_block <- function(path) {
  parts <- strsplit(path, ".", fixed = TRUE)[[1]]
  out <- file_dat[[parts[1]]]
  if (is.null(out) || length(parts) < 2) return(NULL)
  out[[paste(parts[-1], collapse = ".")]]
}

# First non-missing value of a field, searched in nested lists / data frames
find_first <- function(x, name) {
  if (is.null(x)) return(NULL)
  if (is.list(x)) {
    v <- x[[name]]
    if (!is.null(v) && !is.list(v)) {
      v <- v[!is.na(v)]
      if (length(v) > 0) return(as.character(v[1]))
    }
    for (el in x) {
      if (is.list(el)) {
        r <- find_first(el, name)
        if (!is.null(r)) return(r)
      }
    }
  }
  NULL
}

block_years <- function(b) {
  if (is.null(b)) return(list(year = NA, baseline = NA))
  year <- b$years$latest
  if (!has_val(year)) year <- find_first(b$display, "year") %||% NA
  base <- b$years$baseline
  if (!has_val(base)) {
    base <- find_first(b$display, "since") %||%
      find_first(b$values, "baseline_year") %||% NA
  }
  list(year = year, baseline = base)
}

fill_note <- function(note, year = NA, baseline = NA) {
  sub_region <- file_dat$meta$sub_region$name
  if (!has_val(sub_region)) sub_region <- "the sub-region"
  note <- gsub("{country}", REPORT_COUNTRY_NAME, note, fixed = TRUE)
  note <- gsub("{sub_region}", sub_region, note, fixed = TRUE)
  if (has_val(baseline)) {
    note <- gsub("{baseline}", baseline, note, fixed = TRUE)
  } else {
    note <- gsub("\\{baseline\\}\\s+(to|and)\\s+", "", note)
    note <- gsub(",?\\s*\\{baseline\\}", "", note)
  }
  if (has_val(year)) {
    note <- gsub("{year}", year, note, fixed = TRUE)
  } else {
    note <- gsub("(,|\\s+to|\\s+and)?\\s*\\{year\\}", "", note)
  }
  note <- gsub("\\s+([,;.])", "\\1", note)
  trimws(gsub(",\\s*$", "", note))
}

# Row of the CSV for a key (block path or group) and/or a source code
source_row <- function(key, code = NA) {
  s <- SOURCES
  if (!is.null(key) && !is.na(key)) {
    r <- s[!is.na(s$block) & s$block == key, , drop = FALSE]
    if (nrow(r) > 0) {
      ok <- is.na(r$afs_source_code) | is.na(code) | r$afs_source_code == code
      if (any(ok)) return(r[which(ok)[1], , drop = FALSE])
    }
  }
  if (!is.na(code)) {
    r <- s[is.na(s$block) & !is.na(s$afs_source_code) & s$afs_source_code == code, , drop = FALSE]
    if (nrow(r) > 0) return(r[1, , drop = FALSE])
  }
  NULL
}

row_reference <- function(r) {
  ref <- r$reference
  if (is.na(ref) && !is.na(r$afs_source_code)) {
    d <- source_row(NULL, r$afs_source_code)
    if (!is.null(d)) ref <- d$reference
  }
  ref
}

# References collected for the footer of the current page
.page_refs <- new.env()
.page_refs$items <- character()

add_reference <- function(ref) {
  if (!is.na(ref)) .page_refs$items <- unique(c(.page_refs$items, ref))
}

#' "Source: ..." line for one or more blocks
#' @param ... block paths, e.g. "outcome2.p6", "outcome2.p8"
#' @param key a group row of the CSV that replaces the rows of the blocks
#' @param year,baseline override the years taken from the blocks
src <- function(..., key = NULL, year = NULL, baseline = NULL) {
  paths <- c(...)
  blocks <- lapply(paths, get_block)
  shown <- vapply(blocks, is_shown, logical(1))
  # Years come from the blocks that are drawn (all of them if none is)
  use <- if (any(shown)) which(shown) else seq_along(blocks)

  rows <- list()
  if (!is.null(key)) {
    code <- if (length(use) > 0) blocks[[use[1]]]$source %||% NA else NA
    r <- source_row(key, code)
    if (!is.null(r)) {
      yrs <- if (length(use) > 0) block_years(blocks[[use[1]]]) else list(year = NA, baseline = NA)
      rows <- list(list(r = r, year = year %||% yrs$year, baseline = baseline %||% yrs$baseline))
    }
  }
  if (length(rows) == 0) {
    for (i in use) {
      b <- blocks[[i]]
      r <- source_row(paths[i], b$source %||% NA)
      if (is.null(r)) next
      yrs <- block_years(b)
      rows[[length(rows) + 1]] <- list(r = r, year = year %||% yrs$year, baseline = baseline %||% yrs$baseline)
    }
  }
  if (length(rows) == 0) return("")

  notes <- unique(vapply(rows, function(x) fill_note(x$r$source_note, x$year, x$baseline), character(1)))
  for (x in rows) add_reference(row_reference(x$r))
  sprintf('<div class="src">Source: %s</div>', paste(notes, collapse = "; "))
}

#' Footer of a page: references used on it + notes; resets the list
page_footer <- function(notes = NULL, side = "L") {
  refs <- .page_refs$items
  .page_refs$items <- character()
  generated <- file_dat$meta$generated_on
  generated <- if (is.null(generated) || is.na(generated)) "" else
    sprintf(" Data from the AFS Data Platform, prepared on %s.", format(as.Date(generated), "%d %B %Y"))
  sources <- paste0(
    paste(refs, collapse = " "),
    " Indicator definitions follow the SCOPE Agrifood Systems Performance Assessment framework.",
    generated
  )
  sprintf(
    '<div class="ft pad%s"><div class="ftrule"></div><p><b>Sources.</b> %s</p>%s</div>',
    side, trimws(sources),
    if (is.null(notes) || notes == "") "" else sprintf("<p><b>Notes.</b> %s</p>", notes)
  )
}
