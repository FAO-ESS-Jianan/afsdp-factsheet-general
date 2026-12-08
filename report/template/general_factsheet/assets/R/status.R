# =============================================================================
# Status management: what the report shows for each block
# =============================================================================
#
# Every block of data/2_processed/db-general_factsheet-countries.rds has a
# status (see R/2-transform/utils.R):
#   ok, partial, threshold  -> the block is drawn; a missing part shows "n/a"
#   no_data                 -> "No data available for <country>"
#   not_available           -> "Not available in the AFS Data Platform yet"
#   error                   -> "Could not be computed"
# A block that fails while being drawn is shown as "error"; the report is
# still rendered.
#
# With params$show_status = true each block also gets a small badge with its
# status and note, for checking a report before it is published.

`%||%` <- function(a, b) if (is.null(a)) b else a

NA_HTML <- '<span class="na-value">n/a</span>'

#' TRUE if the block can be drawn
is_shown <- function(b) !is.null(b) && isTRUE(b$status %in% c("ok", "partial", "threshold"))

#' TRUE if the block has a numeric main value (a threshold such as "<2.5" has not)
has_number <- function(b) !is.null(b) && isTRUE(b$status %in% c("ok", "partial"))

#' Display text, or "n/a" when it is missing
txt <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[1]) || identical(x[1], "n/a")) NA_HTML else x[1]
}

#' TRUE if a number is there
has_val <- function(x) !is.null(x) && length(x) == 1 && !is.na(x)

status_message <- function(status) {
  switch(status,
    no_data       = sprintf("No data available for %s.", COUNTRY_NAME),
    not_available = "Not available in the AFS Data Platform yet.",
    error         = "This indicator could not be computed.",
    sprintf("No data available for %s.", COUNTRY_NAME)
  )
}

#' Card shown instead of a block that cannot be drawn
status_card <- function(b, title) {
  status <- if (is.null(b)) "no_data" else b$status
  sprintf(
    '<div class="placeholder-card placeholder-card--%1$s" data-status="%1$s"><strong>%2$s</strong><br>%3$s</div>',
    status, title, status_message(status)
  )
}

html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

#' Status badge, only when params$show_status is true
status_badge <- function(b) {
  if (!isTRUE(SHOW_STATUS) || is.null(b)) return("")
  note <- if (is.null(b$note) || is.na(b$note)) "" else paste0(": ", html_escape(b$note))
  sprintf('<div class="status-badge status-badge--%s">%s%s</div>', b$status, b$status, note)
}

#' Draw a block, or its status card
#' @param render function(b) returning the HTML of the block
show_block <- function(b, title, render) {
  html <- if (is_shown(b)) {
    tryCatch(render(b), error = function(e) {
      status_card(list(status = "error"), title)
    })
  } else {
    status_card(b, title)
  }
  paste0(html, status_badge(b))
}

#' Short inline text for a part of a block that has no data
status_inline <- function(b) {
  status <- if (is.null(b)) "no_data" else b$status
  sprintf('<span class="status-inline">%s</span>',
          if (status == "not_available") "not available" else "no data")
}


# ---- Comparisons with World and sub-region ----------------------------------

#' Value of a comparison area ("n/a" if missing)
cmp_value <- function(cmp) {
  if (is.null(cmp) || !cmp$status %in% c("ok", "threshold")) return(NA_HTML)
  txt(cmp$display$value)
}

#' Area name of a comparison
cmp_area <- function(cmp, default = "Region") {
  n <- cmp$area_name %||% NA
  if (is.na(n)) default else n
}

#' "<strong>2.10x</strong> less than World" (direction from the data)
cmp_times <- function(cmp) {
  area <- cmp_area(cmp)
  r <- cmp$ratio %||% NA
  if (!has_val(r) || r <= 0) return(sprintf("%s: %s", area, NA_HTML))
  if (round(r, 2) == 1) return(sprintf("about the same as %s", area))
  sprintf("<strong>%sx</strong> %s than %s",
          fmt_num(max(r, 1 / r), 2), if (r > 1) "more" else "less", area)
}


# ---- Changes ------------------------------------------------------------------

#' Arrow and percentage of a change, "n/a" if missing
change_html <- function(change_pct, digits = 1) {
  if (!has_val(change_pct)) return(NA_HTML)
  up <- change_pct >= 0
  sprintf('<span class="%s">%s</span><strong>%s%%</strong>',
          if (up) "arrow-up" else "arrow-down",
          if (up) ARROW_UP_SVG else ARROW_DOWN_SVG,
          fmt_num(abs(change_pct), digits))
}
