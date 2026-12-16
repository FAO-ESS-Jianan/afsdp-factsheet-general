# =============================================================================
# Status management: what the report shows for each block
# =============================================================================
#
# Every block of data/2_processed/db-general_factsheet-countries.rds has a
# status (see R/2-transform/utils.R):
#   ok, partial, threshold  -> the block is drawn; a missing part shows "n/a"
#   no_data                 -> "No data available for <country>"
#   not_available           -> "Not available in the AFS Data Platform yet"
#   no_uid                  -> "No afs_uid given: please replace the indicator"
#                              (the design asks for an indicator that is not in
#                              the platform)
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
    no_uid        = "No afs_uid given: please replace the indicator.",
    error         = "This indicator could not be computed.",
    sprintf("No data available for %s.", COUNTRY_NAME)
  )
}

#' Dashed box shown instead of a block that cannot be drawn
#' @param height min-height in mm: the height of the block when it has data,
#'   so that the page keeps its layout
status_card <- function(b, title, height = NULL) {
  status <- if (is.null(b)) "no_data" else b$status
  style <- if (is.null(height)) "" else sprintf(' style="min-height:%smm"', height)
  sprintf(
    '<div class="absent" data-status="%1$s"%4$s><b>%2$s</b>%3$s</div>',
    status, title, status_message(status), style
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
#' @param height min-height (mm) of the status card, see status_card()
show_block <- function(b, title, render, height = NULL) {
  html <- if (is_shown(b)) {
    tryCatch(render(b), error = function(e) {
      status_card(list(status = "error"), title, height)
    })
  } else {
    status_card(b, title, height)
  }
  paste0(html, status_badge(b))
}

#' Short inline text for a part of a block that has no data
status_inline <- function(b) {
  status <- if (is.null(b)) "no_data" else b$status
  sprintf('<span class="status-inline">%s</span>',
          switch(status, not_available = "not available", no_uid = "no afs_uid: replace the indicator", "no data"))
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

#' '<div class="mult">3.29x <span>less than World</span></div>' (direction from the data)
cmp_times <- function(cmp) {
  area <- cmp_area(cmp)
  r <- cmp$ratio %||% NA
  if (!has_val(r) || r <= 0) return(sprintf('<div class="mult">%s <span>%s</span></div>', NA_HTML, area))
  if (round(r, 2) == 1) return(sprintf('<div class="mult">&asymp; <span>about the same as %s</span></div>', area))
  sprintf('<div class="mult">%sx <span>%s than %s</span></div>',
          fmt_num(max(r, 1 / r), 2), if (r > 1) "more" else "less", area)
}

#' "Latin America and the Caribbean <b>5.4%</b> &middot; World <b>17.6%</b>"
cmp_line <- function(b, unit = "%") {
  parts <- c()
  for (k in c("sub_region", "world")) {
    cmp <- b$compare[[k]]
    if (is.null(cmp)) next
    v <- cmp_value(cmp)
    parts <- c(parts, sprintf("%s <b>%s%s</b>", cmp_area(cmp, if (k == "world") "World" else "Region"),
                              v, if (identical(v, NA_HTML)) "" else unit))
  }
  paste(parts, collapse = " &middot; ")
}
