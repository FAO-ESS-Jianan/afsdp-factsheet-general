# =============================================================================
# Source lines under the blocks, with links, and page footers
# =============================================================================
#
# input/factsheet_sources.csv, one row per afs_source_code:
#   afs_source_code  source code of the data, as in cfg_stage_tbl.csv
#   source_abbr      short name printed under the blocks ("FAOSTAT QV")
#   source_full      full reference listed under "Sources." in the page footer
#                    (plain text, no link)
#
# The links come with the data: every block has $links, one row per indicator
# (uid, themes, source, label, url), built by R/2-Transform-country.R (see
# R/2-transform/links.R). Under a block the line reads
#   Source: FAOSTAT QV, 2015-2024                one indicator: all of it is the link
#   Source: FAOSTAT QV, 2015-2024 (crops, livestock)
#                                                several: each label is a link

load_sources <- function(file) {
  if (!file.exists(file)) stop(file, " not found.")
  s <- utils::read.csv(file, colClasses = "character", na.strings = c("", "NA"),
                       encoding = "UTF-8", check.names = FALSE, strip.white = TRUE)
  miss <- setdiff(c("afs_source_code", "source_abbr", "source_full"), names(s))
  if (length(miss) > 0) stop(file, ": missing column(s) ", paste(miss, collapse = ", "))
  s
}

# Block from its path: "outcome1.b_crops" -> file_dat$outcome1$b_crops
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

#' Years of a block: latest and baseline (NA when missing)
block_years <- function(b) {
  if (is.null(b)) return(c())
  year <- b$years$latest
  if (!has_val(year)) year <- find_first(b$display, "year") %||% NA
  base <- b$years$baseline
  if (!has_val(base)) {
    base <- find_first(b$display, "since") %||% find_first(b$values, "baseline_year") %||% NA
  }
  y <- suppressWarnings(as.integer(c(base, year)))
  y[!is.na(y)]
}

#' "2015-2024", "2024" or "" from a set of years
year_label <- function(y) {
  if (length(y) == 0) return("")
  if (min(y) == max(y)) as.character(y[1]) else sprintf("%d&ndash;%d", min(y), max(y))
}

source_info <- function(code) {
  r <- SOURCES[!is.na(SOURCES$afs_source_code) & SOURCES$afs_source_code == code, , drop = FALSE]
  if (nrow(r) == 0) {
    warning("No row in factsheet_sources.csv for ", code)
    return(list(abbr = code, full = NA_character_))
  }
  list(abbr = r$source_abbr[1] %||% code, full = r$source_full[1])
}

# References collected for the footer of the current page
.page_refs <- new.env()
.page_refs$items <- character()

add_reference <- function(ref) {
  if (!is.na(ref)) .page_refs$items <- unique(c(.page_refs$items, ref))
}

#' "Source: ..." line for one or more blocks, one entry per source code
#' @param ... block paths, e.g. "outcome3.p4", "outcome3.p5"
#' @param year override the years taken from the blocks
src <- function(..., year = NULL) {
  paths <- c(...)
  blocks <- lapply(paths, get_block)
  shown <- vapply(blocks, is_shown, logical(1))
  # Years come from the blocks that are drawn (all of them if none is)
  use <- if (any(shown)) which(shown) else seq_along(blocks)

  links <- list()
  for (i in use) {
    l <- blocks[[i]]$links
    if (is.null(l) || nrow(l) == 0) next
    yrs <- if (!is.null(year) && !is.na(year)) as.integer(year) else block_years(blocks[[i]])
    l <- as.data.frame(l, stringsAsFactors = FALSE)
    links[[length(links) + 1]] <- data.frame(l, years = I(rep(list(yrs), nrow(l))))
  }
  if (length(links) == 0) return("")
  links <- do.call(rbind, links)

  items <- vapply(unique(links$source), function(code) {
    l <- links[links$source == code, , drop = FALSE]
    yl <- year_label(unlist(l$years))
    l <- l[!duplicated(l$themes), , drop = FALSE]
    info <- source_info(code)
    add_reference(info$full)
    text <- paste0(info$abbr, if (yl == "") "" else paste0(", ", yl))
    a <- function(url, label) sprintf('<a href="%s" target="_blank" rel="noopener">%s</a>', html_escape(url), label)
    if (nrow(l) == 1) return(a(l$url, text))
    # Label of each link: its short label, else the indicator name; a label
    # used twice gets the indicator name in brackets, so no two read the same
    labels <- ifelse(is.na(l$label), l$indicator, l$label)
    labels <- ifelse(is.na(labels), paste0("[", seq_len(nrow(l)), "]"), labels)
    labels <- ifelse(grepl("^[A-Z][a-z]", labels), paste0(tolower(substr(labels, 1, 1)), substring(labels, 2)), labels)
    dup <- duplicated(labels) | duplicated(labels, fromLast = TRUE)
    if (any(dup) && !is.null(l$indicator)) labels[dup] <- sprintf("%s [%s]", labels[dup], l$indicator[dup])
    labels <- html_escape(labels)
    sprintf("%s (%s)", text, paste(mapply(a, l$url, labels), collapse = ", "))
  }, character(1))
  sprintf('<div class="src">Source: %s</div>', paste(items, collapse = "; "))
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
