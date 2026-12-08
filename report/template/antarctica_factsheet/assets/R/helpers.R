# Component builders for the General Factsheet (A4 page layout of
# input/SCOPE_AFS_Factsheet_Chile _v2_publication_09_09_26 5.html).
# Each function returns an HTML string, emitted with cat_html() from a chunk
# with `results: asis`. Base R only.

# The sprintf() templates below are written multi-line for readability, so
# flatten_html() collapses them back to one line (pandoc reads 4+ leading
# spaces as a code block). The line is wrapped in a ```{=html} raw block so
# that pandoc passes it through as is (its HTML parser is confused by SVG
# children such as <circle .../>). Always emit HTML through cat_html().

flatten_html <- function(x) gsub("\\n[ \t]*", " ", x)

cat_html <- function(...) cat("\n```{=html}\n", flatten_html(paste0(...)), "\n```\n", sep = "")

fmt_num <- function(x, digits = 1) {
  out <- formatC(x, format = "f", digits = digits, big.mark = ",")
  out[is.na(x)] <- "n/a"
  out
}

# "8" -> "8th", "41" -> "41st" (11-13 are "th")
ordinal <- function(n) {
  n <- as.integer(round(n))
  suffix <- ifelse(
    n %% 100 %in% 11:13, "th",
    c("th", "st", "nd", "rd", "th", "th", "th", "th", "th", "th")[n %% 10 + 1]
  )
  paste0(n, suffix)
}


# ---- Icons ------------------------------------------------------------------
# PNG icons taken from the HTML template, in assets/icons/. They are embedded
# in the report by Quarto (embed-resources).

ICONS_DIR <- "assets/icons"

icon_img <- function(name, height = "8mm", class = "") {
  sprintf('<img class="ic %s" src="%s/%s" style="height:%s" alt="">', class, ICONS_DIR, name, height)
}

# Ranked products: medal 1, 2, 3 for the position of the product in the
# country (assets/icons/rank-1.svg ...). With show = FALSE (fishery) or after
# position 3, an empty slot of the same height keeps the rows aligned.
ranking_icon_html <- function(position, show = TRUE) {
  if (!show || is.na(position) || position > 3) return('<div class="ic-slot"></div>')
  icon_img(sprintf("rank-%d.svg", position), "8mm")
}

#' "1 in N" pictogram: one highlighted person and N-1 muted ones (max 10)
people_icons <- function(n_total, height = "5mm", display_max = 10) {
  n_total <- max(1, min(round(n_total), display_max))
  paste0(
    icon_img("person.png", height),
    paste(rep(icon_img("person.png", height, "ic-muted"), n_total - 1), collapse = "")
  )
}


# ---- Page frame --------------------------------------------------------------

MAST_SVG <- '<svg viewBox="0 0 700 90" preserveAspectRatio="none" xmlns="http://www.w3.org/2000/svg">
 <g fill="none" stroke="#5B84AD" stroke-width="1.1" opacity=".5"><path d="M0 72 C 120 54, 220 88, 360 68 S 560 50, 700 70"/><path d="M0 80 C 140 64, 260 94, 400 76 S 600 60, 700 78"/><path d="M0 64 C 100 46, 240 76, 380 60 S 580 40, 700 62"/></g>
 <g fill="none" stroke="#7FA6CB" stroke-width="1.2" stroke-linecap="round" stroke-linejoin="round" opacity=".7" transform="translate(30 14) scale(1.3)">
  <path d="M14 46V16"/><path d="M14 20c-6 0-8-4-8-8 4 0 8 2 8 8zM14 20c6 0 8-4 8-8-4 0-8 2-8 8zM14 30c-6 0-8-4-8-8 4 0 8 2 8 8zM14 30c6 0 8-4 8-8-4 0-8 2-8 8z"/>
  <path d="M44 46c-8 0-14-8-14-16s6-16 14-16 14 8 14 16-6 16-14 16z"/><path d="M44 14v32M36 22l8 8 8-8"/>
  <path d="M84 30c-6-8-14-12-22-12 0 10 6 20 22 24 8-4 14-10 14-20-6 0-10 2-14 8z"/><path d="M112 44c6-4 6-12 0-18-6 6-6 14 0 18zM112 44v4"/></g></svg>'

masthead <- function() {
  sprintf(
    '<table class="mast"><tr>
      <td class="mastlogo"><img class="mastimg" src="%s/fao-logo.jpg" alt="FAO"></td>
      <td class="mastfill">%s
        <div class="masttag"><div><b>Agrifood systems country factsheet</b>%s &middot; evidence across the SCOPE outcomes</div></div>
      </td></tr></table>
     <div class="accent"></div>',
    ICONS_DIR, MAST_SVG, REPORT_COUNTRY_NAME
  )
}

#' Open an A4 page
#' @param color  accent of the page (--c)
#' @param strong color of the big numbers (--k), default the accent
#' @param band   text of the vertical band, NULL for none
#' @param side   "L" (band on the left), "R" (band on the right) or "N" (none)
page_open <- function(color, title, intro, band = NULL, side = "L", strong = color) {
  band_html <- if (is.null(band)) "" else
    sprintf('<div class="band %s"><span>%s</span></div>', if (side == "R") "right" else "left", band)
  sprintf(
    '<div class="page" style="--c:%s;--k:%s">%s%s
      <div class="sheet pad%s">
      <h1>%s &nbsp;|&nbsp; <b>%s</b></h1>
      <p class="intro">%s</p>',
    color, strong, masthead(), band_html, side, title, REPORT_COUNTRY_NAME, intro
  )
}

page_close <- function(notes = NULL, side = "L") {
  paste0('</div>', page_footer(notes, side), '</div>')
}

#' Open a page with only a title (disclaimer, annex); no band, no intro
page_open_plain <- function(title, color = "#01203F") {
  sprintf('<div class="page" style="--c:%s;--k:%s">%s<div class="sheet padN"><h1><b>%s</b></h1>',
          color, color, masthead(), title)
}

page_close_plain <- function() '</div></div>'

sec <- function(text, first = FALSE) {
  sprintf('<div class="sec%s">%s</div>', if (first) " first" else "", text)
}


# ---- Changes -------------------------------------------------------------------

#' "▲ +9.7%" in green when the change is good, red when it is bad
#' @param up_good TRUE when a rise is good news (production), FALSE when it
#'   is bad news (food insecurity, emissions)
chg_span <- function(pct, up_good = TRUE, digits = 1) {
  if (!has_val(pct)) return("")
  up <- pct >= 0
  good <- if (up) up_good else !up_good
  sprintf('<span class="%s">%s %s%s%%</span>',
          if (good) "chg-good" else "chg-bad",
          if (up) "&#9650;" else "&#9660;",
          if (up) "+" else "&minus;",
          fmt_num(abs(pct), digits))
}

#' Change with "since <year>" in grey
chg_since <- function(pct, since, up_good = TRUE) {
  if (!has_val(pct)) return("")
  paste0(chg_span(pct, up_good), if (has_val(since)) sprintf(' <span class="grey">since %s</span>', since) else "")
}


# ---- Sparkline (KPI cards) ------------------------------------------------------
# Same drawing as the template: drop lines, line and open dots, then the first
# and last year under it.

spark_svg <- function(years, values, color = "var(--c)") {
  ok <- !is.na(values)
  years <- years[ok]; values <- values[ok]
  n <- length(values)
  if (n < 2) return("")
  x <- 8 + (years - min(years)) / max(1, diff(range(years))) * 184
  rng <- diff(range(values))
  y <- if (rng == 0) rep(36, n) else 56 - (values - min(values)) / rng * 40
  pts <- paste(sprintf("%.1f,%.1f", x, y), collapse = " ")
  sprintf(
    '<div class="spark"><svg viewBox="0 0 200 62" width="100%%" xmlns="http://www.w3.org/2000/svg">%s<polyline fill="none" stroke="%s" stroke-width="2.4" stroke-linejoin="round" points="%s"/>%s</svg></div>
     <table class="spark-yrs"><tr><td>%s</td><td class="r">%s</td></tr></table>',
    paste(sprintf('<line x1="%.1f" y1="%.1f" x2="%.1f" y2="60" stroke="#BFC5C9" stroke-width="1" stroke-dasharray="2,2"/>', x, y, x), collapse = ""),
    color, pts,
    paste(sprintf('<circle cx="%.1f" cy="%.1f" r="2.4" fill="#fff" stroke="%s" stroke-width="1.6"/>', x, y, color), collapse = ""),
    min(years), max(years)
  )
}


# ---- Charts with axes -----------------------------------------------------------

legend_html <- function(labels, colors) {
  sprintf('<div class="lg">%s</div>', paste(sprintf(
    '<span><i style="background:%s"></i>%s</span>', colors, labels
  ), collapse = ""))
}

axis_labels <- function(v) {
  d <- if (all(abs(v - round(v)) < 1e-9)) 0 else if (all(abs(v * 10 - round(v * 10)) < 1e-9)) 1 else 2
  fmt_num(v, d)
}

year_ticks <- function(years) {
  if (length(years) <= 10) return(rep(TRUE, length(years)))
  seq_along(years) %% 2 == 1 | seq_along(years) == length(years)
}

#' Bars and lines over years, one y axis (template style)
#' @param series list of list(label, values, color, type = "bar"|"line", dashed)
chart_svg <- function(years, series, width = 300, height = 115) {
  n <- length(years)
  left <- 34; right <- width - 8; top <- 8; bottom <- height - 20
  vals <- unlist(lapply(series, `[[`, "values"))
  has_bar <- any(vapply(series, function(s) identical(s$type, "bar"), logical(1)))
  rng <- range(c(vals, if (has_bar) 0), na.rm = TRUE)
  ticks <- pretty(rng, n = 4)
  y0 <- min(ticks); y1 <- max(ticks)
  y_at <- function(v) bottom - (v - y0) / (y1 - y0) * (bottom - top)
  x_at <- function(i) if (n == 1) (left + right) / 2 else left + (i - 1) / (n - 1) * (right - left)
  xs <- vapply(seq_len(n), x_at, numeric(1))

  grid <- paste(sprintf(
    '<line x1="%d" y1="%.1f" x2="%d" y2="%.1f" stroke="#E6E6E6" stroke-width=".8"/><text x="%d" y="%.1f" font-size="7.5" text-anchor="end" fill="#8A9399">%s</text>',
    left, y_at(ticks), right, y_at(ticks), left - 4, y_at(ticks) + 3, axis_labels(ticks)
  ), collapse = "")
  show <- year_ticks(years)
  xlab <- paste(sprintf('<text x="%.1f" y="%d" font-size="7.5" text-anchor="middle" fill="#8A9399">%s</text>',
                        xs[show], height - 6, years[show]), collapse = "")

  bw <- min(14.3, (right - left) / max(n, 1) * 0.55)
  shapes <- vapply(series, function(s) {
    v <- s$values
    if (identical(s$type, "bar")) {
      ok <- !is.na(v)
      paste(sprintf('<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" fill="%s"/>',
                    xs[ok] - bw / 2, pmin(y_at(v[ok]), y_at(0)), bw, abs(y_at(0) - y_at(v[ok])), s$color), collapse = "")
    } else {
      ok <- !is.na(v)
      dash <- if (isTRUE(s$dashed)) "3,2" else ""
      line <- sprintf('<polyline fill="none" stroke="%s" stroke-width="2" stroke-dasharray="%s" stroke-linejoin="round" points="%s"/>',
                      s$color, dash, paste(sprintf("%.1f,%.1f", xs[ok], y_at(v[ok])), collapse = " "))
      dots <- if (isTRUE(s$dashed)) "" else paste(sprintf(
        '<circle cx="%.1f" cy="%.1f" r="2.2" fill="#fff" stroke="%s" stroke-width="1.4"/>', xs[ok], y_at(v[ok]), s$color), collapse = "")
      paste0(line, dots)
    }
  }, character(1))
  zero <- if (y0 < 0 && y1 > 0) sprintf('<line x1="%d" y1="%.1f" x2="%d" y2="%.1f" stroke="#BFC5C9" stroke-width="1"/>', left, y_at(0), right, y_at(0)) else ""

  sprintf('<div class="chart"><svg viewBox="0 0 %d %d" width="100%%" xmlns="http://www.w3.org/2000/svg">%s%s%s%s</svg></div>',
          width, height, grid, zero, paste(shapes, collapse = ""), xlab)
}

#' Stacked areas over years (emissions by stage), template style
stacked_svg <- function(years, series, width = 320, height = 140) {
  n <- length(years)
  left <- 36; right <- width - 8; top <- 8; bottom <- height - 20
  totals <- Reduce(`+`, lapply(series, `[[`, "values"))
  ticks <- pretty(c(0, max(totals)), n = 4)
  y_at <- function(v) bottom - v / max(ticks) * (bottom - top)
  xs <- left + (seq_len(n) - 1) / max(1, n - 1) * (right - left)

  grid <- paste(sprintf(
    '<line x1="%d" y1="%.1f" x2="%d" y2="%.1f" stroke="#E6E6E6" stroke-width=".8"/><text x="%d" y="%.1f" font-size="7.5" text-anchor="end" fill="#8A9399">%s</text>',
    left, y_at(ticks), right, y_at(ticks), left - 4, y_at(ticks) + 3, axis_labels(ticks)
  ), collapse = "")
  cum <- rep(0, n)
  layers <- character(length(series))
  for (i in seq_along(series)) {
    nxt <- cum + series[[i]]$values
    pts <- c(sprintf("%.1f,%.1f", xs, y_at(nxt)), rev(sprintf("%.1f,%.1f", xs, y_at(cum))))
    layers[i] <- sprintf('<polygon points="%s" fill="%s" stroke="#fff" stroke-width=".6"/>', paste(pts, collapse = " "), series[[i]]$color)
    cum <- nxt
  }
  show <- seq_len(n) %% 2 == 1 | seq_len(n) == n
  xlab <- paste(sprintf('<text x="%.1f" y="%d" font-size="7.5" text-anchor="middle" fill="#8A9399">%s</text>',
                        xs[show], height - 6, years[show]), collapse = "")
  sprintf('<div class="chart"><svg viewBox="0 0 %d %d" width="100%%" xmlns="http://www.w3.org/2000/svg">%s%s%s</svg></div>',
          width, height, grid, paste(layers, collapse = ""), xlab)
}

#' Vertical bars with a benchmark line (mean years of schooling)
bar_benchmark_svg <- function(labels, values, benchmark, color = "#404040", bench_color = "#F0B429") {
  n <- length(values)
  width <- 230; height <- 70; left <- 26; right <- 226; top <- 11.5; bottom <- 54
  y_max <- max(c(values, benchmark), na.rm = TRUE)
  ticks <- c(0, benchmark / 2, benchmark)
  y_at <- function(v) bottom - v / y_max * (bottom - top)
  slot <- (right - left) / n
  bw <- slot * 0.5
  cx <- left + (seq_len(n) - 0.5) * slot
  sprintf(
    '<div class="chart"><svg viewBox="0 0 %d %d" width="100%%" xmlns="http://www.w3.org/2000/svg">%s<line x1="%d" y1="%.1f" x2="%d" y2="%.1f" stroke="%s" stroke-width="2"/>%s</svg></div>',
    width, height,
    paste(sprintf('<text x="22" y="%.1f" font-size="7.5" text-anchor="end" fill="#8A9399">%s</text>', y_at(ticks) + 3, fmt_num(ticks, 1)), collapse = ""),
    left, y_at(benchmark), right, y_at(benchmark), bench_color,
    paste(sprintf(
      '<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" fill="%s"/><text x="%.1f" y="%.1f" font-size="7.5" text-anchor="middle" fill="#404040" font-weight="700">%s</text><text x="%.1f" y="65" font-size="7" text-anchor="middle" fill="#5B6B78">%s</text>',
      cx - bw / 2, y_at(values), bw, bottom - y_at(values), color,
      cx, y_at(values) - 2, fmt_num(values, 1), cx, labels
    ), collapse = "")
  )
}


# ---- Donuts ------------------------------------------------------------------

#' Small ring with the value in the middle (children under 5)
ring_svg <- function(pct, text, color = "var(--c)", text_color = color) {
  dash <- if (has_val(pct)) max(0, min(100, pct)) / 100 * 175.9 else 0
  sprintf(
    '<svg viewBox="0 0 70 70" class="ring"><circle cx="35" cy="35" r="28" fill="none" stroke="#E6E6E6" stroke-width="7"/><circle cx="35" cy="35" r="28" fill="none" stroke="%s" stroke-width="7" stroke-dasharray="%.1f 175.9" transform="rotate(-90 35 35)"/><text x="35" y="39" font-size="11" text-anchor="middle" fill="%s" font-weight="700">%s</text></svg>',
    color, dash, text_color, text
  )
}

#' Donut made of arcs with the share printed on each (land composition)
donut_svg <- function(shares, colors, center_label, center_value, center_color = "#3E7F2B") {
  cx <- 75; ro <- 71; ri <- 44.02; rl <- 57.5
  pt <- function(r, a) c(cx + r * sin(a), cx - r * cos(a))
  total <- sum(shares)
  a0 <- 0
  segs <- character(length(shares))
  for (i in seq_along(shares)) {
    frac <- shares[i] / total
    a1 <- a0 + frac * 2 * pi
    if (frac >= 0.9999) {
      segs[i] <- sprintf('<circle cx="%1$d" cy="%1$d" r="%2$.2f" fill="none" stroke="%3$s" stroke-width="%4$.2f"/>',
                         cx, (ro + ri) / 2, colors[i], ro - ri)
    } else {
      large <- if (frac > 0.5) 1 else 0
      p1 <- pt(ro, a0); p2 <- pt(ro, a1); p3 <- pt(ri, a1); p4 <- pt(ri, a0)
      segs[i] <- sprintf(
        '<path d="M%.1f,%.1f A%.1f,%.1f 0 %d 1 %.1f,%.1f L%.1f,%.1f A%.2f,%.2f 0 %d 0 %.1f,%.1f Z" fill="%s" stroke="#fff" stroke-width="1.5"/>',
        p1[1], p1[2], ro, ro, large, p2[1], p2[2], p3[1], p3[2], ri, ri, large, p4[1], p4[2], colors[i])
    }
    if (frac >= 0.04) {
      lp <- pt(rl, (a0 + a1) / 2)
      segs[i] <- paste0(segs[i], sprintf('<text x="%.1f" y="%.1f" font-size="8.5" font-weight="700" text-anchor="middle" fill="#fff">%s%%</text>',
                                         lp[1], lp[2] + 3, fmt_num(frac * 100, 1)))
    }
    a0 <- a1
  }
  sprintf(
    '<svg viewBox="0 0 150 150" class="donut" xmlns="http://www.w3.org/2000/svg">%s<text x="75" y="70" font-size="9" text-anchor="middle" fill="#404040">%s</text><text x="75" y="86" font-size="14" font-weight="900" text-anchor="middle" fill="%s">%s</text></svg>',
    paste(segs, collapse = ""), center_label, center_color, center_value
  )
}
