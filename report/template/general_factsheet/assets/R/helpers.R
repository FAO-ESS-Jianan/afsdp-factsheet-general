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
#' @param class  extra class of the page (e.g. "o1", for CSS of that page only)
page_open <- function(color, title, intro, band = NULL, side = "L", strong = color, class = "") {
  band_html <- if (is.null(band)) "" else
    sprintf('<div class="band %s"><span>%s</span></div>', if (side == "R") "right" else "left", band)
  sprintf(
    '<div class="page %s" style="--c:%s;--k:%s">%s%s
      <div class="sheet pad%s">
      <h1>%s &nbsp;|&nbsp; <b>%s</b></h1>
      <p class="intro">%s</p>',
    class, color, strong, masthead(), band_html, side, title, REPORT_COUNTRY_NAME, intro
  )
}

#' Close a page
#' @param footer FALSE: no sources and notes on the page (they go to the annex)
page_close <- function(notes = NULL, side = "L", footer = TRUE) {
  if (!footer) {
    .page_refs$items <- character()
    return('</div></div>')
  }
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

#' Vertical bars with a target line (mean years of schooling)
bar_target_svg <- function(labels, values, target, color = "#404040", target_color = "#F0B429") {
  n <- length(values)
  width <- 230; height <- 70; left <- 26; right <- 226; top <- 11.5; bottom <- 54
  y_max <- max(c(values, target), na.rm = TRUE)
  ticks <- c(0, target / 2, target)
  y_at <- function(v) bottom - v / y_max * (bottom - top)
  slot <- (right - left) / n
  bw <- slot * 0.5
  cx <- left + (seq_len(n) - 0.5) * slot
  sprintf(
    '<div class="chart"><svg viewBox="0 0 %d %d" width="100%%" xmlns="http://www.w3.org/2000/svg">%s<line x1="%d" y1="%.1f" x2="%d" y2="%.1f" stroke="%s" stroke-width="2"/>%s</svg></div>',
    width, height,
    paste(sprintf('<text x="22" y="%.1f" font-size="7.5" text-anchor="end" fill="#8A9399">%s</text>', y_at(ticks) + 3, fmt_num(ticks, 1)), collapse = ""),
    left, y_at(target), right, y_at(target), target_color,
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


# ---- Outcome 1 (input/template/General_Outcome1_ASM_14_24_26.html) -----------
# Builders for the "nx-" components of the Outcome 1 page. Numbers come
# formatted from the transform step (R/2-transform/outcome1.R).

O1_COLOR <- "#59C1C4"

#' "No data available" in place of a number
na_value <- function(text = "No data available") sprintf('<span class="nx-na">%s</span>', text)

#' Change with its sign (rule R3): "▲ +10%", "● 0%", "▼ −3%"
#' @param change formatted change ("+10%"), or NULL for the sign only
#' @param trend  "up", "down" or "stable"
chip_html <- function(change, trend) {
  if (!has_val(trend)) return("")
  cls <- c(up = "nx-up", down = "nx-dn", stable = "nx-st")[[trend]]
  sym <- c(up = "&#9650;", down = "&#9660;", stable = "&#9679;")[[trend]]
  text <- if (has_val(change)) paste0(" ", sub("^-", "&minus;", change)) else ""
  sprintf('<span class="nx-chip %s">%s%s</span>', cls, sym, text)
}

#' KPI line: drop lines, line and open dots, then the first and last year
#' @param first_label text written in small grey above the first point (or NULL)
kpi_spark_svg <- function(years, values, color = O1_COLOR, first_label = NULL) {
  ok <- !is.na(values)
  years <- years[ok]; values <- values[ok]
  n <- length(values)
  if (n < 2) return("")
  x <- 8 + (years - min(years)) / max(1, diff(range(years))) * 184
  rng <- diff(range(values))
  y <- if (rng == 0) rep(30, n) else 50 - (values - min(values)) / rng * 40
  label <- if (is.null(first_label)) "" else
    sprintf('<text x="%.1f" y="%.1f" font-size="9" fill="#8C8C8C">%s</text>', x[1] + 5, max(8, y[1] - 5), first_label)
  sprintf(
    '<div class="nx-ksp"><svg viewBox="0 0 200 64" width="100%%" xmlns="http://www.w3.org/2000/svg">%s<polyline points="%s" fill="none" stroke="%s" stroke-width="2.4" stroke-linejoin="round"/>%s%s</svg></div><div class="nx-kyr"><span>%s</span><span>%s</span></div>',
    paste(sprintf('<line x1="%.1f" y1="%.1f" x2="%.1f" y2="62" stroke="#BFC5C9" stroke-width="1" stroke-dasharray="2,2"/>', x, y, x), collapse = ""),
    paste(sprintf("%.1f,%.1f", x, y), collapse = " "), color,
    paste(sprintf('<circle cx="%.1f" cy="%.1f" r="2.6" fill="#fff" stroke="%s" stroke-width="1.6"/>', x, y, color), collapse = ""),
    label, min(years), max(years)
  )
}

#' Yield strip (rule R2): country marker, region marker, real values as labels
#' @param r one row of display$rows (pos_country, pos_region, yield, region_yield)
yield_strip_html <- function(r) {
  pct <- function(p) sprintf("%.1f%%", p)
  region <- if (has_val(r$pos_region) && has_val(r$region_yield)) {
    c(sprintf('<div class="nx-dot nx-dr" style="left:%s"></div>', pct(r$pos_region)),
      sprintf('<div class="nx-lm" style="left:clamp(9%%,%s,91%%)">%s</div>', pct(r$pos_region), r$region_yield))
  } else c("", "")
  sprintf(
    '<div class="nx-strip"><div class="nx-ln"></div>%s<div class="nx-dot" style="left:%s"></div><div class="nx-lc" style="left:clamp(9%%,%s,91%%)">%s</div>%s</div>',
    region[1], pct(r$pos_country), pct(r$pos_country), r$yield, region[2]
  )
}

#' Move label positions apart so that they are at least `gap` units apart
spread_labels <- function(y, gap) {
  if (length(y) < 2) return(y)
  o <- order(y)
  ys <- y[o]
  for (i in seq_along(ys)[-1]) ys[i] <- max(ys[i], ys[i - 1] + gap)
  y[o] <- ys
  y
}

#' Fertilizer lines (D1): axis from zero, 2015 value small and grey on the
#' left, latest value bold with its nutrient on the right (rule R5)
#' @param nutrients values$nutrients of outcome1.d_fert
#' @param labels    display$nutrients of outcome1.d_fert (formatted values)
fert_lines_svg <- function(nutrients, labels) {
  colors <- c(N = "#1F7F84", P = O1_COLOR, K = "#8FA0AB")
  svg_label <- c(N = "N", P = "P\u2082O\u2085", K = "K\u2082O")
  yrs <- unlist(lapply(nutrients, function(n) n$series$year))
  y_max <- max(unlist(lapply(nutrients, function(n) n$series$value)), na.rm = TRUE)
  if (!is.finite(y_max) || y_max <= 0) y_max <- 1
  x0 <- 24; x1 <- 180; top <- 13; bottom <- 97
  x_at <- function(y) if (max(yrs) == min(yrs)) (x0 + x1) / 2 else x0 + (y - min(yrs)) / (max(yrs) - min(yrs)) * (x1 - x0)
  y_at <- function(v) bottom - v / y_max * (bottom - top)

  lines <- vapply(names(nutrients), function(k) {
    s <- nutrients[[k]]$series
    xs <- x_at(s$year); ys <- y_at(s$value)
    sprintf(
      '<polyline points="%s" fill="none" stroke="%s" stroke-width="2" stroke-linejoin="round" stroke-linecap="round"/><circle cx="%.1f" cy="%.1f" r="2" fill="%s"/><circle cx="%.1f" cy="%.1f" r="3" fill="%s" stroke="#fff" stroke-width="1"/>',
      paste(sprintf("%.1f,%.1f", xs, ys), collapse = " "), colors[[k]],
      xs[1], ys[1], colors[[k]], xs[length(xs)], ys[length(ys)], colors[[k]]
    )
  }, character(1))

  keys <- names(nutrients)
  y_first <- spread_labels(vapply(keys, function(k) y_at(nutrients[[k]]$first_value), numeric(1)) + 2.6, 8)
  y_last  <- spread_labels(vapply(keys, function(k) y_at(nutrients[[k]]$latest_value), numeric(1)) + 3.6, 10)
  # keep the labels above the year row
  y_first <- y_first - max(0, max(y_first) - 100)
  y_last  <- y_last  - max(0, max(y_last) - 101)
  text <- paste0(
    paste(sprintf('<text x="19" y="%.1f" text-anchor="end" font-size="7.6" fill="#8C8C8C">%s</text>',
                  y_first, vapply(keys, function(k) labels[[k]]$first, character(1))), collapse = ""),
    paste(sprintf('<text x="186" y="%.1f" font-size="10.5" font-weight="900" fill="#1F2F3A">%s<tspan font-size="7.6" font-weight="700" fill="%s" dx="3">%s</tspan></text>',
                  y_last, vapply(keys, function(k) labels[[k]]$latest, character(1)),
                  colors[keys], svg_label[keys]), collapse = "")
  )
  years_txt <- sprintf('<text x="%.1f" y="113" text-anchor="middle" font-size="7.2" fill="#A6A6A6">%s</text>',
                       x_at(c(min(yrs), max(yrs))), c(min(yrs), max(yrs)))
  if (min(yrs) == max(yrs)) years_txt <- years_txt[1]
  sprintf('<svg class="nx-ch" viewBox="0 0 232 116" xmlns="http://www.w3.org/2000/svg"><line x1="%d" y1="%d" x2="%d" y2="%d" stroke="#D9DEE2" stroke-width="1"/>%s%s%s</svg>',
          x0, bottom, x1, bottom, paste(lines, collapse = ""), text, paste(years_txt, collapse = ""))
}

#' Pesticide bars (D2): bars from zero, last bar in the outcome colour, 2015
#' value small and grey, latest value bold (rule R5)
#' @param first_label,last_label formatted values of the first and last bar
pest_bars_svg <- function(years, values, first_label, last_label,
                          color = O1_COLOR, tint = "#BFE6E7") {
  ok <- !is.na(values)
  years <- years[ok]; values <- values[ok]
  n <- length(values)
  if (n == 0) return("")
  left <- 6; right <- 172; base <- 102; top <- 16
  slot <- (right - left) / n
  bw <- min(11.3, slot * 0.68)
  cx <- left + (seq_len(n) - 0.5) * slot
  y_max <- max(values); if (y_max <= 0) y_max <- 1
  h <- values / y_max * (base - top)
  fill <- c(rep(tint, n - 1), color)
  bars <- paste(sprintf('<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="1.5" fill="%s"/>',
                        cx - bw / 2, base - h, bw, h, fill), collapse = "")
  labels <- sprintf('<text x="%.1f" y="%.1f" text-anchor="middle" font-size="10.5" font-weight="900" fill="#1F2F3A">%s</text>',
                    cx[n], base - h[n] - 3.5, last_label)
  if (n > 1) labels <- paste0(sprintf('<text x="%.1f" y="%.1f" text-anchor="middle" font-size="7.6" fill="#8C8C8C">%s</text>',
                                      cx[1], base - h[1] - 3, first_label), labels)
  yrs <- sprintf('<text x="%.1f" y="113" text-anchor="middle" font-size="7.2" fill="#A6A6A6">%s</text>',
                 cx[unique(c(1, n))], years[unique(c(1, n))])
  sprintf('<svg class="nx-ch" viewBox="0 0 178 116" xmlns="http://www.w3.org/2000/svg">%s%s<line x1="%d" y1="%d" x2="%d" y2="%d" stroke="#D9DEE2" stroke-width="1"/>%s</svg>',
          bars, labels, left, base, right, base, paste(yrs, collapse = ""))
}


# ---- Outcome 2 (input/template/General_Outcome2_12_14_26_ASM.html) -----------
# Builders for the "o2-" components of the Outcome 2 page.

O2_COLOR <- "#F28E2B"

# Rule R3: colours of the position line (marker, label)
O2_LINE_COLORS <- list(
  country = c(marker = O2_COLOR,  label = "#1F2F3A"),
  region  = c(marker = "#C2478F", label = "#C2478F"),
  world   = c(marker = "#6B7780", label = "#6B7780")
)

#' Position line (rule R3): square markers at their true position, labels
#' moved apart (positions computed in R/2-transform/utils.R, position_line())
#' @param line values$line of a block (tibble key, text, pos, label_pos) or NULL
#' @param colors marker and label colours by key (O2_LINE_COLORS, O3_LINE_COLORS)
position_line_html <- function(line, colors = O2_LINE_COLORS) {
  if (is.null(line) || nrow(line) < 2) return("")
  marks <- vapply(seq_len(nrow(line)), function(i) {
    col <- colors[[line$key[i]]]
    sprintf('<i class="o2-tick" style="left:%.1f%%;background:%s"></i><b class="o2-lb" style="left:%.1f%%;color:%s">%s</b>',
            line$pos[i], col[["marker"]], line$label_pos[i], col[["label"]], line$text[i])
  }, character(1))
  sprintf('<div class="o2-strip"><div class="o2-ln"></div>%s</div>', paste(marks, collapse = ""))
}

#' Legend of the position lines: country, region, World
#' @param labels named character: country, region, world (NA ones are left out)
position_legend_html <- function(labels, colors = O2_LINE_COLORS) {
  labels <- labels[!is.na(labels)]
  if (length(labels) == 0) return("")
  sprintf('<div class="o2-cl">%s</div>', paste(sprintf(
    '<span><u style="background:%s"></u>%s</span>',
    vapply(names(labels), function(k) colors[[k]][["marker"]], character(1)), labels
  ), collapse = ""))
}

#' Ring of a child indicator (C3, rule R4)
#' @param value     percent (NA: grey ring with "n/a")
#' @param target_met TRUE: green arc and "Target met" in the centre
o2_ring_svg <- function(value, text, target_met = FALSE) {
  circ <- 2 * pi * 17
  base <- '<circle cx="24" cy="24" r="17" fill="none" stroke="#E6E6E6" stroke-width="5"/>'
  if (!has_val(value)) {
    return(sprintf('<svg viewBox="0 0 48 48">%s<text x="24" y="27" text-anchor="middle" font-size="8" font-weight="700" fill="#A6A6A6">n/a</text></svg>', base))
  }
  color <- if (isTRUE(target_met)) "#3E8E2F" else O2_COLOR
  centre <- if (isTRUE(target_met)) {
    sprintf('<text x="24" y="23" text-anchor="middle" font-size="6.2" font-weight="900" fill="%1$s">Target</text><text x="24" y="30" text-anchor="middle" font-size="6.2" font-weight="900" fill="%1$s">met</text>', color)
  } else {
    sprintf('<text x="24" y="27" text-anchor="middle" font-size="8.4" font-weight="900" fill="%s">%s%%</text>', color, text)
  }
  sprintf('<svg viewBox="0 0 48 48">%s<circle cx="24" cy="24" r="17" fill="none" stroke="%s" stroke-width="5" stroke-dasharray="%.2f %.2f" transform="rotate(-90 24 24)"/>%s</svg>',
          base, color, max(0, min(100, value)) / 100 * circ, circ, centre)
}

#' Men and women percentages with their icons (A2, A3); "" if both missing
sex_row_html <- function(men, women) {
  if (!has_val(men) && !has_val(women)) return("")
  part <- function(icon, label, v) sprintf('<span>%s%s <b>%s</b></span>',
                                            icon_img(icon, "4mm"), label, if (has_val(v)) paste0(v, "%") else "n/a")
  sprintf('<div class="o2-mf">%s%s</div>', part("men.png", "Men", men), part("women.png", "Women", women))
}

#' 2030 target line under an element (targets from R/2-transform/targets.R):
#' grey text, with "Target met" in green when the latest value meets it
#' @param b block with display$target and display$target_met; "" if none
target_line_html <- function(b) {
  if (!is_shown(b) || !has_val(b$display$target)) return("")
  if (isTRUE(b$display$target_met)) {
    sprintf('<div class="o2-tg o2-tg-met"><b>Target met</b> &middot; %s</div>', b$display$target)
  } else {
    sprintf('<div class="o2-tg">%s</div>', b$display$target)
  }
}


# ---- Outcome 3 (input/template/General_Outcome3_ASM_12_15_26.html) -----------
# Builders for the "o3-" components of the Outcome 3 page. Numbers come
# formatted from the transform step (R/2-transform/outcome3.R).

O3_GREEN <- "#3E7F2B"

# Rule R2: position line, country in the dark outcome green
O3_LINE_COLORS <- list(
  country = c(marker = O3_GREEN, label = "#1F2F3A"),
  region  = c(marker = "#C2478F", label = "#C2478F"),
  world   = c(marker = "#6B7780", label = "#6B7780")
)

#' Change of land area (rule R3): always grey, with the arrow or the dot
o3_grey_chip <- function(change, trend) {
  if (!has_val(trend)) return("")
  sym <- c(up = "&#9650;", down = "&#9660;", stable = "&#9679;")[[trend]]
  sprintf('<span class="nx-chip nx-st">%s %s</span>', sym, sub("^-", "&minus;", change))
}

#' Change of emissions (rule R4): red up, green down, grey dot when stable
o3_emission_chip <- function(change, trend) {
  if (!has_val(trend)) return("")
  cls <- c(up = "nx-dn", down = "nx-up", stable = "nx-st")[[trend]]
  sym <- c(up = "&#9650;", down = "&#9660;", stable = "&#9679;")[[trend]]
  sprintf('<span class="nx-chip %s">%s %s</span>', cls, sym, sub("^-", "&minus;", change))
}

#' A1: donut without labels, the value in the centre. The part of agricultural
#' land not covered by a category with data stays a light grey track.
#' @param shares named numeric, percent of agricultural land
o3_donut_svg <- function(shares, colors, value, unit = "million hectares") {
  cx <- 75; ro <- 71; ri <- 46
  pt <- function(r, a) c(cx + r * sin(a), cx - r * cos(a))
  segs <- sprintf('<circle cx="75" cy="75" r="%.1f" fill="none" stroke="#E6EAED" stroke-width="%.1f"/>', (ro + ri) / 2, ro - ri)
  a0 <- 0
  for (i in seq_along(shares)) {
    frac <- min(1, max(0, shares[i] / 100))
    if (frac <= 0) next
    a1 <- a0 + frac * 2 * pi
    if (frac >= 0.9999) {
      segs <- c(segs, sprintf('<circle cx="75" cy="75" r="%.1f" fill="none" stroke="%s" stroke-width="%.1f"/>', (ro + ri) / 2, colors[i], ro - ri))
    } else {
      large <- if (frac > 0.5) 1 else 0
      p1 <- pt(ro, a0); p2 <- pt(ro, a1); p3 <- pt(ri, a1); p4 <- pt(ri, a0)
      segs <- c(segs, sprintf(
        '<path d="M%.1f,%.1f A%d,%d 0 %d 1 %.1f,%.1f L%.1f,%.1f A%d,%d 0 %d 0 %.1f,%.1f Z" fill="%s" stroke="#fff" stroke-width="1.5"/>',
        p1[1], p1[2], ro, ro, large, p2[1], p2[2], p3[1], p3[2], ri, ri, large, p4[1], p4[2], colors[i]))
    }
    a0 <- a1
  }
  sprintf(
    '<svg viewBox="0 0 150 150" class="o3-donut" xmlns="http://www.w3.org/2000/svg">%s<text x="75" y="64" font-size="8.4" text-anchor="middle" fill="#404040">Agricultural land</text><text x="75" y="84" font-size="19" font-weight="900" text-anchor="middle" fill="%s">%s</text><text x="75" y="96" font-size="7.4" text-anchor="middle" fill="#8C8C8C">%s</text></svg>',
    paste(segs, collapse = ""), O3_GREEN, value, unit
  )
}

#' A3: line from 2015 to the latest year, first value small and grey, last
#' value bold, years under the first and last point
o3_trend_svg <- function(years, values, first_label, last_label) {
  ok <- !is.na(values)
  years <- years[ok]; values <- values[ok]
  n <- length(values)
  if (n < 2) return("")
  x0 <- 26; x1 <- 114; top <- 10; bottom <- 44
  x <- x0 + (years - min(years)) / max(1, diff(range(years))) * (x1 - x0)
  rng <- diff(range(values))
  y <- if (rng == 0) rep((top + bottom) / 2, n) else bottom - (values - min(values)) / rng * (bottom - top)
  sprintf(
    '<svg viewBox="0 0 140 62" width="100%%" xmlns="http://www.w3.org/2000/svg"><polyline points="%s" fill="none" stroke="%s" stroke-width="2.2" stroke-linejoin="round" stroke-linecap="round"/><circle cx="%.1f" cy="%.1f" r="2.2" fill="%s"/><circle cx="%.1f" cy="%.1f" r="3.2" fill="%s" stroke="#fff" stroke-width="1"/><text x="%.1f" y="%.1f" text-anchor="end" font-size="8" fill="#8C8C8C">%s</text><text x="%.1f" y="%.1f" font-size="10" font-weight="900" fill="#1F2F3A">%s</text><text x="%.1f" y="61" text-anchor="middle" font-size="7" fill="#A6A6A6">%s</text><text x="%.1f" y="61" text-anchor="middle" font-size="7" fill="#A6A6A6">%s</text></svg>',
    paste(sprintf("%.1f,%.1f", x, y), collapse = " "), O3_GREEN,
    x[1], y[1], O3_GREEN, x[n], y[n], O3_GREEN,
    x[1] - 5, y[1] + 3, first_label, x[n] + 6, y[n] + 3.6, last_label,
    x[1], min(years), x[n], max(years)
  )
}

#' B1 to B4: ring (rule R1). Value NA: light ring with "n/a".
#' @param target target in percent (NA: no mark)
o3_ring_svg <- function(value, text, target = NA) {
  circ <- 2 * pi * 40
  base <- '<circle cx="50" cy="50" r="40" fill="none" stroke="#DDEBCB" stroke-width="9"/>'
  if (!has_val(value)) {
    return(sprintf('<svg viewBox="0 0 100 100" xmlns="http://www.w3.org/2000/svg">%s<text x="50" y="55" text-anchor="middle" font-size="15" font-weight="700" fill="#A6A6A6">n/a</text></svg>', base))
  }
  mark <- if (has_val(target)) {
    a <- target / 100 * 2 * pi
    sprintf('<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f" stroke="#1F2F3A" stroke-width="2.2" stroke-linecap="round"/>',
            50 + 33 * sin(a), 50 - 33 * cos(a), 50 + 47 * sin(a), 50 - 47 * cos(a))
  } else ""
  sprintf(
    '<svg viewBox="0 0 100 100" xmlns="http://www.w3.org/2000/svg">%s<circle cx="50" cy="50" r="40" fill="none" stroke="%s" stroke-width="9" stroke-dasharray="%.1f %.1f" transform="rotate(-90 50 50)" stroke-linecap="butt"/><text x="50" y="56.5" text-anchor="middle" font-size="19" font-weight="900" fill="%s">%s<tspan font-size="11">%%</tspan></text>%s</svg>',
    base, O3_GREEN, max(0, min(100, value)) / 100 * circ, circ, O3_GREEN, text, mark
  )
}

#' D2: stacked areas without axis, years under the first and last point
#' @param layers list of list(values, color), from the bottom layer up
o3_stack_svg <- function(years, layers) {
  n <- length(years)
  left <- 4; right <- 296; top <- 6; bottom <- 96
  totals <- Reduce(`+`, lapply(layers, `[[`, "values"))
  y_max <- max(totals, na.rm = TRUE)
  if (!is.finite(y_max) || y_max <= 0) y_max <- 1
  xs <- if (n == 1) (left + right) / 2 else left + (seq_len(n) - 1) / (n - 1) * (right - left)
  y_at <- function(v) bottom - v / y_max * (bottom - top)
  cum <- rep(0, n)
  polys <- character(length(layers))
  for (i in seq_along(layers)) {
    nxt <- cum + layers[[i]]$values
    pts <- c(sprintf("%.1f,%.1f", xs, y_at(nxt)), rev(sprintf("%.1f,%.1f", xs, y_at(cum))))
    polys[i] <- sprintf('<polygon points="%s" fill="%s" stroke="#fff" stroke-width=".8"/>', paste(pts, collapse = " "), layers[[i]]$color)
    cum <- nxt
  }
  sprintf(
    '<svg viewBox="0 0 300 110" width="100%%" xmlns="http://www.w3.org/2000/svg">%s<line x1="%d" y1="%d" x2="%d" y2="%d" stroke="#D9DEE2" stroke-width="1"/><text x="%d" y="107" font-size="7.4" fill="#A6A6A6">%s</text><text x="%d" y="107" text-anchor="end" font-size="7.4" fill="#A6A6A6">%s</text></svg>',
    paste(polys, collapse = ""), left, bottom, right, bottom, left, min(years), right, max(years)
  )
}

#' D3: thin trend line of one product (rule R5): y axis from zero, first
#' value in small grey at the start, end marker coloured by the change
o3_intensity_svg <- function(years, values, first_label, trend) {
  ok <- !is.na(values)
  years <- years[ok]; values <- values[ok]
  n <- length(values)
  end_color <- c(up = "#C8392B", down = "#3E8E2F", stable = "#6B7780")[[if (has_val(trend)) trend else "stable"]]
  x0 <- 22; x1 <- 145; top <- 2.5; bottom <- 14
  y_max <- max(values); if (!is.finite(y_max) || y_max <= 0) y_max <- 1
  x <- if (n == 1) x1 else x0 + (years - min(years)) / max(1, diff(range(years))) * (x1 - x0)
  y <- bottom - values / y_max * (bottom - top)
  line <- if (n > 1) sprintf('<polyline points="%s" fill="none" stroke="#8FBF63" stroke-width="1.3" stroke-linejoin="round" stroke-linecap="round"/>',
                             paste(sprintf("%.1f,%.1f", x, y), collapse = " ")) else ""
  sprintf(
    '<svg viewBox="0 0 150 17" xmlns="http://www.w3.org/2000/svg"><line x1="%d" y1="%d" x2="%d" y2="%d" stroke="#E3E6E8" stroke-width="1"/>%s<circle cx="%.1f" cy="%.1f" r="2.2" fill="%s"/><text x="18.0" y="%.1f" text-anchor="end" font-size="7.4" fill="#A6A6A6">%s</text></svg>',
    x0, bottom, x1, bottom, line, x[n], y[n], end_color, min(16, max(7, y[1] + 2.7)), first_label
  )
}

#' Text asking to replace an indicator that has no afs_uid (status "no_uid")
o3_no_uid <- function() '<span class="o3-nouid">No afs_uid given: please replace the indicator</span>'


# ---- Outcome 4 (input/template/General_Outcome4_ASM_12_15_26.html) -----------
# Builders for the "o4-" components of the Outcome 4 page. Neutral page (rule
# R1): no green or red, changes in grey.

O4_RED <- "#D9363B"

#' A3: line from zero with its own scale, first value small and grey at the
#' left, last value bold with % at the right, years under the first and last
o4_line_svg <- function(years, values, first_label, last_label) {
  ok <- !is.na(values)
  years <- years[ok]; values <- values[ok]
  n <- length(values)
  if (n < 2) return("")
  x0 <- 24; x1 <- 120; base <- 28; h <- 17.6
  y_max <- max(values); if (y_max <= 0) y_max <- 1
  x <- x0 + (years - min(years)) / max(1, diff(range(years))) * (x1 - x0)
  y <- base - values / y_max * h
  sprintf(
    '<svg viewBox="0 0 150 40" width="100%%" xmlns="http://www.w3.org/2000/svg"><line x1="%d" y1="%d" x2="%d" y2="%d" stroke="#E3E6E8"/><polyline points="%s" fill="none" stroke="%s" stroke-width="2" stroke-linejoin="round" stroke-linecap="round"/><circle cx="%.1f" cy="%.1f" r="2" fill="%s"/><circle cx="%.1f" cy="%.1f" r="3" fill="%s" stroke="#fff"/><text x="20" y="%.1f" text-anchor="end" font-size="7.4" fill="#8C8C8C">%s</text><text x="125" y="%.1f" font-size="10" font-weight="900" fill="#1F2F3A">%s</text><text x="%.1f" y="38" text-anchor="middle" font-size="6.6" fill="#A6A6A6">%s</text><text x="%.1f" y="38" text-anchor="middle" font-size="6.6" fill="#A6A6A6">%s</text></svg>',
    x0, base, x1, base, paste(sprintf("%.1f,%.1f", x, y), collapse = " "), O4_RED,
    x[1], y[1], O4_RED, x[n], y[n], O4_RED, y[1] + 2.6, first_label, y[n] + 3.4, last_label,
    x[1], min(years), x[n], max(years)
  )
}

#' C1: poverty lines (rule R6): axis from zero, no grid, first value small and
#' grey at the left, last value bold at the right; labels closer than their
#' height are moved apart, the lines keep their true position
#' @param lines list of list(color, series (year, value), first, latest)
o4_poverty_svg <- function(lines) {
  x0 <- 26; x1 <- 208; base <- 66; h <- 51.8
  years <- unlist(lapply(lines, function(l) l$series$year))
  y_max <- max(unlist(lapply(lines, function(l) l$series$value))); if (!is.finite(y_max) || y_max <= 0) y_max <- 1
  x_at <- function(yr) if (max(years) == min(years)) (x0 + x1) / 2 else x0 + (yr - min(years)) / (max(years) - min(years)) * (x1 - x0)
  y_at <- function(v) base - v / y_max * h
  paths <- vapply(lines, function(l) {
    s <- l$series
    xs <- x_at(s$year); ys <- y_at(s$value); n <- length(xs)
    paste0(
      if (n > 1) sprintf('<polyline points="%s" fill="none" stroke="%s" stroke-width="1.9" stroke-linejoin="round" stroke-linecap="round"/>',
                         paste(sprintf("%.1f,%.1f", xs, ys), collapse = " "), l$color) else "",
      sprintf('<circle cx="%.1f" cy="%.1f" r="2.6" fill="%s" stroke="#fff" stroke-width=".8"/>', xs[n], ys[n], l$color)
    )
  }, character(1))
  first_y <- spread_labels(vapply(lines, function(l) y_at(l$series$value[1]) + 2.6, numeric(1)), 7.6)
  last_y  <- spread_labels(vapply(lines, function(l) y_at(dplyr::last(l$series$value)) + 3.2, numeric(1)), 9.4)
  shift <- function(y, bottom) y - max(0, max(y) - bottom)
  first_y <- shift(first_y, 70); last_y <- shift(last_y, 71)
  labels <- paste0(
    paste(sprintf('<text x="22" y="%.1f" text-anchor="end" font-size="7.2" fill="#8C8C8C">%s</text>',
                  first_y, vapply(lines, `[[`, "", "first")), collapse = ""),
    paste(sprintf('<text x="214" y="%.1f" font-size="9.6" font-weight="900" fill="#1F2F3A">%s</text>',
                  last_y, vapply(lines, `[[`, "", "latest")), collapse = "")
  )
  yrs <- unique(c(min(years), max(years)))
  sprintf(
    '<svg viewBox="0 0 250 80" width="100%%" xmlns="http://www.w3.org/2000/svg"><line x1="%d" y1="%d" x2="%d" y2="%d" stroke="#D9DEE2"/>%s%s%s</svg>',
    x0, base, x1, base, paste(paths, collapse = ""), labels,
    paste(sprintf('<text x="%.1f" y="77" text-anchor="middle" font-size="7" fill="#A6A6A6">%s</text>', x_at(yrs), yrs), collapse = "")
  )
}

#' E1, E2: ring (rule R10), no target mark; NA: light ring with "n/a"
o4_ring_svg <- function(value, text) {
  circ <- 2 * pi * 40
  base <- '<circle cx="50" cy="50" r="40" fill="none" stroke="#F6D5D6" stroke-width="9"/>'
  if (!has_val(value)) {
    return(sprintf('<svg viewBox="0 0 100 100" xmlns="http://www.w3.org/2000/svg">%s<text x="50" y="55" text-anchor="middle" font-size="15" font-weight="700" fill="#A6A6A6">n/a</text></svg>', base))
  }
  sprintf(
    '<svg viewBox="0 0 100 100" xmlns="http://www.w3.org/2000/svg">%s<circle cx="50" cy="50" r="40" fill="none" stroke="%s" stroke-width="9" stroke-dasharray="%.1f %.1f" transform="rotate(-90 50 50)"/><text x="50" y="56.5" text-anchor="middle" font-size="19" font-weight="900" fill="%s">%s<tspan font-size="11">%%</tspan></text></svg>',
    base, O4_RED, max(0, min(100, value)) / 100 * circ, circ, O4_RED, text
  )
}

#' B1, B2: change in percentage points (rule R2): grey triangle or dot
o4_pp_chip <- function(change, trend, since) {
  if (!has_val(change) || !has_val(trend)) return("")
  sym <- c(up = "&#9650;", down = "&#9660;", stable = "&#9679;")[[trend]]
  sprintf('<div class="o4-chg"><b>%s %s</b> since %s</div>', sym, sub("^-", "&minus;", change), since)
}

#' Scale line from 0 to 100 with a square marker (rule R8)
o4_scale_html <- function(value, right_label, left_label = "0") {
  sprintf('<div class="o4-gs"><div class="o4-gl"></div><i style="left:%.1f%%"></i></div><div class="o4-ge"><span>%s</span><span class="r">%s</span></div>',
          max(0, min(100, value)), left_label, right_label)
}


# ---- Cross-cutting page (input/template/General_CrossCutting_ASM_12_15_26.html)
# Builders for the "oc-" components. Neutral page (rule R12).

OC_COLORS <- list(
  o5 = c(band = "#E47176", num = "#D4545A", name = "#B8434A"),
  o6 = c(band = "#BF98B7", num = "#8C4F7E", name = "#7A3F6D", light = "#C9A6C1"),
  se = c(band = "#6F8FAF", name = "#3F5F80")
)

#' "−0.67" with a true minus sign
fmt_signed <- function(x, digits = 2) {
  out <- formatC(abs(x), format = "f", digits = digits)
  ifelse(x < 0, paste0("&minus;", out), out)
}

#' A1: food price anomalies (rule R3): one bar per year around zero, dashed
#' lines at 0.5 and 1.0, values only on the abnormally high bars and on the
#' latest bar; the scale always includes -1 and 1.2
#' @param bars tibble year, value, category; colors named by category
oc_anomaly_svg <- function(bars, colors) {
  n <- nrow(bars)
  x0 <- 6; x1 <- 214; top <- 14; bottom <- 110
  y_hi <- max(1.2, bars$value); y_lo <- min(-1, bars$value)
  y_at <- function(v) top + (y_hi - v) / (y_hi - y_lo) * (bottom - top)
  slot <- (x1 - x0) / n
  bw <- slot * 0.62
  cx <- x0 + (seq_len(n) - 0.5) * slot
  zero <- y_at(0)
  refs <- paste(sprintf('<line x1="%d" y1="%.1f" x2="%d" y2="%.1f" stroke="#B9BFC4" stroke-width=".6" stroke-dasharray="2 2"/><text x="217" y="%.1f" font-size="6.4" fill="#8C8C8C">%s</text>',
                        x0, y_at(c(0.5, 1)), x1, y_at(c(0.5, 1)), y_at(c(0.5, 1)) + 2.2, c("0.5", "1.0")), collapse = "")
  latest <- seq_len(n) == n
  shapes <- vapply(seq_len(n), function(i) {
    v <- bars$value[i]
    y <- min(zero, y_at(v)); h <- abs(y_at(v) - zero)
    label <- if (latest[i] || bars$category[i] == "abnormal") {
      sprintf('<text x="%.1f" y="%.1f" text-anchor="middle" font-size="7.2" font-weight="900" fill="%s">%s</text>',
              cx[i], if (v >= 0) y_at(v) - 2.5 else y_at(v) + 7.5,
              if (latest[i]) "#33424D" else colors[["abnormal"]], fmt_signed(v))
    } else ""
    sprintf('<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" fill="%s"/>%s<text x="%.1f" y="125" text-anchor="middle" font-size="6.2" fill="#A6A6A6">%s</text>',
            cx[i] - bw / 2, y, bw, max(h, .4), colors[[bars$category[i]]], label, cx[i], bars$year[i])
  }, character(1))
  sprintf('<svg viewBox="0 0 240 128" width="100%%" xmlns="http://www.w3.org/2000/svg">%s%s<line x1="%d" y1="%.1f" x2="%d" y2="%.1f" stroke="#8C959C" stroke-width=".7"/><text x="217" y="%.1f" font-size="6.4" fill="#8C8C8C">0</text></svg>',
          refs, paste(shapes, collapse = ""), x0, zero, x1, zero, zero + 2.2)
}

#' C3: exports and imports over time, axis from zero, first value small and
#' grey at the left, latest value bold with the name of the flow at the right
#' @param lines named list (Exports, Imports) of list(series, first, latest), or NULL
oc_trade_svg <- function(lines, colors) {
  lines <- Filter(Negate(is.null), lines)
  if (length(lines) == 0) return("")
  x0 <- 22; x1 <- 150; base <- 52; h <- 44.2
  years <- unlist(lapply(lines, function(l) l$series$year))
  y_max <- max(unlist(lapply(lines, function(l) l$series$value))); if (!is.finite(y_max) || y_max <= 0) y_max <- 1
  x_at <- function(yr) if (max(years) == min(years)) (x0 + x1) / 2 else x0 + (yr - min(years)) / (max(years) - min(years)) * (x1 - x0)
  y_at <- function(v) base - v / y_max * h
  keys <- names(lines)
  paths <- vapply(keys, function(k) {
    s <- lines[[k]]$series; n <- nrow(s)
    paste0(
      if (n > 1) sprintf('<polyline points="%s" fill="none" stroke="%s" stroke-width="2" stroke-linejoin="round" stroke-linecap="round"/>',
                         paste(sprintf("%.1f,%.1f", x_at(s$year), y_at(s$value)), collapse = " "), colors[[k]]) else "",
      sprintf('<circle cx="%.1f" cy="%.1f" r="2.8" fill="%s" stroke="#fff"/>', x_at(s$year[n]), y_at(s$value[n]), colors[[k]]))
  }, character(1))
  first_y <- spread_labels(vapply(keys, function(k) y_at(lines[[k]]$series$value[1]) + 2.6, numeric(1)), 8)
  last_y  <- spread_labels(vapply(keys, function(k) y_at(dplyr::last(lines[[k]]$series$value)) + 2.6, numeric(1)), 9)
  first_y <- first_y - max(0, max(first_y) - 54); last_y <- last_y - max(0, max(last_y) - 55)
  labels <- paste0(
    paste(sprintf('<text x="18" y="%.1f" text-anchor="end" font-size="7.2" fill="#8C8C8C">%s</text>', first_y,
                  vapply(keys, function(k) lines[[k]]$first, "")), collapse = ""),
    paste(sprintf('<text x="155" y="%.1f" font-size="8" font-weight="900" fill="#1F2F3A">%s <tspan font-size="6.2" font-weight="400" fill="#5B6B78">%s</tspan></text>',
                  last_y, vapply(keys, function(k) lines[[k]]$latest, ""), keys), collapse = "")
  )
  yrs <- unique(c(min(years), max(years)))
  sprintf('<svg viewBox="0 0 200 64" width="100%%" xmlns="http://www.w3.org/2000/svg"><line x1="%d" y1="%d" x2="%d" y2="%d" stroke="#D9DEE2"/>%s%s%s</svg>',
          x0, base, x1, base, paste(paths, collapse = ""), labels,
          paste(sprintf('<text x="%.1f" y="62" text-anchor="middle" font-size="6.8" fill="#A6A6A6">%s</text>', x_at(yrs), yrs), collapse = ""))
}
