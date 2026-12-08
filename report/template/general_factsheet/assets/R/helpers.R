# Component builders for the General Factsheet.
# Each function returns an HTML string meant to be emitted via cat_html() from
# a chunk that has `results: asis`. Built on base R only, so the report needs
# no packages beyond what the .qmd already loads.

# The sprintf() templates below are written multi-line, indented, for
# readability, so flatten_html() first collapses that back to one line
# (pandoc treats 4+ leading spaces as an indented code block, not raw HTML).
# The flattened line is then wrapped in a ```{=html} raw block: pandoc's
# own div-balance heuristic for *bare* HTML blocks gets confused by
# self-closing SVG children (<circle .../>, <line .../>) — it doesn't know
# it's inside SVG foreign content the way a browser does — and silently
# downgrades the whole card to an escaped code block. A raw block sidesteps
# that: pandoc passes everything between the fences through byte-for-byte,
# no parsing. Always emit chunk HTML through cat_html() (never bare cat()).

flatten_html <- function(x) gsub("\\n[ \t]*", " ", x)

cat_html <- function(...) cat("\n```{=html}\n", flatten_html(paste0(...)), "\n```\n", sep = "")

# ---- Section scaffolding ---------------------------------------------------

outcome_open <- function(outcome_num, tab_label, title, description) {
  sprintf(
    '<div class="outcome-section outcome-section--%s">
      <div class="outcome-tab"><span>%s</span></div>
      <div class="outcome-title">%s</div>
      <div class="outcome-desc">%s</div>',
    outcome_num, tab_label, title, description
  )
}

outcome_close <- function() "</div>"

section_header <- function(text) {
  sprintf('<div class="section-header">%s</div>', text)
}

section_subtitle <- function(text) {
  sprintf('<div class="section-subtitle">%s</div>', text)
}

placeholder_card <- function(text = "Data not yet available for this indicator.") {
  sprintf('<div class="placeholder-card">%s</div>', text)
}

# ---- Cross-cutting areas AFS (banners, metric tiles) -----------------------
# variant one of "blue", "red", "purple" — see .banner--* in factsheet.css,
# colors sampled directly from the cross_outcome sheet's mockup shapes.

banner <- function(text, variant = "blue") {
  sprintf('<div class="banner banner--%s">%s</div>', variant, text)
}

# icon_html "" omits the icon slot entirely (rather than leaving a blank
# square) — there's no full icon set covering every socio-economic metric
# (GDP, population, trade...), so most calls here have no icon at all.
metric_tile <- function(icon_html, label, value, unit = "") {
  unit_html <- if (unit == "") "" else sprintf('<span class="unit">%s</span>', unit)
  icon_div <- if (icon_html == "") "" else sprintf('<div class="metric-icon">%s</div>', icon_html)
  sprintf(
    '<div class="metric-tile">
      %s
      <div>
        <div class="metric-label">%s</div>
        <div class="metric-value">%s%s</div>
      </div>
    </div>',
    icon_div, label, value, unit_html
  )
}

# ---- Icons: placeholders for now -------------------------------------------
# Every icon is a dashed placeholder box. The intended file name is kept in
# data-icon, so the real icons can be put back later by changing only
# icon_img() (and read_icon(), used for inline SVG icons).

ICON_PLACEHOLDER_SVG <- '<svg viewBox="0 0 24 24" class="icon-placeholder" aria-hidden="true"><rect x="2" y="2" width="20" height="20" rx="4" fill="none" stroke="currentColor" stroke-width="1.6" stroke-dasharray="3 2.5"/></svg>'

icon_img <- function(name, icons_dir = NULL, icons_href = NULL) {
  sprintf('<span class="icon-placeholder-wrap" data-icon="%s" title="Icon placeholder: %s">%s</span>',
          name, name, ICON_PLACEHOLDER_SVG)
}

read_icon <- function(name, icons_dir = NULL) icon_img(name)

fmt_num <- function(x, digits = 1) {
  out <- formatC(x, format = "f", digits = digits, big.mark = ",")
  out[is.na(x)] <- "n/a"
  out
}

# ---- Sparkline (inline SVG) -------------------------------------------------
# Rendered as a hand-built SVG (not a knitr/ggplot figure) so it can sit
# inside the same HTML string as the rest of the KPI card.

kpi_sparkline_svg <- function(years, values, color, width = 240, height = 64, pad = 6) {
  n <- length(values)
  ymin_yr <- min(years); yrange <- max(years) - ymin_yr
  if (yrange == 0) yrange <- 1
  x_at <- function(i) pad + (years[i] - ymin_yr) / yrange * (width - 2 * pad)
  vmin <- min(values); vmax <- max(values)
  vrange <- if (vmax == vmin) 1 else vmax - vmin
  top <- pad + 4
  bottom <- height - pad - 4
  y_at <- function(v) bottom - (v - vmin) / vrange * (bottom - top)

  xs <- vapply(seq_len(n), x_at, numeric(1))
  ys <- vapply(values, y_at, numeric(1))

  points_attr <- paste(sprintf("%s,%s", fmt_num(xs, 1), fmt_num(ys, 1)), collapse = " ")

  drops <- paste(sprintf(
    '<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="#AAAAAA" stroke-width="1" stroke-dasharray="2,2"/>',
    fmt_num(xs, 1), fmt_num(ys, 1), fmt_num(xs, 1), height - pad
  ), collapse = "")

  dots <- paste(sprintf(
    '<circle cx="%s" cy="%s" r="3.4" fill="white" stroke="%s" stroke-width="1.6"/>',
    fmt_num(xs, 1), fmt_num(ys, 1), color
  ), collapse = "")

  sprintf(
    '<svg viewBox="0 0 %s %s" preserveAspectRatio="none">
      %s
      <polyline points="%s" fill="none" stroke="%s" stroke-width="2.2" stroke-linejoin="round" stroke-linecap="round"/>
      %s
    </svg>',
    width, height, drops, points_attr, color, dots
  )
}

# A real chart — axes, gridlines, a legend — for the cross-cutting section,
# where the source mockup uses actual Excel combo/multi-line charts rather
# than the compact axis-less sparklines used for the Outcome 1/4 KPI cards.
# `series` is a list of list(label=, values=, color=, type="bar"|"line",
# axis="left"|"right", dashed=FALSE); bars always sit on the left axis and
# always start at 0, since a floating bar baseline would misread. Handles
# 1-3 series (single line, or a left/right dual-axis pair, or a 3-line
# comparison) — whatever the caller passes in.
axis_chart_svg <- function(years, series, width = 460, height = 260) {
  n <- length(years)
  has_right <- any(vapply(series, function(s) identical(s$axis, "right"), logical(1)))
  margin <- list(left = 42, right = if (has_right) 42 else 12, top = 12, bottom = 58)
  plot_w <- width - margin$left - margin$right
  plot_h <- height - margin$top - margin$bottom
  slot_w <- plot_w / n
  x_at <- function(i) margin$left + (i - 0.5) * slot_w

  left_series <- Filter(function(s) !identical(s$axis, "right"), series)
  right_series <- Filter(function(s) identical(s$axis, "right"), series)
  has_bar <- any(vapply(left_series, function(s) identical(s$type, "bar"), logical(1)))

  left_vals <- unlist(lapply(left_series, function(s) s$values))
  left_min <- if (has_bar) 0 else min(left_vals) * 0.9
  left_max <- max(left_vals) * 1.15
  right_vals <- unlist(lapply(right_series, function(s) s$values))
  right_min <- if (length(right_vals) == 0) 0 else min(right_vals) * 0.85
  right_max <- if (length(right_vals) == 0) 1 else max(right_vals) * 1.15

  y_left_at <- function(v) margin$top + plot_h - (v - left_min) / (left_max - left_min) * plot_h
  y_right_at <- function(v) margin$top + plot_h - (v - right_min) / (right_max - right_min) * plot_h

  grid <- lapply(0:3, function(i) {
    frac <- i / 3
    y <- margin$top + plot_h - frac * plot_h
    val <- left_min + frac * (left_max - left_min)
    paste0(
      sprintf('<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="#E6E6E6" stroke-width="1"/>', margin$left, fmt_num(y, 1), margin$left + plot_w, fmt_num(y, 1)),
      sprintf('<text x="%s" y="%s" font-size="9" fill="#9CA3AF" text-anchor="end">%s</text>', margin$left - 6, fmt_num(y + 3, 1), fmt_num(val, 1))
    )
  })

  x_labels <- lapply(seq_len(n), function(i) {
    lx <- fmt_num(x_at(i), 1); ly <- margin$top + plot_h + 14
    sprintf('<text x="%s" y="%s" font-size="9" fill="#6B7280" text-anchor="end" transform="rotate(-45 %s %s)">%s</text>', lx, ly, lx, ly, years[i])
  })

  shapes <- lapply(series, function(s) {
    y_at <- if (identical(s$axis, "right")) y_right_at else y_left_at
    if (identical(s$type, "bar")) {
      bw <- slot_w * 0.55
      paste(sapply(seq_len(n), function(i) {
        y0 <- y_at(0); y1 <- y_at(s$values[i])
        sprintf('<rect x="%s" y="%s" width="%s" height="%s" fill="%s"/>', fmt_num(x_at(i) - bw / 2, 1), fmt_num(min(y0, y1), 1), fmt_num(bw, 1), fmt_num(abs(y0 - y1), 1), s$color)
      }), collapse = "")
    } else {
      pts <- paste(sapply(seq_len(n), function(i) sprintf("%s,%s", fmt_num(x_at(i), 1), fmt_num(y_at(s$values[i]), 1))), collapse = " ")
      dash <- if (isTRUE(s$dashed)) ' stroke-dasharray="5,3"' else ""
      dots <- if (isTRUE(s$dashed)) "" else paste(sapply(seq_len(n), function(i) sprintf('<circle cx="%s" cy="%s" r="2.6" fill="white" stroke="%s" stroke-width="1.6"/>', fmt_num(x_at(i), 1), fmt_num(y_at(s$values[i]), 1), s$color)), collapse = "")
      paste0(sprintf('<polyline points="%s" fill="none" stroke="%s" stroke-width="2"%s/>', pts, s$color, dash), dots)
    }
  })

  legend <- lapply(seq_along(series), function(i) {
    s <- series[[i]]
    lx <- margin$left + (i - 1) * (plot_w / length(series))
    ly <- height - 10
    if (identical(s$type, "bar")) {
      marker <- sprintf('<rect x="%s" y="%s" width="9" height="9" fill="%s"/>', fmt_num(lx, 1), ly - 8, s$color)
      text_x <- lx + 13
    } else {
      dash <- if (isTRUE(s$dashed)) ' stroke-dasharray="4,2"' else ""
      marker <- sprintf('<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="%s" stroke-width="2"%s/>', fmt_num(lx, 1), ly - 4, fmt_num(lx + 14, 1), ly - 4, s$color, dash)
      text_x <- lx + 18
    }
    sprintf('%s<text x="%s" y="%s" font-size="9" fill="#2E2E2E">%s</text>', marker, fmt_num(text_x, 1), ly, s$label)
  })

  sprintf(
    '<svg viewBox="0 0 %s %s" style="max-width:100%%; height:auto;">%s%s%s%s</svg>',
    width, height,
    paste(grid, collapse = ""), paste(shapes, collapse = ""), paste(x_labels, collapse = ""), paste(legend, collapse = "")
  )
}

# ---- KPI card ---------------------------------------------------------------
# lead: lead-in sentence above the value
# value/unit: formatted value + unit string (unit rendered smaller)
# years: c(earliest_year, latest_year) printed under the sparkline
# pct_change: numeric, sign determines arrow direction; NULL hides the row
# since_year: baseline year used in the "Since <year>" caption

ARROW_UP_SVG <- '<svg class="arrow-icon" viewBox="0 0 24 24"><path fill="currentColor" d="M12 2 L20 13 L14.5 13 L14.5 22 L9.5 22 L9.5 13 L4 13 Z"/></svg>'
ARROW_DOWN_SVG <- '<svg class="arrow-icon" viewBox="0 0 24 24"><path fill="currentColor" d="M12 22 L20 11 L14.5 11 L14.5 2 L9.5 2 L9.5 11 L4 11 Z"/></svg>'

kpi_card <- function(lead, value, unit, caption, sparkline_html, years, pct_change, since_year, change_unit = "") {
  arrow <- if (is.null(pct_change) || is.na(pct_change)) {
    ""
  } else if (pct_change >= 0) {
    sprintf('<span class="arrow-up">%s</span>+%s%%%s', ARROW_UP_SVG, fmt_num(pct_change, 1), change_unit)
  } else {
    sprintf('<span class="arrow-down">%s</span>%s%%%s', ARROW_DOWN_SVG, fmt_num(pct_change, 1), change_unit)
  }

  change_html <- if (arrow == "") {
    ""
  } else {
    sprintf('<div class="kpi-change">%s<small>Since %s</small></div>', arrow, since_year)
  }

  caption_html <- if (is.null(caption) || caption == "") "" else sprintf('<div class="kpi-caption">%s</div>', caption)

  sprintf(
    '<div class="kpi-col">
      <div class="kpi-lead">%s</div>
      <hr class="dash-line">
      <div class="kpi-value">%s<span class="kpi-unit">%s</span></div>
      %s
      <div class="kpi-sparkline">%s</div>
      <div class="kpi-years"><span>%s</span><span>%s</span></div>
      <hr class="dash-line">
      %s
    </div>',
    lead, value, unit, caption_html, sparkline_html, years[1], years[2], change_html
  )
}

# ---- Ranking card -------------------------------------------------------------

ranking_card <- function(rank, rank_suffix_label, icon_html, name, value, unit) {
  sprintf(
    '<div class="ranking-card">
      <div class="ranking-rank">%s<small>%s</small></div>
      <div class="ranking-icon-col"><div class="ranking-icon">%s</div><div class="ranking-name">%s</div></div>
      <div class="ranking-value">%s<small>%s</small></div>
    </div>',
    rank, rank_suffix_label, icon_html, name, value, unit
  )
}

# ---- Repeated people icons ------------------------------------------------
# Renders a "1 in n_total" pictogram: n_affected icons in dark/full color,
# the rest muted gray — both driven by the actual ratio instead of a fixed
# row of 5, so a "1 in 3" and a "1 in 8" visibly differ. n_total is capped
# (display_max) since a literal "1 in 60" would otherwise draw 60 icons;
# past the cap it shows display_max icons with n_affected scaled the same
# way, which is an approximation but keeps the pictogram legible.

people_icons <- function(n_total, n_affected = 1, icon_svg, display_max = 10) {
  n_total <- max(1, round(n_total))
  n_affected <- max(0, min(n_affected, n_total))
  if (n_total > display_max) {
    n_affected <- max(1, round(n_affected * display_max / n_total))
    n_total <- display_max
  }
  affected <- sprintf('<span class="people-icon people-icon--affected">%s</span>', icon_svg)
  unaffected <- sprintf('<span class="people-icon people-icon--muted">%s</span>', icon_svg)
  paste0(
    paste(rep(affected, n_affected), collapse = ""),
    paste(rep(unaffected, n_total - n_affected), collapse = "")
  )
}

# ---- Horizontal bar row ----------------------------------------------------

bar_row <- function(label, pct, display_value) {
  sprintf(
    '<div class="bar-row">
      <div class="bar-label-row"><span>%s</span><strong>%s</strong></div>
      <div class="bar-track"><div class="bar-fill" style="width:%s%%"></div></div>
    </div>',
    label, display_value, fmt_num(pct, 1)
  )
}

# ---- Land structure card rows ----------------------------------------------

land_change_row <- function(label, change_ratio) {
  is_increase <- change_ratio >= 0
  arrow_svg <- if (is_increase) ARROW_UP_SVG else ARROW_DOWN_SVG
  arrow_class <- if (is_increase) "arrow-up" else "arrow-down"
  sprintf(
    '<div class="change-row">
      <div class="change-row-label">%s</div>
      <div class="change-row-value">
        <span class="%s">%s</span><strong>%s%%</strong>
        <span class="change-row-dots"></span>
      </div>
    </div>',
    label, arrow_class, arrow_svg, fmt_num(abs(change_ratio), 1)
  )
}

ag_comp_row <- function(label, pct, change_ratio, since_year, latest_year, icon_html) {
  sprintf(
    '<div class="ag-comp-row">
      <div>
        <div class="ag-comp-label">%s</div>
        <div class="change-row-value"><span class="%s">%s</span><strong>%s%%</strong></div>
        <div class="ag-comp-subtitle">(%s&ndash;%s)</div>
      </div>
      <div class="ag-comp-icon">%s</div>
      <div class="ag-comp-value">%s%%</div>
    </div>',
    label, if (change_ratio >= 0) "arrow-up" else "arrow-down",
    if (change_ratio >= 0) ARROW_UP_SVG else ARROW_DOWN_SVG, fmt_num(abs(change_ratio), 1),
    since_year, latest_year, icon_html, fmt_num(pct, 0)
  )
}

# ---- Donut / ring indicator -------------------------------------------------
# pct: 0-100 value driving the ring fill (relative to a fixed 100 scale unless
# max_scale is supplied, e.g. to show progress toward a small SDG target band)

donut_svg <- function(pct, label, value_label, target_note = NULL, is_target_met = FALSE,
                       color = "currentColor", max_scale = 100, size = 100, stroke = 10) {
  r <- (size - stroke) / 2
  circumference <- 2 * pi * r
  frac <- max(0, min(1, pct / max_scale))
  dash <- circumference * frac
  gap <- circumference - dash

  value_html <- if (is_target_met) {
    sprintf('<div class="donut-value is-target">%s</div>', value_label)
  } else {
    sprintf('<div class="donut-value">%s</div>', value_label)
  }

  target_html <- if (is.null(target_note)) "" else sprintf('<div class="donut-target">%s</div>', target_note)

  sprintf(
    '<div class="donut-item">
      <div class="donut-svg-wrap">
        <svg viewBox="0 0 %1$s %1$s">
          <circle cx="%2$s" cy="%2$s" r="%3$s" fill="none" stroke="#E0E0E0" stroke-width="%4$s"/>
          <circle cx="%2$s" cy="%2$s" r="%3$s" fill="none" stroke="%5$s" stroke-width="%4$s"
                  stroke-dasharray="%6$s %7$s" stroke-linecap="round"
                  transform="rotate(-90 %2$s %2$s)"/>
        </svg>
        %8$s
      </div>
      <div class="donut-label">%9$s</div>
      %10$s
    </div>',
    size, size / 2, r, stroke, color, fmt_num(dash, 1), fmt_num(gap, 1),
    value_html, label, target_html
  )
}

# ---- Multi-segment donut (land structure / composition breakdown) --------
# One ring split into len(values) arc segments via stroke-dasharray +
# stroke-dashoffset per segment (the offset walks each segment's start
# point around the circle by the cumulative length of the ones before it).

multi_donut_svg <- function(values, colors, center_value, center_label,
                             size = 220, stroke = 38) {
  r <- (size - stroke) / 2
  cx <- size / 2
  circumference <- 2 * pi * r
  total <- sum(values)
  offset <- 0
  segs <- character(length(values))
  for (i in seq_along(values)) {
    dash <- circumference * (values[i] / total)
    segs[i] <- sprintf(
      '<circle cx="%1$s" cy="%1$s" r="%2$s" fill="none" stroke="%3$s" stroke-width="%4$s"
                stroke-dasharray="%5$s %6$s" stroke-dashoffset="%7$s"
                transform="rotate(-90 %1$s %1$s)"/>',
      cx, r, colors[i], stroke, fmt_num(dash, 2), fmt_num(circumference - dash, 2), fmt_num(-offset, 2)
    )
    offset <- offset + dash
  }
  sprintf(
    '<div class="multi-donut">
      <svg viewBox="0 0 %1$s %1$s">%2$s</svg>
      <div class="multi-donut-center"><div class="multi-donut-label">%3$s</div><div class="multi-donut-value">%4$s</div></div>
    </div>',
    size, paste(segs, collapse = ""), center_label, center_value
  )
}

# ---- Stacked area chart (emissions by source over time) -------------------
# series: list of list(label=, color=, values=) in bottom-to-top stacking
# order, all aligned to the same `years` vector.

stacked_area_svg <- function(years, series, width = 460, height = 220) {
  n <- length(years)
  margin <- list(left = 12, right = 12, top = 12, bottom = 32)
  plot_w <- width - margin$left - margin$right
  plot_h <- height - margin$top - margin$bottom
  x_at <- function(i) margin$left + (i - 1) / (n - 1) * plot_w

  totals <- Reduce(`+`, lapply(series, function(s) s$values))
  y_max <- max(totals) * 1.1
  y_at <- function(v) margin$top + plot_h - (v / y_max) * plot_h

  cum_prev <- rep(0, n)
  layers <- character(length(series))
  for (s in seq_along(series)) {
    cum_now <- cum_prev + series[[s]]$values
    top_pts <- paste(sprintf("%s,%s", sapply(seq_len(n), x_at), fmt_num(y_at(cum_now), 2)), collapse = " ")
    bottom_pts <- paste(sprintf("%s,%s", sapply(rev(seq_len(n)), x_at), fmt_num(y_at(rev(cum_prev)), 2)), collapse = " ")
    layers[s] <- sprintf('<polygon points="%s %s" fill="%s" fill-opacity="0.85"/>', top_pts, bottom_pts, series[[s]]$color)
    cum_prev <- cum_now
  }

  x_labels <- character(n)
  for (i in seq_len(n)) {
    if (i == 1 || i == n || years[i] %% 2 == 0) {
      x_labels[i] <- sprintf('<text x="%s" y="%s" font-size="9" fill="#9CA3AF" text-anchor="middle">%s</text>', x_at(i), height - 6, years[i])
    }
  }

  legend <- paste(mapply(function(s, idx) {
    sprintf(
      '<span class="stacked-legend-item"><span class="stacked-legend-swatch" style="background:%s"></span>%s</span>',
      s$color, s$label
    )
  }, series, seq_along(series)), collapse = "")

  sprintf(
    '<svg viewBox="0 0 %s %s" class="stacked-area-svg">%s%s</svg>
     <div class="stacked-legend">%s</div>',
    width, height, paste(layers, collapse = ""), paste(x_labels, collapse = ""), legend
  )
}

# ---- Simple vertical bar chart with an optional benchmark line ------------

simple_bar_chart_svg <- function(labels, values, color, benchmark = NULL, benchmark_label = NULL,
                                  width = 300, height = 170) {
  n <- length(values)
  margin <- list(left = 28, right = 8, top = 18, bottom = 22)
  plot_w <- width - margin$left - margin$right
  plot_h <- height - margin$top - margin$bottom
  y_max <- max(c(values, benchmark), na.rm = TRUE) * 1.15
  y_at <- function(v) margin$top + plot_h - (v / y_max) * plot_h
  slot_w <- plot_w / n
  bar_w <- slot_w * 0.45

  bars <- character(n)
  x_labels <- character(n)
  for (i in seq_len(n)) {
    x_center <- margin$left + (i - 0.5) * slot_w
    bar_h <- plot_h - (y_at(values[i]) - margin$top)
    bars[i] <- sprintf(
      '<rect x="%s" y="%s" width="%s" height="%s" fill="%s" rx="2"/>',
      fmt_num(x_center - bar_w / 2, 2), fmt_num(y_at(values[i]), 2), fmt_num(bar_w, 2), fmt_num(bar_h, 2), color
    )
    x_labels[i] <- sprintf(
      '<text x="%s" y="%s" font-size="10" fill="#4B5563" text-anchor="middle">%s</text>',
      fmt_num(x_center, 2), height - 4, labels[i]
    )
  }

  y0 <- fmt_num(y_at(0), 2)
  y_top <- fmt_num(margin$top, 2)
  axis <- sprintf(
    '<line x1="%1$s" y1="%2$s" x2="%1$s" y2="%3$s" stroke="#D1D5DB" stroke-width="1"/>
     <text x="%4$s" y="%3$s" font-size="9" fill="#9CA3AF" text-anchor="end">%5$s</text>
     <text x="%4$s" y="%2$s" font-size="9" fill="#9CA3AF" text-anchor="end">0.0</text>',
    margin$left, y0, y_top, margin$left - 4, fmt_num(y_max / 1.15, 1)
  )

  bench_html <- if (is.null(benchmark)) "" else sprintf(
    '<line x1="%1$s" y1="%2$s" x2="%3$s" y2="%2$s" stroke="#F5A623" stroke-width="2"/>',
    margin$left, fmt_num(y_at(benchmark), 2), width - margin$right
  )

  sprintf(
    '<svg viewBox="0 0 %s %s" class="simple-bar-svg">%s%s%s%s</svg>',
    width, height, axis, paste(bars, collapse = ""), bench_html, paste(x_labels, collapse = "")
  )
}

# ---- Horizontal gauge bar (e.g. Gini index) --------------------------------

gauge_bar_svg <- function(value, min_val, max_val, width = 320, height = 40, marker_color = "currentColor") {
  margin <- list(left = 4, right = 4)
  track_w <- width - margin$left - margin$right
  frac <- max(0, min(1, (value - min_val) / (max_val - min_val)))
  marker_x <- margin$left + frac * track_w
  track_y <- 22
  track_h <- 10
  value_label_x <- min(max(marker_x, margin$left + 10), width - margin$right - 10)
  sprintf(
    '<svg viewBox="0 0 %1$s %2$s" class="gauge-bar-svg">
      <text x="%3$s" y="14" font-size="10" fill="#6B7280" text-anchor="start">%4$s</text>
      <text x="%5$s" y="14" font-size="10" fill="#6B7280" text-anchor="end">%6$s</text>
      <text x="%7$s" y="14" font-size="12" font-weight="700" fill="%8$s" text-anchor="middle">%9$s</text>
      <rect x="%3$s" y="%10$s" width="%11$s" height="%12$s" rx="5" fill="#D9D9D9"/>
      <rect x="%13$s" y="%14$s" width="3" height="%15$s" fill="%8$s"/>
    </svg>',
    width, height, margin$left, min_val, width - margin$right, max_val,
    fmt_num(value_label_x, 2), marker_color, fmt_num(value, 0),
    track_y, track_w, track_h,
    fmt_num(marker_x - 1.5, 2), track_y - 4, track_h + 8
  )
}

# ---- Misc formatting helpers used by the real {targets}-pipeline data -----

# "8" -> "8th", "12" -> "12th", "41" -> "41st" (11-13 are the th-exceptions).
ordinal <- function(n) {
  n <- as.integer(round(n))
  suffix <- ifelse(
    n %% 100 %in% 11:13, "th",
    c("th", "st", "nd", "rd", "th", "th", "th", "th", "th", "th")[n %% 10 + 1]
  )
  paste0(n, suffix)
}

# Icon of a ranked product: a placeholder for now. icon_for_item() keeps the
# intended file name, so the real icon can be put back in icon_img().
icon_for_item <- function(name) {
  n <- tolower(name)
  if (grepl("cereal", n)) return("cereals.png")
  if (grepl("fruit", n)) return("fruit.png")
  if (grepl("vegetable", n)) return("vegetables.png")
  if (grepl("root|tuber|potato", n)) return("potato.png")
  if (grepl("poultry|chicken", n)) return("chicken.png")
  if (grepl("pig", n)) return("pig.png")
  if (grepl("cattle", n)) return("cattle.png")
  if (grepl("milk", n)) return("milk.svg")
  if (grepl("egg", n)) return("eggs.png")
  paste0(gsub("[^a-z]+", "-", n), ".png")
}

ranking_icon_html <- function(item_name, icons_dir = NULL, icons_href = NULL) {
  icon_img(icon_for_item(item_name))
}
