# =============================================================================
# Step 4. Render the General Factsheet for every country
# =============================================================================
#
# Input   data/2_processed/db-general_factsheet-countries.rds
#           (from R/2-Transform-country.R)
#         report/template/general_factsheet/general_factsheet_report.qmd
# Output  output/general_factsheet_report/<iso3c>.html   (e.g. CHL.html)
#         output/general_factsheet_report/render_log.csv  (one row per country)
#
# Test mode (test_outcome = N): the countries are chosen from
# data/2_processed/status_overview.csv to check the page of Outcome N:
#   - CHL, the country of the designs
#   - the country with the most and the one with the least data in Outcome N
#   - for each section of Outcome N (first letter of the block, a, b, ...)
#     with countries that have no data in the whole section: the one of them
#     with the most data in the rest of the outcome
# Output in output/outcome<N>_test/, with test_countries.csv (why each
# country was chosen) and the status badges shown.
#
# A country that fails is written to the log and the others still run.
#
# Run from the project (afsdp_template.Rproj).
# Packages: here, quarto (and Quarto itself installed)
# =============================================================================

library(here)
library(quarto)


# ---- 1. Settings: change these ----------------------------------------------

template  <- here("report", "template", "general_factsheet", "general_factsheet_report.qmd")
data_file <- here("data", "2_processed", "db-general_factsheet-countries.rds")
out_dir   <- here("output", "general_factsheet_report")

# NULL = all countries in the data; or a list such as c("CHL", "FRA")
countries <- c("CHL", "CHN")
# countries <- NULL

# TRUE = skip countries with no data at all (e.g. Antarctica)
skip_no_data <- FALSE

# TRUE = show the status of every block in the report (for checking)
show_status <- FALSE

# Test mode: NULL = off; a number (e.g. 4) = test countries for that outcome
# ("outcomeC" for the cross-cutting page). Overrides countries and out_dir.
test_outcome <- NULL
status_file  <- here("data", "2_processed", "status_overview.csv")


# ---- 2. Countries -------------------------------------------------------------

if (!file.exists(data_file)) stop(data_file, " not found: run R/2-Transform-country.R first.")
db <- readRDS(data_file)

if (is.null(countries)) countries <- sort(names(db))

#' Test countries of one outcome, with the reason of each choice
test_countries <- function(outcome, status_file) {
  if (!file.exists(status_file)) stop(status_file, " not found: run R/2-Transform-country.R first.")
  st <- read.csv(status_file, stringsAsFactors = FALSE, na.strings = "", encoding = "UTF-8")
  names(st)[1] <- "iso3c"   # drop a byte order mark, if any
  st <- st[st$outcome == outcome, ]
  if (nrow(st) == 0) stop("No blocks of ", outcome, " in ", status_file)
  st$shown <- st$status %in% c("ok", "partial", "threshold")
  st$section <- substr(st$block, 1, 1)

  score <- aggregate(cbind(shown, ok = status == "ok") ~ iso3c, data = st, FUN = sum)
  score <- score[order(-score$shown, -score$ok, score$iso3c), ]
  n_blocks <- length(unique(st$block))
  # most and least data among the other countries, so that each pick adds one
  others <- score[score$iso3c != "CHL", ]
  most <- others[1, ]
  least <- others[nrow(others), ]
  picks <- data.frame(
    iso3c = c("CHL", most$iso3c, least$iso3c),
    reason = c("country of the designs",
               sprintf("most data (%d of %d blocks)", most$shown, n_blocks),
               sprintf("least data (%d of %d blocks)", least$shown, n_blocks))
  )

  for (sec in sort(unique(st$section))) {
    by_country <- aggregate(shown ~ iso3c, data = st[st$section == sec, ], FUN = sum)
    empty <- by_country$iso3c[by_country$shown == 0]
    if (length(empty) == 0) {
      message("Section ", sec, ": every country has some data")
      next
    }
    # prefer a country not chosen yet
    cand <- score[score$iso3c %in% empty, ]
    cand <- rbind(cand[!cand$iso3c %in% picks$iso3c, ], cand[cand$iso3c %in% picks$iso3c, ])
    best <- cand[1, ]
    picks <- rbind(picks, data.frame(
      iso3c = best$iso3c,
      reason = sprintf("no data in section %s (%d countries like this); %d of %d blocks elsewhere",
                       toupper(sec), length(empty), best$shown, n_blocks)
    ))
  }
  # one row per country, the reasons together
  out <- aggregate(reason ~ iso3c, data = picks, FUN = function(x) paste(unique(x), collapse = "; "))
  out <- out[match(unique(picks$iso3c), out$iso3c), ]
  rownames(out) <- NULL
  out
}

if (!is.null(test_outcome)) {
  outcome_name <- if (is.numeric(test_outcome)) paste0("outcome", test_outcome) else test_outcome
  picks <- test_countries(outcome_name, status_file)
  countries <- picks$iso3c
  out_dir <- here("output", sprintf("%s_test", outcome_name))
  show_status <- TRUE
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  write.csv(picks, file.path(out_dir, "test_countries.csv"), row.names = FALSE)
  message("Test countries of ", outcome_name, ":")
  for (i in seq_len(nrow(picks))) message("  ", picks$iso3c[i], ": ", picks$reason[i])
}

unknown <- setdiff(countries, names(db))
if (length(unknown) > 0) stop("Not in the data: ", paste(unknown, collapse = ", "))

if (skip_no_data) {
  has_data <- vapply(countries, function(iso) isTRUE(db[[iso]]$meta$has_data), logical(1))
  countries <- countries[has_data]
}
rm(db)

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)


# ---- 3. Render ----------------------------------------------------------------

# Quarto writes the report next to the template; it is then moved to out_dir.
# (Giving the output path directly fails with embed-resources in some Quarto
# versions.)
rendered <- file.path(dirname(template), "general_factsheet_report.html")

render_country <- function(iso) {
  start <- Sys.time()
  out_file <- file.path(out_dir, paste0(iso, ".html"))

  result <- tryCatch({
    if (file.exists(rendered)) file.remove(rendered)
    quarto_render(
      template,
      execute_params = list(iso3c = iso, show_status = show_status),
      quiet = TRUE
    )
    if (!file.exists(rendered)) stop("Quarto did not create the report")
    if (!file.copy(rendered, out_file, overwrite = TRUE)) stop("Could not write ", out_file)
    file.remove(rendered)
    list(status = "ok", message = "")
  }, error = function(e) {
    list(status = "error", message = conditionMessage(e))
  })

  data.frame(
    iso3c = iso,
    status = result$status,
    file = if (result$status == "ok") basename(out_file) else "",
    seconds = round(as.numeric(difftime(Sys.time(), start, units = "secs")), 1),
    message = result$message
  )
}

message("Rendering ", length(countries), " countries to ", out_dir, " ...")
log <- vector("list", length(countries))
for (i in seq_along(countries)) {
  log[[i]] <- render_country(countries[i])
  message(sprintf("[%d/%d] %s: %s", i, length(countries), countries[i], log[[i]]$status))
}
log <- do.call(rbind, log)


# ---- 4. Log -------------------------------------------------------------------

write.csv(log, file.path(out_dir, "render_log.csv"), row.names = FALSE, na = "")

message(sum(log$status == "ok"), " rendered, ", sum(log$status == "error"), " failed.")
if (any(log$status == "error")) {
  warning("Failed: ", paste(log$iso3c[log$status == "error"], collapse = ", "),
          ". See render_log.csv")
}
