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


# ---- 2. Countries -------------------------------------------------------------

if (!file.exists(data_file)) stop(data_file, " not found: run R/2-Transform-country.R first.")
db <- readRDS(data_file)

if (is.null(countries)) countries <- sort(names(db))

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
