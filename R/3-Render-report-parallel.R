# =============================================================================
# Step 4 (parallel). Render the General Factsheet with several workers
# =============================================================================
#
# Same result as R/3-Render-report.R, but several countries are rendered at
# the same time, one per worker (separate R processes, package parallel).
#
# Input   data/2_processed/db-general_factsheet-countries.rds
#           (from R/2-Transform-country.R)
#         report/template/general_factsheet/   (template, assets)
# Output  output/general_factsheet_report/<iso3c>.html   (e.g. CHL.html)
#         output/general_factsheet_report/render_log.csv  (one row per country)
#
# How it works
#   Quarto always writes the report next to the template, so two renders of
#   the same template would overwrite each other. Each worker therefore gets
#   its own copy of the template folder in out_dir/_workers/worker-<n>/ (inside
#   the project, so that here() still finds the project root). The copies are
#   deleted at the end.
#
# A country that fails is written to the log and the others still run.
#
# Run from the project (afsdp-factsheet-general.Rproj).
# Packages: here, quarto, parallel (and Quarto itself installed)
# =============================================================================

library(here)
library(quarto)
library(parallel)


# ---- 1. Settings: change these ----------------------------------------------

template_dir <- here("report", "template", "general_factsheet")
template_qmd <- "general_factsheet_report.qmd"
data_file    <- here("data", "2_processed", "db-general_factsheet-countries.rds")
out_dir      <- here("output", "general_factsheet_report")

# NULL = all countries in the data; or a list such as c("CHL", "FRA")
countries <- NULL

# TRUE = skip countries with no data at all
skip_no_data <- FALSE

# TRUE = show the status of every block in the report (for checking)
show_status <- FALSE

# Number of workers. Each render also starts its own R session, so keep some
# cores and memory free: by default all cores but one, at most 8.
n_workers <- min(8, max(1, detectCores(logical = FALSE) - 1))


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

if (length(countries) == 0) stop("No country to render.")
n_workers <- min(n_workers, length(countries))

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)


# ---- 3. One copy of the template per worker ---------------------------------

work_root <- file.path(out_dir, "_workers")
unlink(work_root, recursive = TRUE)

worker_dirs <- file.path(work_root, sprintf("worker-%02d", seq_len(n_workers)))
for (d in worker_dirs) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(template_dir, template_qmd), d)
  file.copy(file.path(template_dir, "assets"), d, recursive = TRUE)
}

# Countries dealt out to the workers in turn (CHL, FRA, ... -> 1, 2, ...), so
# that each worker gets a mix of countries
jobs <- split(countries, rep_len(seq_len(n_workers), length(countries)))
jobs <- lapply(seq_along(jobs), function(i) list(dir = worker_dirs[i], countries = jobs[[i]]))


# ---- 4. Render ------------------------------------------------------------------

#' Render the countries of one job in its own template copy; returns the log
render_job <- function(job, template_qmd, out_dir, show_status) {
  qmd <- file.path(job$dir, template_qmd)
  rendered <- sub("\\.qmd$", ".html", qmd)

  rows <- lapply(job$countries, function(iso) {
    start <- Sys.time()
    out_file <- file.path(out_dir, paste0(iso, ".html"))
    result <- tryCatch({
      if (file.exists(rendered)) file.remove(rendered)
      quarto::quarto_render(
        qmd,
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
      worker = basename(job$dir),
      message = result$message
    )
  })
  do.call(rbind, rows)
}

message("Rendering ", length(countries), " countries with ", n_workers, " workers to ", out_dir, " ...")
t0 <- Sys.time()

cl <- makeCluster(n_workers)
log <- tryCatch({
  results <- parLapply(cl, jobs, render_job,
                       template_qmd = template_qmd, out_dir = out_dir, show_status = show_status)
  do.call(rbind, results)
}, finally = {
  stopCluster(cl)
  unlink(work_root, recursive = TRUE)
})

log <- log[order(log$iso3c), ]


# ---- 5. Log -------------------------------------------------------------------

write.csv(log, file.path(out_dir, "render_log.csv"), row.names = FALSE, na = "")

message(sum(log$status == "ok"), " rendered, ", sum(log$status == "error"), " failed, in ",
        format(round(Sys.time() - t0, 1)), ".")
if (any(log$status == "error")) {
  warning("Failed: ", paste(log$iso3c[log$status == "error"], collapse = ", "),
          ". See render_log.csv")
}
