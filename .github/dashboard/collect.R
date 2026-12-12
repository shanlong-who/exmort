# Collect agency data in an ephemeral workspace. Only calculator-approved totals go public.
source(".github/dashboard/agency_sources.R")
args <- commandArgs(trailingOnly = TRUE)
snapshot <- jsonlite::read_json(args[1], simplifyVector = TRUE)
registry <- official_source_registry()
ids <- registry$iso3[registry$enabled]
check_source <- function(iso) {
  message("Checking ", iso)
  checked <- format(Sys.time(), "%Y-%m-%d %H:%M UTC", tz = "UTC")
  tryCatch({
    result <- fetch_official_data(iso, tempdir())
    d <- result$data
    dates <- as.Date(sprintf("%04d-%02d-01", d$YEAR, d$PERIOD))
    stopifnot(all(d$ISO3 == iso), identical(dates, seq(min(dates), max(dates), by = "month")))
    row <- snapshot$catalog[snapshot$catalog$ISO3 == iso, ]
    months <- seq(as.Date(paste0(row$First, "-01")), by = "month", length.out = row$Months)
    old <- snapshot$series[[iso]]$deaths
    overlap <- intersect(as.character(dates), as.character(months))
    stopifnot(length(overlap) > 0L)
    changes <- sum(d$NO_DEATHS[match(overlap, as.character(dates))] != old[match(overlap, as.character(months))])
    extra <- sum(dates > max(months))
    status <- if (max(dates) < max(months)) "Earlier coverage" else if (extra || changes) "Review release" else "Matched"
    data.frame(iso, checked, exact = identical(dates, months) && changes == 0L,
               last = format(max(dates), "%Y-%m"), changes, extra, status)
  }, error = function(e) {
    message("::warning::", iso, " retrieval or validation failed. Retaining the published series.")
    message(conditionMessage(e))
    data.frame(iso, checked, exact = FALSE, last = NA_character_, changes = NA_integer_, extra = NA_integer_, status = "Check failed")
  })
}
checks <- bind_rows(lapply(ids, check_source))
print(checks)
write_json(checks, args[2], na = "null", auto_unbox = TRUE)
report <- Sys.getenv("GITHUB_STEP_SUMMARY")
if (nzchar(report)) {
  cat("### Agency collection\n\n", "|Series|Last month|Revisions|New months|Status|\n",
      "|---|---|---|---|---|\n", sep = "", file = report, append = TRUE)
  for (i in seq_len(nrow(checks))) {
    cat("|", paste(checks[i, c("iso", "last", "changes", "extra", "status")], collapse = "|"), "|\n",
        file = report, append = TRUE, sep = "")
  }
}
if (any(checks$status == "Check failed")) quit(status = 2L)
