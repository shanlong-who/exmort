# Build the public national monthly series from one checked-out calculator revision.
library(openxlsx)
library(jsonlite)
source(".github/dashboard/surveillance.R")
source(Sys.getenv("MONITOR_ENGINE", "inst/app/modules/exmort_core.R"))
stopifnot(identical(exmort_engine, "monthly-1"))

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L, grepl("^[a-f0-9]{40}$", args[1]))
root <- "inst/app/XLSX/public"
catalog <- read.csv(file.path(root, "catalog.csv"), na.strings = "", check.names = FALSE)
countries <- c("AUS", "BRN", "IDN", "JPN", "KOR", "MNG", "MYS", "NIU", "NZL", "PHL", "SGP", "TUV")
catalog <- subset(catalog, Collection %in% c("Default", "Supplementary"))
stopifnot(nrow(catalog) == length(countries), setequal(catalog$ISO3, countries),
          setequal(catalog$ISO3[catalog$Collection == "Supplementary"], c("IDN", "NIU")))
catalog <- catalog[match(countries, catalog$ISO3), ]
fields <- c("ISO3", "Country", "Collection", "First", "Last", "Months", "Basis", "Source", "Notes")
stopifnot(all(fields %in% names(catalog)), !anyNA(catalog[fields]),
          all(grepl("^https?://", catalog$Source)))

read_country <- function(i) {
  row <- catalog[i, ]
  iso <- row$ISO3
  stopifnot(row$File == paste0(iso, ".xlsx"))
  path <- file.path(root, row$File)
  data <- read.xlsx(path, sheet = "National level")
  stopifnot(all(c("ISO3", "AREA", "SEX", "AGE_GROUP", "CAUSE", "WM_IDENTIFIER",
                  "YEAR", "PERIOD", "NO_DEATHS") %in% names(data)),
            identical(unique(data$ISO3), iso), identical(unique(data$WM_IDENTIFIER), "Month"))
  age <- if (iso == "NZL") "All ages (sum of rounded cells)" else "Total"
  totals <- subset(data, AREA == "National level" & tolower(SEX) == "total" &
                     AGE_GROUP == age & CAUSE == "Total")
  totals <- totals[order(totals$YEAR, totals$PERIOD), ]
  months <- format(seq(as.Date(paste0(row$First, "-01")), as.Date(paste0(row$Last, "-01")),
                       by = "month"), "%Y-%m")
  stopifnot(identical(months, sprintf("%04d-%02d", totals$YEAR, totals$PERIOD)),
            length(months) == row$Months, is.numeric(totals$NO_DEATHS),
            all(is.finite(totals$NO_DEATHS)), all(totals$NO_DEATHS >= 0),
            all(totals$NO_DEATHS == floor(totals$NO_DEATHS)))
  if (row$Collection == "Default") {
    stopifnot(all(sprintf("%04d-%02d", rep(2017:2019, each = 12), 1:12) %in% months),
              "2020-01" %in% months)
  }
  meta <- read.xlsx(path, sheet = "Sources")
  required <- c("Publisher", "Date basis", "Status", "Coverage", "Source retrieved")
  info <- setNames(meta$Value, meta$Field)
  urls <- unname(info[grepl("^Source [0-9]+$", names(info))])
  stopifnot(!anyDuplicated(meta$Field), all(required %in% names(info)),
            all(!is.na(info[required]) & nzchar(info[required])),
            identical(info[["Coverage"]], paste(row$First, "to", row$Last)),
            length(urls) > 0L, all(grepl("^https?://", urls)))
  list(deaths = unname(totals$NO_DEATHS), publisher = info[["Publisher"]],
       basis = info[["Date basis"]], status = info[["Status"]],
       retrieved = info[["Source retrieved"]], urls = as.list(urls))
}

series <- setNames(lapply(seq_along(countries), read_country), countries)
fit_country <- function(iso) {
  row <- catalog[catalog$ISO3 == iso, ]
  dates <- seq(as.Date(paste0(row$First, "-01")), by = "month", length.out = row$Months)
  d <- data.frame(YEAR = as.integer(format(dates, "%Y")), PERIOD = as.integer(format(dates, "%m")),
                  NO_DEATHS = series[[iso]]$deaths)
  base <- subset(d, YEAR %in% 2017:2019)
  target <- subset(d, YEAR >= 2020)
  stopifnot(nrow(base) == 36L, nrow(target) > 0L, max(dates) < as.Date(format(Sys.Date(), "%Y-%m-01")))
  predict_model <- function(model) {
    fit <- exmort_predict(exmort_fit(base, model), target)
    stopifnot(all(is.finite(as.matrix(fit))), all(fit$EXP_DEATHS > 0),
              all(fit$LOWER_LIMIT <= fit$EXP_DEATHS & fit$EXP_DEATHS <= fit$UPPER_LIMIT))
    fit
  }
  list(reference=reference_paths(d),monitor = monitor_fits(d), nb = predict_model("nb"), historical = predict_model("historical"))
}
modelled <- catalog$ISO3[catalog$Collection == "Default"]
fits <- setNames(lapply(modelled, fit_country), modelled)
reference <- lapply(fits,function(x) x$reference)
surveillance <- lapply(fits, function(x) x$monitor)
fits <- lapply(fits, function(x) x[c("nb","historical")])
publication <- list(reference=reference, screen_version = "rolling-1", surveillance = surveillance, schema = 1L, revision = args[1], catalog = catalog[fields], series = series,
                    engine = exmort_engine, predictions = fits, baseline = c(2017L, 2019L),
                    published = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
write_json(publication,
           args[2], auto_unbox = TRUE, digits = NA)
message(length(countries), " countries, ", sum(catalog$Months), " national monthly observations.")
