# Official all-cause mortality sources. Only verified parsers are enabled.
library(dplyr)
library(tibble)
library(httr2)
library(jsonlite, exclude = "validate")
library(xml2)
library(rvest)
library(openxlsx)

calculator_catalog <- read.csv("inst/app/XLSX/public/catalog.csv", na.strings = "")

official_source_registry <- function() {
  tibble::tribble(
    ~iso3, ~country, ~access, ~enabled, ~basis, ~notes, ~website,
    "AUS", "Australia", "Official XLSX", TRUE, "Month of occurrence",
    "ABS all deaths, including doctor-certified and coroner-referred deaths. Provisional counts are revised.",
    "https://www.abs.gov.au/statistics/health/causes-death/provisional-mortality-statistics/latest-release",
    "FJI", "Fiji", "Manual upload", FALSE, "Not verified",
    "Official vital statistics reports and a data portal exist; a continuous monthly all-cause series has not been verified.",
    "https://www.statsfiji.gov.fj/statistics/social-statistics/vital-statistics/",
    "JPN", "Japan", "API registration required", FALSE, "Depends on selected e-Stat table",
    "e-Stat requires an application ID. A table-specific connector must be validated with that credential before activation.",
    "https://www.e-stat.go.jp/api/",
    "KOR", "South Korea", "API registration required", FALSE, "Depends on selected KOSIS table",
    "KOSIS provides an Open API requiring a key. A table-specific connector must be validated before activation.",
    "https://kosis.kr/openapi/",
    "MNG", "Mongolia", "Public PxWeb API", TRUE, "Month of Ministry of Health report",
    "NSO table DT_NSO_2100_027V2: national total. Available from January 2016; values are monthly, not cumulative.",
    "https://data.1212.mn/pxweb/en/NSO/NSO__Education,%20health__Births,%20deaths/DT_NSO_2100_027V2.px/",
    "MYS", "Malaysia", "Annual API only verified", FALSE, "Annual registered deaths",
    "OpenDOSM/data.gov.my offers annual deaths. Annual totals cannot supply a monthly or weekly baseline.",
    "https://data.gov.my/data-catalogue/deaths",
    "NZL", "New Zealand", "Official XLSX", TRUE, "Month of registration",
    "National total is the sum of published age/sex cells for ethnicity Total. Cells are randomly rounded; totals are approximate. Includes non-residents.",
    "https://www.stats.govt.nz/topics/births-and-deaths/",
    "PHL", "Philippines", "Public PxWeb API", TRUE, "Month of occurrence",
    "The verified current tables contain 2023-2024. Download is available, but historical baseline coverage may be insufficient for analysis. No unverified historical data are appended.",
    "https://openstat.psa.gov.ph/API-Documentation",
    "SGP", "Singapore", "Public JSON API", TRUE, "Month of registration",
    "SingStat M810121, published total deaths. Preliminary recent counts may be revised.",
    "https://tablebuilder.singstat.gov.sg/table/TS/M810121"
  )
}

official_request <- function(url, body = NULL, path = NULL) {
  req <- httr2::request(url) |>
    httr2::req_user_agent("EM-dashboard/1.0 (official public mortality statistics)") |>
    httr2::req_timeout(45) |>
    httr2::req_retry(max_tries = 2, max_seconds = 75, retry_on_failure = TRUE)
  if (!is.null(body)) req <- httr2::req_body_json(req, body)
  httr2::req_perform(req, path = path)
}

official_json <- function(url, body = NULL) {
  response <- official_request(url, body)
  text <- sub("^\ufeff", "", httr2::resp_body_string(response))
  jsonlite::fromJSON(text, simplifyVector = FALSE)
}

official_number <- function(x) {
  x <- trimws(as.character(x))
  missing <- is.na(x) | x %in% c("", "..", "...", "-", "\u2014", "na", "NA", "N.A.")
  value <- suppressWarnings(as.numeric(gsub(",", "", x, fixed = TRUE)))
  if (any(is.na(value) & !missing)) stop("The source contains an unrecognised count or suppression marker.")
  value
}

official_monthly <- function(iso3, year, month, deaths, source_url) {
  registry <- official_source_registry()
  country <- registry$country[match(iso3, registry$iso3)]
  if (is.na(country)) country <- calculator_catalog$Country[match(iso3, calculator_catalog$ISO3)]
  if (is.na(country)) stop("Unknown country code.")
  tibble::tibble(
    COUNTRY = country, ISO3 = iso3, WM_IDENTIFIER = "Month",
    YEAR = as.integer(year), PERIOD = as.integer(month),
    SEX = "Total", AGE_GROUP = "Total", AREA = "Total", CAUSE = "Total",
    NO_DEATHS = official_number(deaths),
    DATE_TO_SPECIFY_WEEK = NA_character_, SE_IDENTIFIER = "ACM",
    SOURCE = paste("Official", iso3), source_file = source_url,
    DATA_BASIS = registry$basis[match(iso3, registry$iso3)]
  )
}

validate_official_data <- function(data) {
  required <- c("ISO3", "YEAR", "PERIOD", "NO_DEATHS", "WM_IDENTIFIER", "AREA", "SEX", "AGE_GROUP", "CAUSE")
  if (!all(required %in% names(data)) || !nrow(data)) stop("The source returned no usable mortality data.")
  if (anyNA(data[c("ISO3", "YEAR", "PERIOD")])) stop("Missing country or time identifiers.")
  if (any(data$WM_IDENTIFIER != "Month" | data$PERIOD < 1 | data$PERIOD > 12)) stop("Expected monthly counts with periods 1 to 12.")
  if (any(!is.finite(data$NO_DEATHS) | data$NO_DEATHS < 0)) stop("Missing, suppressed or negative counts: analysis was not run.")
  if (any(abs(data$NO_DEATHS - round(data$NO_DEATHS)) > 1e-7)) stop("Expected numbers of deaths, not rates.")
  keys <- c("ISO3", "YEAR", "PERIOD", "SEX", "AGE_GROUP", "AREA", "CAUSE")
  if (anyDuplicated(data[keys])) stop("Duplicate country/month observations in the official source.")
  data <- dplyr::arrange(data, YEAR, PERIOD)
  dates <- as.Date(sprintf("%04d-%02d-01", data$YEAR, data$PERIOD))
  if (any(dates >= as.Date(format(Sys.Date(), "%Y-%m-01")))) stop("The source includes an incomplete current or future month.")
  data
}

parse_singstat <- function(payload, url) {
  if (!identical(payload$StatusCode, 200L) && !identical(payload$StatusCode, 200)) stop("SingStat did not return a successful response.")
  if (!identical(payload$Data$id, "M810121") || payload$Data$frequency != "Monthly") stop("Unexpected SingStat table or frequency.")
  rows <- Filter(function(x) identical(x$rowText, "Total Deaths By Ethnic Group"), payload$Data$row)
  if (length(rows) != 1L || rows[[1]]$uoM != "Number") stop("Published total deaths series was not found.")
  cells <- rows[[1]]$columns
  keys <- vapply(cells, `[[`, "", "key")
  months <- match(substr(keys, 6, 8), month.abb)
  official_monthly("SGP", substr(keys, 1, 4), months, vapply(cells, `[[`, "", "value"), url)
}

fetch_singstat <- function(download_dir) {
  # A high explicit limit avoids the API's 5,000-cell default truncation.
  url <- "https://tablebuilder.singstat.gov.sg/api/table/tabledata/M810121?limit=100000"
  payload <- official_json(url)
  jsonlite::write_json(payload, file.path(download_dir, "singstat.json"), auto_unbox = TRUE)
  list(data = parse_singstat(payload, url), urls = url,
       release = payload$Data$dataLastUpdated, notes = payload$Data$footnote)
}

px_query <- function(url, metadata, selections) {
  query <- lapply(metadata$variables, function(v) {
    values <- selections[[v$text]]
    if (is.null(values) || !length(values)) stop(paste("No verified selection for", v$text))
    list(code = v$code, selection = list(filter = "item", values = as.list(values)))
  })
  official_json(url, list(query = query, response = list(format = "json")))
}

parse_px_monthly <- function(payload, metadata, iso3, url, year = NULL) {
  time_idx <- which(vapply(metadata$variables, function(v) v$text %in% c("Month", "Month of Occurrence"), logical(1)))
  if (length(time_idx) != 1L || !length(payload$data)) stop("Unexpected PxWeb time dimension or empty result.")
  time_var <- metadata$variables[[time_idx]]
  keys <- vapply(payload$data, function(x) x$key[[time_idx]], "")
  labels <- trimws(unlist(time_var$valueTexts)[match(keys, unlist(time_var$values))])
  if (is.null(year)) {
    years <- as.integer(substr(labels, 1, 4))
    months <- as.integer(sub("^[0-9]{4}-", "", labels))
  } else {
    years <- rep(year, length(labels))
    months <- match(tolower(labels), tolower(month.name))
  }
  deaths <- vapply(payload$data, function(x) {
    if (length(x$values) != 1L) stop("Multiple count columns were returned.")
    x$values[[1]]
  }, "")
  official_monthly(iso3, years, months, deaths, url)
}

fetch_mongolia <- function(download_dir) {
  url <- "https://data.1212.mn/api/v1/en/NSO/Education,%20health/Births,%20deaths/DT_NSO_2100_027V2.px"
  message("Reading MNG table metadata")
  encoded <- gsub(",", "%2C",url,fixed=TRUE)
  metadata <- tryCatch(official_json(url),httr2_http_400=function(e) NULL)
  if(is.null(metadata)) {
    metadata <- tryCatch(official_json(encoded),httr2_http_400=function(e) NULL)
    if(!is.null(metadata)) url <- encoded
  }
  if(is.null(metadata)) {
    # The NSO publishes the same PxWeb table in Mongolian. Require the
    # death title, region, time and national category before translating.
    message("Reading the same NSO table in Mongolian")
    url <- sub("/en/NSO/", "/mn/NSO/",url,fixed=TRUE)
    encoded <- gsub(",", "%2C",url,fixed=TRUE)
    metadata <- official_json(url)
    stopifnot(grepl("нас бар",metadata$title,ignore.case=TRUE))
    metadata$title <- "Monthly deaths"
    metadata$variables <- lapply(metadata$variables,function(v){
      if(tolower(trimws(v$text))=="сар") v$text <- "Month"
      if(tolower(trimws(v$text)) %in% c("бүс","бүс нутаг","аймаг, нийслэл")) {
        v$text <- "Region"
        labels <- tolower(trimws(unlist(v$valueTexts)))
        nat <- which(labels %in% c("улсын дүн","улсын хэмжээнд","бүгд"))
        stopifnot(length(nat)==1L)
        v$valueTexts[[nat]] <- "Total"
      }
      v
    })
  }
  stopifnot(length(metadata$variables) == 2L, grepl("death|mortality", metadata$title, ignore.case = TRUE))
  region <- Filter(function(v) v$text == "Region", metadata$variables)[[1]]
  month <- Filter(function(v) v$text == "Month", metadata$variables)[[1]]
  total <- unlist(region$values)[trimws(unlist(region$valueTexts)) == "Total"]
  if (length(total) != 1L) stop("Mongolia national total was not found.")
  months <- unlist(month$values)
  query <- function(ids) px_query(url,metadata,list(Region=total,Month=ids))
  message("Reading MNG monthly national total")
  payload <- tryCatch(query(months),httr2_http_400=function(e) {
    # PxWeb also accepts all time codes and an explicit national region.
    message("Trying the complete time dimension")
    terms <- lapply(metadata$variables,function(v) {
      if(v$text=="Month") list(code=v$code,selection=list(filter="all",values=list("*"))) else
        list(code=v$code,selection=list(filter="item",values=as.list(total)))
    })
    full <- tryCatch(official_json(encoded,list(query=terms,response=list(format="json"))),
                     httr2_http_400=function(e) NULL)
    if(!is.null(full)) return(full)
    # Some PxWeb servers reject long selection lists. Keep the original codes.
    groups <- split(months,ceiling(seq_along(months)/36))
    parts <- lapply(groups,query)
    response <- parts[[1]]
    response$data <- do.call(c,lapply(parts,function(x) x$data))
    response
  })
  index <- which(vapply(metadata$variables,function(v) v$text=="Month",logical(1)))
  keys <- vapply(payload$data,function(x) x$key[[index]],"")
  stopifnot(length(keys)==length(months),setequal(keys,months),
            all(vapply(payload$data,function(x) x$key[[3L-index]]==total,logical(1))))
  jsonlite::write_json(list(metadata = metadata, data = payload), file.path(download_dir, "mongolia.json"), auto_unbox = TRUE)
  list(data = parse_px_monthly(payload, metadata, "MNG", url), urls = url,
       release = NA_character_, notes = "Monthly Ministry of Health reports via NSO. Monthly values; no cumulative differencing.")
}

parse_abs_monthly <- function(path, historical, url) {
  sheet <- if (historical) "Table 4.1" else "Table 2.1"
  d <- openxlsx::read.xlsx(path, sheet = sheet, colNames = FALSE, skipEmptyRows = FALSE)
  heading <- which(apply(d, 1, function(x) sum(x %in% month.name) == 12L))
  if (length(heading) != 1L) stop("ABS monthly column labels changed.")
  columns <- match(month.name, as.character(unlist(d[heading, ])))
  label <- trimws(as.character(d[[1]]))
  if (historical) {
    start <- which(label == "Persons, all ages")
    if (length(start) != 1L) stop("ABS all-age persons block was not found.")
    rows <- seq.int(start + 1L, nrow(d))
    end <- which(!grepl("^[0-9]{4}$", label[rows]))[1]
    if (!is.na(end)) rows <- head(rows, end - 1L)
    years <- as.integer(label[rows])
  } else {
    rows <- which(grepl("^Total deaths, [0-9]{4}$", label))
    years <- as.integer(sub("Total deaths, ", "", label[rows], fixed = TRUE))
  }
  if (!length(rows)) stop("ABS total death rows were not found.")
  parts <- lapply(seq_along(rows), function(i) {
    counts <- official_number(unlist(d[rows[i], columns]))
    # Unpublished trailing months are absent, not zero. Internal gaps fail later.
    published <- which(!is.na(counts))
    if (!length(published) || !identical(published, seq_len(max(published)))) stop("ABS total deaths contain a missing month inside the published period.")
    official_monthly("AUS", years[i], published, counts[published], url)
  })
  dplyr::bind_rows(parts)
}

fetch_australia <- function(download_dir) {
  page_url <- official_source_registry()$website[official_source_registry()$iso3 == "AUS"]
  html <- httr2::resp_body_string(official_request(page_url))
  writeLines(html, file.path(download_dir, "abs_release.html"))
  links <- rvest::html_attr(rvest::html_elements(xml2::read_html(html), "a[href]"), "href")
  decoded <- utils::URLdecode(links)
  history <- unique(links[grepl("Deaths by month of occurrence.*[.]xlsx$", decoded)])
  current <- unique(links[grepl("Provisional Mortality Statistics, Monthly Dashboard.*[.]xlsx$", decoded)])
  if (length(history) != 1L || length(current) != 1L) stop("ABS monthly download links changed; no data were replaced.")
  urls <- xml2::url_absolute(c(history, current), page_url)
  paths <- file.path(download_dir, c("abs_history.xlsx", "abs_current.xlsx"))
  for (i in seq_along(urls)) official_request(urls[i], path = paths[i])
  old <- parse_abs_monthly(paths[1], TRUE, urls[1])
  recent <- parse_abs_monthly(paths[2], FALSE, urls[2])
  # Prefer revised recent counts where the two official workbooks overlap.
  data <- dplyr::bind_rows(dplyr::anti_join(old, recent, by = c("YEAR", "PERIOD")), recent)
  list(data = data, urls = c(page_url, urls), release = NA_character_,
       notes = "All deaths by occurrence. Current release replaces overlapping historical counts. Provisional data are revised by ABS.")
}

nz_page_data <- function(html) {
  value <- rvest::html_attr(rvest::html_element(xml2::read_html(html), "#pageViewData"), "data-value")
  if (is.na(value)) stop("Stats NZ page format changed.")
  jsonlite::fromJSON(value, simplifyVector = FALSE)
}

parse_nz_monthly <- function(path, url) {
  d <- openxlsx::read.xlsx(path, sheet = "Data")
  required <- c("year_reg", "month_reg", "ethnicity", "sex", "age_group", "count")
  if (!all(required %in% names(d))) stop("Stats NZ monthly workbook columns changed.")
  d <- d[d$ethnicity == "Total", required]
  if (!setequal(unique(d$sex), c("Female", "Male")) || any(d$age_group == "Total")) stop("Stats NZ age/sex totals changed; aggregation needs review.")
  expected_ages <- c("00_00", "01_04", sprintf("%02d_%02d", seq(5, 90, 5), seq(9, 94, 5)), "95_")
  if (!all(d$age_group %in% expected_ages) || anyDuplicated(d[c("year_reg", "month_reg", "sex", "age_group")])) stop("Stats NZ age groups overlap or contain duplicates.")
  d$count <- official_number(d$count)
  if (anyNA(d$count)) stop("Stats NZ contains missing or suppressed death counts.")
  totals <- d |>
    dplyr::group_by(year_reg, month_reg) |>
    dplyr::summarise(deaths = sum(count), .groups = "drop")
  official_monthly("NZL", totals$year_reg, totals$month_reg, totals$deaths, url)
}

fetch_new_zealand <- function(download_dir, today = Sys.Date()) {
  # Quarterly release URLs follow the official publication naming convention.
  # Probe newest reference quarter first; only 404s may fall back to older releases.
  quarter <- as.Date(sprintf("%s-%02d-01", format(today, "%Y"), ((as.integer(format(today, "%m")) - 1L) %/% 3L + 1L) * 3L))
  quarters <- seq(quarter, by = "-3 months", length.out = 8)
  for (date_num in as.numeric(quarters)) {
    date <- as.Date(date_num, origin = "1970-01-01")
    url <- sprintf("https://www.stats.govt.nz/information-releases/births-and-deaths-year-ended-%s-%s/", tolower(month.name[as.integer(format(date, "%m"))]), format(date, "%Y"))
    response <- tryCatch(official_request(url), httr2_http_404 = function(e) NULL)
    if (is.null(response)) next
    html <- httr2::resp_body_string(response)
    metadata <- nz_page_data(html)
    strings <- unlist(metadata, use.names = FALSE)
    links <- unique(strings[grepl("^/assets/.*monthly-death-registrations.*[.]xlsx$", strings)])
    if (length(links) != 1L) stop("Stats NZ latest available release has no unique monthly deaths workbook; review the source.")
    file_url <- xml2::url_absolute(links, url)
    path <- file.path(download_dir, "nz_monthly.xlsx")
    official_request(file_url, path = path)
    writeLines(html, file.path(download_dir, "nz_release.html"))
    return(list(data = parse_nz_monthly(path, file_url), urls = c(url, file_url),
                release = metadata$DateTaxonomyTerm$PublicationDate,
                notes = "Month of registration, including non-residents. Sum of published ethnicity-Total age/sex cells; random rounding means totals are approximate. Not comparable to occurrence-based weekly deaths."))
  }
  stop("No recent Stats NZ births and deaths release was found.")
}

fetch_philippines <- function(download_dir) {
  root <- "https://openstat.psa.gov.ph/PXWeb/api/v1/en/DB/1A/VS/DE"
  tables <- official_json(root)
  tables <- Filter(function(t) grepl("^Number of Registered Deaths by Month of Occurrence and Cause of Death, Philippines: [0-9]{4}", t$text), tables)
  if (!length(tables)) stop("PSA monthly all-cause tables were not found.")
  years <- as.integer(vapply(tables, function(t) sub(".*Philippines: ([0-9]{4}).*", "\\1", t$text), ""))
  if (anyDuplicated(years)) stop("Multiple PSA tables for the same year require source review.")
  parts <- vector("list", length(tables))
  urls <- character(length(tables))
  for (i in seq_along(tables)) {
    urls[i] <- paste0(root, "/", tables[[i]]$id)
    metadata <- official_json(urls[i])
    cause <- Filter(function(v) v$text == "Cause of Death", metadata$variables)[[1]]
    month <- Filter(function(v) v$text == "Month of Occurrence", metadata$variables)[[1]]
    total <- unlist(cause$values)[tolower(trimws(unlist(cause$valueTexts))) == "total"]
    months <- unlist(month$values)[tolower(trimws(unlist(month$valueTexts))) %in% tolower(month.name)]
    if (length(total) != 1L || length(months) != 12L) stop("PSA total or month categories changed.")
    payload <- px_query(urls[i], metadata, list("Cause of Death" = total, "Month of Occurrence" = months))
    jsonlite::write_json(list(metadata = metadata, data = payload), file.path(download_dir, paste0("psa_", years[i], ".json")), auto_unbox = TRUE)
    parts[[i]] <- parse_px_monthly(payload, metadata, "PHL", urls[i], years[i])
  }
  list(data = dplyr::bind_rows(parts), urls = c(root, urls), release = NA_character_,
       notes = "Registered deaths by occurrence. Includes decedents normally resident abroad; no adjustment for under-registration. API history may be too short for the chosen baseline.")
}

fetch_official_data <- function(iso3, cache_dir = "data/api_downloads") {
  registry <- official_source_registry()
  idx <- match(iso3, registry$iso3)
  if (is.na(idx) || !registry$enabled[idx]) stop("This country does not yet have a verified automatic connector.")
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  download_dir <- tempfile(paste0(iso3, "_", format(Sys.time(), "%Y%m%dT%H%M%S", tz = "UTC"), "_"), tmpdir = cache_dir)
  dir.create(download_dir)
  client <- switch(iso3, AUS = fetch_australia, MNG = fetch_mongolia,
                   NZL = fetch_new_zealand, PHL = fetch_philippines, SGP = fetch_singstat)
  result <- client(download_dir)
  result$data <- validate_official_data(result$data)
  result$iso3 <- iso3
  result$retrieved_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
  result$download_dir <- normalizePath(download_dir, winslash = "/")
  saveRDS(result, file.path(download_dir, "normalised.rds"))
  result
}
