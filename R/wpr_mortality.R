#' Public Western Pacific mortality series
#'
#' The catalogue covers 28 countries. Open the status, date basis and source
#' fields before selecting a series. A file column identifies bundled data.
#' Collection identifies ten default datasets, two supplementary datasets
#' and sixteen source records. Historical source records retain their dates.
#' Counts are national, all-cause monthly observations. Coverage, revision
#' status, completeness and available subgroups vary by source.
#'
#' @param iso3 A single three-letter country code from the catalogue.
#' @return `wpr_mortality_catalog()` returns one row per country.
#'   `wpr_mortality_data()` returns the national mortality records used by the
#'   calculator. Both functions read their inputs from the installed package.
#' @examples
#' catalog <- wpr_mortality_catalog()
#' subset(catalog, ISO3 == "JPN", c(Country, First, Last, Basis))
#' head(wpr_mortality_data("BRN"))
#' @export
wpr_mortality_catalog <- function() {
  path <- file.path(exmort_app_dir(), "XLSX", "public", "catalog.csv")
  utils::read.csv(path, na.strings = "", stringsAsFactors = FALSE)
}

#' @rdname wpr_mortality_catalog
#' @export
wpr_mortality_data <- function(iso3) {
  if (!is.character(iso3) || length(iso3) != 1L || is.na(iso3)) {
    stop("Supply one three-letter country code.", call. = FALSE)
  }
  catalog <- wpr_mortality_catalog()
  row <- match(toupper(trimws(iso3)), catalog$ISO3)
  if (is.na(row) || is.na(catalog$File[row])) {
    stop("No bundled series for this code. See wpr_mortality_catalog().", call. = FALSE)
  }
  path <- file.path(exmort_app_dir(), "XLSX", "public", catalog$File[row])
  app_module_env("cause_data.R")$read_mortality_sheet(path, "National level")
}
