#' Combine observed mortality counts across age groups before fitting
#'
#' @param data A long mortality data frame with AGE_GROUP, YEAR, PERIOD and
#'   NO_DEATHS. Include WM_IDENTIFIER (Month or Week), country, sex, area and
#'   cause identifiers when available. Optional POPULATION is a period-specific
#'   count of persons. AGE_LOWER and AGE_UPPER are inclusive completed years.
#' @param groups Character vector of age labels present in the source.
#' @return A normalized data frame with one row per area, sex and period.
#'   Missing counts, time gaps, overlapping bands and incompatible metadata
#'   raise errors. An incomplete population yields a missing denominator.
#' @examples
#' x <- data.frame(AGE_GROUP = c("70-74", "75+"), YEAR = 2024, PERIOD = 1,
#'                 WM_IDENTIFIER = "Month", NO_DEATHS = c(30, 45))
#' aggregate_age_groups(x, c("70-74", "75+"))
#' @export
aggregate_age_groups <- function(data, groups) {
  helpers <- app_module_env(c("cause_data.R", "age_aggregation.R"))
  helpers$aggregate_age_series(helpers$normalize_mortality_data(data), groups)
}
