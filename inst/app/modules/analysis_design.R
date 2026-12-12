# Keep observation dates distinct from the seasonal predictors.
period_date <- function(x) {
  if (!nrow(x)) return(as.Date(character()))
  if (x$WM_IDENTIFIER[1] == "Week") {
    days <- ISOweek::ISOweek2date(sprintf("%04d-W%02d-1", x$YEAR, x$PERIOD))
    if (any(ISOweek::ISOweek(days) != sprintf("%04d-W%02d", x$YEAR, x$PERIOD)))
      stop("Invalid ISO week for this year.")
    return(days)
  }
  as.Date(sprintf("%04d-%02d-01", x$YEAR, x$PERIOD))
}

period_end <- function(x) {
  day <- period_date(x)
  day + if (x$WM_IDENTIFIER[1] == "Week") 6 else as.numeric(lubridate::days_in_month(day)) - 1
}

design_series <- function(x, start = NULL, end = NULL, exclude = NULL) {
  x <- as.data.frame(x)
  day <- period_date(x)
  event <- !is.na(x$event_index) & x$event_index != "0"
  if (!any(event)) stop("No observed period overlaps the event.")
  if (any(grepl(",", x$event_index, fixed = TRUE))) stop("Events overlap within a reporting period. Choose separate periods.")
  first <- min(day[event])
  last <- max(day[event])
  base <- day < first & !event & !is.na(x$event_index)
  if (!is.null(start)) base <- base & day >= as.Date(start)
  if (!is.null(end)) {
    if (as.Date(end) >= first) stop("End the baseline before the first event period.")
    base <- base & day <= as.Date(end)
  }
  if (!is.null(exclude)) base <- base & (day < exclude[1] | day > exclude[2])
  if (!any(base)) stop("No eligible observations before the event.")
  x$event_index[!base & !event] <- NA_character_
  x$event_name[!base & !event] <- "Excluded"
  x[order(day), , drop = FALSE]
}

# Include gaps in the forecast horizon but never train or report on them.
analysis_rows <- function(x) {
  x <- design_series(x)
  x[!is.na(x$event_index), , drop = FALSE]
}

history_check <- function(x) {
  key <- period_date(x)
  if (anyDuplicated(key)) stop("Duplicate dates in one stratum.")
  # Legacy workbooks can have blank future rows after the last registration.
  known <- is.finite(x$NO_DEATHS)
  if (!any(known) || any(!known & (key <= max(key[known]) | x$event_index == "0")))
    stop("Missing counts in the selected periods. Check the source.")
  if (!all(unique(x$event_index) %in% x$event_index[known]))
    stop("An event has no observed counts.")
  b <- x[x$event_index == "0", , drop = FALSE]
  weekly <- x$WM_IDENTIFIER[1] == "Week"
  cycle <- if (weekly) 52L else 12L
  if (any(tabulate(b$PERIOD, nbins = cycle)[seq_len(cycle)] < 2L))
    stop("At least two observations per season are required. Check missing baseline months or weeks.")
  if (!any(b$NO_DEATHS > 0)) stop("The baseline has no recorded deaths.")
  if (any(vapply(split(key[x$event_index != "0"], x$event_index[x$event_index != "0"]),
    function(k) length(seq(min(k), max(k), by = if (weekly) "week" else "month")) != length(k), logical(1))))
    stop("An event has missing periods. Complete its calendar before fitting.")
  b
}

window_label <- function(x) {
  if (!nrow(x)) return("—")
  paste(format(min(period_date(x))), "–", format(max(period_end(x))))
}

series_groups <- function(x) {
  dplyr::group_split(dplyr::group_by(x, AREA, SEX, AGE_GROUP))
}
