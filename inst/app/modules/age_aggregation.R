# Age bounds are inclusive and measured in completed years.
age_catalog <- function(data) {
  fields <- intersect(c("AGE_GROUP", "AGE_LOWER", "AGE_UPPER"), names(data))
  bands <- unique(as.data.frame(data)[fields])
  bands$AGE_GROUP <- as.character(bands$AGE_GROUP)
  key <- trimws(tolower(bands$AGE_GROUP))
  key <- gsub("[\u2010-\u2014\u2212]", "-", key, perl = TRUE)
  key <- gsub("\u2265", ">=", key, fixed = TRUE)
  key <- trimws(gsub("\\byears?( old)?\\b", "", key))
  key <- gsub("\\s+to\\s+", "-", key)
  key <- sub("^([0-9]+)\\s*(and|or) (over|older|above)$", "\\1+", key)
  key <- sub("^under\\s*([0-9]+)$", "<\\1", key)
  key <- sub("^>=\\s*([0-9]+)$", "\\1+", key)
  key <- gsub("\\s", "", key)
  bands$total <- key %in% c("total", "all", "allages", "allage", "allagegroups")
  lower <- upper <- rep(NA_real_, nrow(bands))
  closed <- grepl("^[0-9]+-[0-9]+$", key)
  lower[closed] <- as.numeric(sub("-.*", "", key[closed]))
  upper[closed] <- as.numeric(sub(".*-", "", key[closed]))
  single <- grepl("^[0-9]+$", key)
  lower[single] <- upper[single] <- as.numeric(key[single])
  young <- grepl("^<[0-9]+$", key)
  lower[young] <- 0
  upper[young] <- as.numeric(sub("<", "", key[young])) - 1
  open <- grepl("^[0-9]+\\+$", key)
  lower[open] <- as.numeric(sub("\\+", "", key[open]))
  upper[open] <- Inf
  supplied <- c("AGE_LOWER", "AGE_UPPER") %in% fields
  if (any(supplied) && !all(supplied)) stop("Supply both AGE_LOWER and AGE_UPPER.")
  if (all(supplied)) {
    lo <- suppressWarnings(as.numeric(as.character(bands$AGE_LOWER)))
    hi <- suppressWarnings(as.numeric(as.character(bands$AGE_UPPER)))
    use <- !bands$total & (!is.na(bands$AGE_LOWER) | !is.na(bands$AGE_UPPER))
    hi[is.na(bands$AGE_UPPER) & open] <- Inf
    if (any(use & (!is.finite(lo) | is.na(hi) | lo < 0 | lo != floor(lo) |
                   hi < lo | hi != floor(hi)))) stop("Invalid age bounds. Use inclusive whole years and Inf for an open upper bound.")
    lower[use] <- lo[use]
    upper[use] <- hi[use]
  }
  if (any(upper < lower, na.rm = TRUE)) stop("An age interval has reversed or empty bounds.")
  bands <- unique(data.frame(group = bands$AGE_GROUP, lower, upper, total = bands$total))
  if (anyDuplicated(bands$group)) stop("The same age label has inconsistent bounds.")
  bands[order(!bands$total, bands$lower, bands$upper, bands$group), , drop = FALSE]
}

# Offer shortcuts only when a unique exact partition exists. An alternative
# partition requires an explicit choice of components in the custom control.
age_presets <- function(bands) {
  limits <- list("All ages (reconstructed)" = c(0, Inf), "Under 5" = c(0, 4),
                 "0-14" = c(0, 14), "15-64" = c(15, 64), "25-64" = c(25, 64),
                 "65+" = c(65, Inf), "70+" = c(70, Inf), "75+" = c(75, Inf),
                 "80+" = c(80, Inf))
  partition <- function(target) {
    b <- subset(bands, !total & lower >= target[1] & upper <= target[2])
    paths <- list()
    for (start in sort(unique(b$lower), decreasing = TRUE)) {
      matches <- list()
      for (i in which(b$lower == start)) {
        tails <- if (b$upper[i] == target[2]) list(character()) else paths[[as.character(b$upper[i] + 1)]]
        for (tail in tails) matches <- c(matches, list(c(b$group[i], tail)))
        if (length(matches) > 1L) break
      }
      paths[[as.character(start)]] <- head(matches, 2L)
    }
    found <- paths[[as.character(target[1])]]
    if (length(found) == 1L) found[[1]]
  }
  Filter(length, lapply(limits, partition))
}

age_selection <- function(bands, groups) {
  if (!length(groups)) stop("Select at least one age group.")
  if (anyDuplicated(groups) || !all(groups %in% bands$group)) stop("Selected age groups are missing or duplicated.")
  b <- bands[bands$group %in% groups, , drop = FALSE]
  if (any(b$total)) {
    if (nrow(b) > 1L) stop("A reported all-ages record must be used on its own.")
    return(list(label = "All ages (reported)", groups = b$group, gap = FALSE))
  }
  if (anyNA(b$lower)) stop("Age coverage is unknown. Supply verified age bounds before combining these groups.")
  if (any(head(b$upper, -1L) >= tail(b$lower, -1L))) stop("Selected age groups overlap.")
  gap <- any(head(b$upper, -1L) + 1 < tail(b$lower, -1L))
  lo <- min(b$lower)
  hi <- max(b$upper)
  label <- if (gap) {
    labels <- ifelse(is.infinite(b$upper), paste0(b$lower, "+"),
                     ifelse(b$lower == b$upper, b$lower, paste(b$lower, b$upper, sep = "-")))
    paste("Custom:", paste(labels, collapse = " + "))
  } else if (lo == 0 && is.infinite(hi)) {
    "All ages (reconstructed)"
  } else if (is.infinite(hi)) {
    paste0(lo, "+")
  } else if (lo == hi) {
    as.character(lo)
  } else {
    paste(lo, hi, sep = "-")
  }
  list(label = label, groups = b$group, gap = gap)
}

# Input is the normalized long table, before the model wrappers split strata.
aggregate_age_series <- function(data, groups, excluded_dates = NULL) {
  data <- as.data.frame(data)
  bands <- age_catalog(data)
  sel <- age_selection(bands, groups)
  for (field in c("COUNTRY", "ISO3", "CAUSE", "WM_IDENTIFIER")) {
    if (length(unique(data[[field]])) != 1L) stop("Select one country, cause and frequency before aggregation.")
  }
  if (identical(sel$label, "All ages (reconstructed)")) {
    unknown <- data$AGE_GROUP %in% bands$group[!bands$total & is.na(bands$lower)]
    if (any(unknown & (is.na(data$NO_DEATHS) | data$NO_DEATHS != 0))) {
      stop("Unclassified ages prevent all-ages reconstruction. Use the reported total or resolve the unclassified ages.")
    }
  }
  strata <- c("AREA", "SEX")
  time <- c("YEAR", "PERIOD")
  keys <- c(strata, time)
  reference <- unique(data[keys])
  rows <- data[data$AGE_GROUP %in% groups, , drop = FALSE]
  if (anyDuplicated(rows[c(keys, "AGE_GROUP")])) stop("Duplicate age-group records were found.")
  counts <- dplyr::count(rows, dplyr::across(dplyr::all_of(keys)), name = "n")
  coverage <- dplyr::left_join(reference, counts, by = keys)
  incomplete <- is.na(coverage$n) | coverage$n != length(groups)
  fail_time <- function(msg, records) {
    detail <- paste(unlist(records[1, keys]), collapse = " / ")
    stop(paste(msg, detail, sep = "\n"), call. = FALSE)
  }
  if (any(incomplete)) fail_time("Missing age-group records at area / sex / year / period:", coverage[incomplete, ])
  if (anyNA(rows$NO_DEATHS)) fail_time("Missing deaths at area / sex / year / period:", rows[is.na(rows$NO_DEATHS), ])
  weekly <- identical(rows$WM_IDENTIFIER[1], "Week")
  for (series in split(reference, interaction(reference[strata], drop = TRUE))) {
    series <- series[order(series$YEAR, series$PERIOD), ]
    if (weekly) {
      stamp <- ISOweek::ISOweek2date(sprintf("%04d-W%02d-1", series$YEAR, series$PERIOD))
      if (any(lubridate::isoyear(stamp) != series$YEAR)) stop("Invalid ISO week in the age series.")
      index <- as.numeric(stamp) / 7
    } else {
      index <- series$YEAR * 12 + series$PERIOD
    }
    gaps <- which(diff(index) != 1) + 1L
    if (length(gaps) && length(excluded_dates)) {
      skipped <- if (weekly) as.numeric(excluded_dates) / 7 else
        as.numeric(format(excluded_dates, "%Y")) * 12 + as.numeric(format(excluded_dates, "%m"))
      gaps <- gaps[!vapply(gaps, function(i) all(seq(index[i-1] + 1, index[i] - 1) %in% skipped), logical(1))]
    }
    if (length(gaps)) fail_time("Missing time points before area / sex / year / period:", series[gaps, ])
  }
  source.fields <- intersect(c("SOURCE", "DATA_SOURCE", "SOURCE_ID", "POPULATION_SOURCE", "POPULATION_UNIT"), names(rows))
  for (field in source.fields) {
    if (length(unique(rows[[field]])) != 1L || anyNA(rows[[field]]) || any(trimws(rows[[field]]) == "")) {
      stop("Resolve inconsistent or missing data sources and population units before aggregation.")
    }
  }
  if ("POPULATION" %in% names(rows)) {
    if ("POPULATION_UNIT" %in% names(rows) &&
        !all(tolower(trimws(rows$POPULATION_UNIT)) %in% c("person", "persons", "people"))) {
      stop("Use persons as the population unit.")
    }
    original <- rows$POPULATION
    pop <- suppressWarnings(as.numeric(as.character(original)))
    if (any(!is.na(original) & trimws(as.character(original)) != "" & !is.finite(pop)) || any(pop < 0, na.rm = TRUE)) {
      stop("Population must be a non-negative number of persons or missing.")
    }
    if (any(pop == 0 & rows$NO_DEATHS > 0, na.rm = TRUE)) stop("Deaths with zero population require a corrected denominator.")
    rows$POPULATION <- pop
  }
  skip <- c("AGE_GROUP", "AGE_LOWER", "AGE_UPPER", "NO_DEATHS", "POPULATION")
  context <- unique(rows[setdiff(names(rows), skip)])
  if (anyDuplicated(context[keys])) stop("Event, date or other metadata differ between selected age groups.")
  measures <- intersect(c("NO_DEATHS", "POPULATION"), names(rows))
  sums <- dplyr::summarise(rows, dplyr::across(dplyr::all_of(measures), sum), .by = dplyr::all_of(keys))
  if (identical(sel$label, "All ages (reconstructed)") && any(bands$total)) {
    totals <- data[data$AGE_GROUP %in% bands$group[bands$total], c(keys, "NO_DEATHS")]
    checked <- dplyr::inner_join(sums, totals, by = keys, suffix = c("_sum", "_reported"))
    if (any(checked$NO_DEATHS_sum != checked$NO_DEATHS_reported, na.rm = TRUE)) {
      stop("The component sum differs from the reported all-ages count. Check unknown ages and source coverage.")
    }
  }
  out <- dplyr::left_join(context, sums, by = keys)
  out$AGE_GROUP <- sel$label
  out[order(out$AREA, out$SEX, out$YEAR, out$PERIOD), , drop = FALSE]
}

age_prediction_metrics <- function(pred, data, cause_specific) {
  obs <- pred$NO_DEATHS
  exp <- pred$EXP_DEATHS
  pred$EXCESS_DEATHS <- obs - exp
  pred$P_SCORE <- ifelse(exp > 0, 100 * (obs - exp) / exp, NA_real_)
  pred$EXCESS_LOWER <- obs - pred$UPPER_LIMIT
  pred$EXCESS_UPPER <- obs - pred$LOWER_LIMIT
  if (!cause_specific && !all(c("P_LOWER", "P_UPPER") %in% names(pred))) {
    pred$P_LOWER <- ifelse(pred$UPPER_LIMIT > 0, 100 * (obs / pred$UPPER_LIMIT - 1), NA_real_)
    pred$P_UPPER <- ifelse(pred$LOWER_LIMIT > 0, 100 * (obs / pred$LOWER_LIMIT - 1), NA_real_)
  }
  if ("POPULATION" %in% names(data)) {
    keys <- c("SEX", "AGE_GROUP", "YEAR", "PERIOD")
    if ("AREA" %in% names(pred)) keys <- c("AREA", keys)
    denominators <- data[c(keys, "POPULATION")]
    if (anyDuplicated(denominators[keys])) stop("Population cannot be matched uniquely to model predictions.")
    pred$POPULATION <- NULL
    pred <- dplyr::left_join(pred, denominators, by = keys)
    scale <- ifelse(pred$POPULATION > 0, 1e5 / pred$POPULATION, NA_real_)
    pred$EXCESS_RATE <- pred$EXCESS_DEATHS * scale
    pred$RATE_LOWER <- pred$EXCESS_LOWER * scale
    pred$RATE_UPPER <- pred$EXCESS_UPPER * scale
  }
  pred
}
