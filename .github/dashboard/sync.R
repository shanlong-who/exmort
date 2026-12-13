# National monthly totals are canonical in the calculator workbooks.
library(openxlsx)
library(dplyr)
public_basis <- c(AUS = "Month of occurrence", NZL = "Month of registration",
  MNG = "Month of Ministry of Health report", SGP = "Month of registration",
  PHL = "Month of occurrence", BRN = "Month of registration", NIU = "Month of occurrence",
  KOR = "Month of occurrence", JPN = "Month of occurrence; Japanese nationals in Japan",
  IDN = "Month of occurrence among deaths registered during the same calendar year",
  MYS = "Month of occurrence", TUV = "Month tabulated in national vital statistics table D1")
auto_ids <- setdiff(names(public_basis), c("IDN", "MYS", "TUV"))
manual_domains <- c(IDN = "bps.go.id", MYS = "dosm.gov.my", TUV = "stats.gov.tv",
  KOR = "kosis.kr", PHL = "psa.gov.ph", SGP = "singstat.gov.sg", MNG = "1212.mn")
month_id <- function(x) sprintf("%04d-%02d", x$YEAR, x$PERIOD)
month_seq <- function(first, last) format(seq(as.Date(paste0(first,"-01")),
  as.Date(paste0(last,"-01")), by = "month"), "%Y-%m")
total_rows <- function(d, iso) {
  age <- if (iso == "NZL") "All ages (sum of rounded cells)" else "Total"
  d[tolower(d$SEX) == "total" & d$AGE_GROUP == age, , drop = FALSE]
}
assert_counts <- function(d) {
  stopifnot(nrow(d) > 0L, all(is.finite(d$NO_DEATHS)), all(d$NO_DEATHS >= 0),
    all(d$NO_DEATHS == floor(d$NO_DEATHS)), all(d$PERIOD %in% 1:12),
    all(d$YEAR %in% 1900:2200), all(month_id(d) < format(Sys.time(), "%Y-%m", tz = "Asia/Manila")))
}

manual_series <- function(iso, input, url) {
  stopifnot(iso %in% names(manual_domains), nchar(url) <= 600L,
    grepl("^https://[A-Za-z0-9.-]+/[^[:space:]<>]+$", url))
  host <- tolower(sub("^https://([^/]+)/.*$", "\\1", url))
  stopifnot(endsWith(paste0(".", host), paste0(".", manual_domains[[iso]])))
  # Each line is a month and its national count. Tuvalu includes both sex cells.
  x <- strsplit(trimws(input), "[;\\r\\n]+")[[1]]
  if (length(x) < 2L || length(x) > 61L) stop("Include the last published month and 1 to 60 new months.")
  pattern <- if (iso == "TUV") "^([0-9]{4}-[0-9]{2})(,[0-9]+){3}$" else "^[0-9]{4}-[0-9]{2},[0-9]+$"
  x <- gsub("[[:blank:]]*,[[:blank:]]*", ",", trimws(x))
  stopifnot(all(grepl(pattern, x)))
  fields <- do.call(rbind, strsplit(x, ",", fixed = TRUE))
  d <- data.frame(YEAR = as.integer(substr(fields[,1],1,4)), PERIOD = as.integer(substr(fields[,1],6,7)),
                  NO_DEATHS = as.numeric(fields[,2]))
  result <- list(data = d, manual = TRUE, urls = url, basis = public_basis[[iso]])
  if (iso == "TUV") {
    stopifnot(all(d$NO_DEATHS == as.numeric(fields[,3]) + as.numeric(fields[,4])))
    result$detail <- bind_rows(lapply(2:4, function(j) mutate(d,
      SEX = c("Total", "Female", "Male")[j - 1], AGE_GROUP = "Total", NO_DEATHS = as.numeric(fields[,j]))))
  }
  result
}

assess_series <- function(row, old, item) {
  iso <- row$ISO3
  d <- arrange(item$data, YEAR, PERIOD)
  stopifnot(identical(row$Basis, public_basis[[iso]]), identical(item$basis, row$Basis),
            length(item$urls) > 0L, all(grepl("^https://", item$urls)),
            all(old$ISO3 == iso), all(old$AREA == "National level"), all(old$CAUSE == "Total"),
            all(old$WM_IDENTIFIER == "Month"))
  if ("ISO3" %in% names(d)) stopifnot(all(d$ISO3 == iso))
  if ("DATA_BASIS" %in% names(d)) stopifnot(all(d$DATA_BASIS == row$Basis))
  assert_counts(d)
  dates <- month_id(d)
  totals <- arrange(total_rows(old, iso), YEAR, PERIOD)
  months <- month_id(totals)
  stopifnot(identical(months, month_seq(row$First, row$Last)), length(months) == row$Months,
            identical(dates, month_seq(min(dates), max(dates))))
  overlap <- intersect(months, dates)
  if (!length(overlap)) stop("No overlap with the published series.")
  if (isTRUE(item$manual)) stopifnot(min(dates) == row$Last)
  changes <- sum(totals$NO_DEATHS[match(overlap,months)] != d$NO_DEATHS[match(overlap,dates)])
  added <- dates[dates > row$Last]
  status <- if (changes) "Review revision" else if (max(dates) < row$Last) "Earlier coverage" else
    if (!length(added)) "Matched" else "Extended"
  if (length(added) && !isTRUE(item$manual) && length(overlap) < if (iso == "JPN") 1L else 12L)
    status <- "Review overlap"
  if (length(added) && !iso %in% c("NIU","TUV") && any(d$NO_DEATHS[dates %in% added] == 0))
    status <- "Review zero"
  if (iso %in% c("BRN","NIU","AUS","NZL","TUV","JPN")) {
    cells <- item$detail
    assert_counts(cells)
    if (iso %in% c("BRN","NIU")) {
      stopifnot(all(cells$RELIABILITY == "Final figure, complete"))
      cells$SEX <- cells$AGE_GROUP <- "Total"
    }
    keys <- c("YEAR","PERIOD","SEX","AGE_GROUP")
    stopifnot(!anyDuplicated(cells[keys]), !anyDuplicated(old[keys]),
              setequal(month_id(cells), dates))
    check <- arrange(total_rows(cells, iso), YEAR, PERIOD)
    stopifnot(identical(month_id(check),dates), all(check$NO_DEATHS == d$NO_DEATHS))
    prior <- old[month_id(old) %in% overlap, ]
    available <- cells[month_id(cells) %in% overlap, ]
    by <- c(keys,"NO_DEATHS")
    if (nrow(anti_join(prior,available,by=by)) || nrow(anti_join(available,prior,by=by)))
      status <- "Review revision"
  } else cells <- d
  take <- cells[month_id(cells) %in% added, , drop = FALSE]
  extra <- old[rep(1L,nrow(take)), ,drop=FALSE]
  for (name in intersect(names(extra), c("YEAR","PERIOD","NO_DEATHS","RELIABILITY","AGE_GROUP","SEX"))) {
    if (name %in% names(take)) extra[[name]] <- take[[name]]
  }
  if ("POPULATION" %in% names(extra)) extra$POPULATION <- rep(NA_real_, nrow(extra))
  if (nrow(extra)) stopifnot(identical(sort(month_id(total_rows(extra,iso))),added))
  list(status = status, last = max(dates), changes = changes, extra = length(added),
       exact = identical(dates, months) && status == "Matched", rows = extra)
}

append_release <- function(root, row, old, item, decision) {
  stopifnot(decision$status %in% c("Extended","Provisional revision"))
  iso <- row$ISO3
  path <- file.path(root, row$File)
  meta <- read.xlsx(path, "Sources")
  events <- read.xlsx(path, "events", detectDates = TRUE)
  stopifnot(nrow(events)==1L, events$event_name == "Example holdout",
            meta$Value[meta$Field == "Date basis"] == row$Basis)
  urls <- unique(c(meta$Value[grepl("^Source [0-9]+$",meta$Field)], item$urls))
  meta <- meta[!grepl("^Source [0-9]+$",meta$Field),]
  meta <- bind_rows(meta, data.frame(Field = paste("Source",seq_along(urls)), Value = urls))
  notes <- row$Notes
  if (iso == "MNG") notes <- "Monthly Ministry of Health reports via NSO. Monthly values without cumulative differencing."
  if (iso == "TUV") notes <- "Civil registration and vital statistics. Small counts. Check the monthly publication before interpreting changes."
  if (iso == "SGP") notes <- if (length(item$notes)) item$notes else notes
  if (isTRUE(item$manual)) notes <- paste("Published monthly counts from the national statistical source.", row$Basis)
  notes <- paste(notes, collapse = " ")
  row$Last <- decision$last
  row$Months <- row$Months + decision$extra
  row$Notes <- notes
  meta$Value[meta$Field=="Coverage"] <- paste(row$First,"to",row$Last)
  meta$Value[meta$Field=="Status"] <- notes
  meta$Value[meta$Field=="Source retrieved"] <- format(Sys.time(), "%Y-%m-%d", tz = "Asia/Manila")
  events$start_date <- as.Date(paste0(substr(row$Last,1,4), "-01-01"))
  events$end_date <- seq(as.Date(paste0(row$Last,"-01")), by = "month", length.out = 2)[2] - 1
  book <- loadWorkbook(path)
  if (!is.null(decision$revised)) {
    old <- decision$revised
    writeData(book,1,old$NO_DEATHS,startCol=match("NO_DEATHS",names(old)),startRow=2L,colNames=FALSE)
  }
  if(nrow(decision$rows)) writeData(book, 1, decision$rows, startRow = nrow(old) + 2L, colNames = FALSE)
  writeData(book,"Sources",meta,startRow=2L,colNames=FALSE)
  writeData(book,"events",events,startRow=2L,colNames=FALSE)
  file <- tempfile(fileext=".xlsx")
  saveWorkbook(book,file)
  after <- read.xlsx(file,1)
  stopifnot(isTRUE(all.equal(after,bind_rows(old,decision$rows),check.attributes=FALSE)),
            identical(read.xlsx(file,"Sources")$Value, meta$Value),
            nrow(total_rows(after,iso)) == row$Months,
            all(read.xlsx(file,"events",detectDates=TRUE)$end_date==events$end_date))
  stopifnot(file.copy(file,path,overwrite=TRUE))
  list(row=row, urls=urls)
}

# Only official, explicitly provisional releases qualify for automatic revision.
# Everything else stays on the published vintage and is itemised for review.
reconcile_release <- function(row, old, item) {
  a <- assess_series(row,old,item)
  if(a$status!="Review revision" || isTRUE(item$manual)) return(a)
  iso <- row$ISO3
  x <- if(is.null(item$detail)) item$data else item$detail
  key <- function(d) paste(month_id(d),d$SEX,d$AGE_GROUP)
  if(!all(c("SEX","AGE_GROUP") %in% names(x))) x$SEX <- x$AGE_GROUP <- "Total"
  ix <- match(key(old),key(x))
  changes <- which(!is.na(ix) & old$NO_DEATHS != x$NO_DEATHS[ix])
  if(!length(changes)) return(a)
  log <- data.frame(iso=iso,month=month_id(old)[changes],sex=old$SEX[changes],
    age=old$AGE_GROUP[changes],before=old$NO_DEATHS[changes],after=x$NO_DEATHS[ix[changes]])
  a$diff <- log
  recent <- tail(sort(unique(month_id(old))),12)
  covered <- intersect(month_id(old),month_id(x))
  revised <- old
  revised$NO_DEATHS[changes] <- log$after
  total <- total_rows(revised,iso)
  original <- total_rows(old,iso)
  if(!iso %in% c("AUS","JPN","SGP") || !grepl("provisional|preliminary",row$Notes,ignore.case=TRUE) ||
     length(covered)<12 || a$last<row$Last || any(!log$month %in% recent) ||
     any(abs(total$NO_DEATHS-original$NO_DEATHS) > .05*original$NO_DEATHS) ||
     any(abs(log$after-log$before)>pmax(3,.10*log$before))) return(a)
  b <- assess_series(row,revised,item)
  if(!b$status %in% c("Extended","Matched")) return(a)
  b$status <- "Provisional revision"
  b$diff <- log
  b$changes <- length(unique(log$month))
  b$revised <- revised
  b
}
