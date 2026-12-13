# Public data only. Each source is isolated until the final release passes validation.
library(jsonlite)
source(".github/dashboard/agency_sources.R")
source(".github/dashboard/public_tables.R", encoding = "UTF-8")
source(".github/dashboard/sync.R")
root <- "inst/app/XLSX/public"
catalog <- calculator_catalog
sources <- read.csv(file.path(root,"sources.csv"), na.strings = "")
manual <- Sys.getenv("INPUT_ISO", "None")
if (!nzchar(manual)) manual <- "None"
stopifnot(manual %in% c("None", names(manual_domains)))
ids <- unique(c(auto_ids, setdiff(manual,"None")))
checks <- list()
changed <- FALSE
for (iso in ids) {
  i <- which(catalog$ISO3 == iso)
  row <- catalog[i, ]
  stopifnot(length(i)==1L, row$File == paste0(iso,".xlsx"))
  old <- read.xlsx(file.path(root,row$File), 1)
  checked <- format(Sys.time(), "%Y-%m-%d %H:%M UTC", tz = "UTC")
  message("Checking ",iso)
  result <- tryCatch({
    item <- if (manual == iso) manual_series(iso, Sys.getenv("INPUT_MONTHS"), Sys.getenv("INPUT_LINK")) else
      retrieve_series(iso, row)
    decision <- reconcile_release(row, old, item)
    list(item=item, decision=decision)
  }, error = function(e) {
    message("::warning::",iso," check failed. Keeping the previous figures.")
    if (manual == iso) stop("Manual update failed validation. Check the anchor, dates, source and counts.")
    message(conditionMessage(e))
    NULL
  })
  decision <- result$decision
  if (is.null(decision)) decision <- list(status="Check failed", exact=FALSE, last=NA_character_,
                                          changes=NA_integer_, extra=NA_integer_)
  if (manual == iso && decision$status != "Extended") stop("Manual entry must match the last month and extend the series.")
  if(!is.null(decision$diff)) {
    message(iso," changes to published cells")
    print(head(decision$diff,20))
    write.csv(decision$diff,file.path(Sys.getenv("RUNNER_TEMP"),paste0("revision-",iso,".csv")),row.names=FALSE)
  }
  if (decision$status %in% c("Extended","Provisional revision")) {
    updated <- append_release(root,row,old,result$item,decision)
    catalog[i,] <- updated$row
    sources <- bind_rows(sources, data.frame(ISO3=iso,URL=updated$urls)) %>% distinct()
    changed <- TRUE
    decision$exact <- !isTRUE(result$item$manual) && min(month_id(result$item$data)) == row$First
    if (manual == iso) decision$status <- "Manual extension"
  }
  if (startsWith(decision$status, "Review")) message("::warning::",iso," needs review. Retained the published workbook.")
  checks[[iso]] <- data.frame(iso,checked,exact=decision$exact,last=decision$last,
    changes=decision$changes, extra=decision$extra,status=decision$status,
    method=if (manual==iso) "Manual" else if (iso %in% c("SGP","MNG","PHL")) "API" else
      if (iso=="KOR") "CURRENT Q" else if (iso %in% c("BRN","NIU")) "UNdata" else "Public file")
}
checks <- bind_rows(checks)
if (changed) {
  write.csv(catalog,file.path(root,"catalog.csv"),row.names=FALSE,na="")
  write.csv(sources,file.path(root,"sources.csv"),row.names=FALSE,na="")
}
write_json(checks,commandArgs(TRUE)[1],na="null",auto_unbox=TRUE)
print(checks)
report <- Sys.getenv("GITHUB_STEP_SUMMARY")
if (nzchar(report)) {
  cat("### National series checks\n\n|Series|Method|Through|Revisions|New months|Decision|\n|---|---|---|---|---|---|\n",
      file=report,append=TRUE)
  for (i in seq_len(nrow(checks))) cat("|",paste(checks[i,c("iso","method","last","changes","extra","status")],collapse="|"),
      "|\n",sep="",file=report,append=TRUE)
}
