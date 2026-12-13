library(jsonlite)
root <- Sys.getenv("RUNNER_TEMP")
path <- file.path(root, "snapshot.json")
publication <- read_json(path)
checks <- file.path(root, "checks.json")
stopifnot(file.exists(checks))
publication$checks <- read_json(checks)
logs <- list.files(root,pattern="^revision-[A-Z]{3}[.]csv$",full.names=TRUE)
publication$revision_log <- lapply(logs,read.csv)
stopifnot(length(publication$surveillance)==10L)
publication$run_id <- Sys.getenv("GITHUB_RUN_ID")
publication$trigger <- Sys.getenv("GITHUB_EVENT_NAME")
publication$scheduled <- Sys.getenv("SCHEDULE_SLOT")
status <- vapply(publication$checks, function(x) x$status, "")
publication$healthy <- !any(status == "Check failed")
publication$review <- any(startsWith(status, "Review"))
stopifnot(length(unique(vapply(publication$checks, function(x) x$iso,""))) >= 9L)
publication$published <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
previous <- file.path(root,"previous.json")
today <- format(Sys.time(), "%Y-%m-%d", tz = "Asia/Manila")
publication$daily_success <- if (!publication$healthy) "" else if (publication$trigger == "schedule") today else
  if (file.exists(previous)) read_json(previous)$daily_success else ""
write_json(publication, path, auto_unbox = TRUE, digits = NA)
verified <- read_json(path, simplifyVector = TRUE)
if (file.exists(previous)) {
  old <- read_json(previous,simplifyVector=TRUE)
  stopifnot(setequal(names(verified$series),names(old$series)))
  for (iso in names(old$series)) {
    before <- old$series[[iso]]$deaths
    after <- verified$series[[iso]]$deaths
    changed <- !identical(as.numeric(head(after,length(before))),as.numeric(before))
    if (changed) {
      ok <- any(vapply(publication$checks,function(x) identical(x$iso,iso) && x$status=="Provisional revision",logical(1)))
      stopifnot(ok,iso %in% c("AUS","JPN","SGP"),file.exists(file.path(root,paste0("revision-",iso,".csv"))),
        identical(as.numeric(head(after,length(before)-12)),as.numeric(head(before,-12))),
        all(abs(head(after,length(before))-before)<=.05*before))
    }
    if (length(after)<length(before) ||
        !identical(old$series[[iso]]$basis,verified$series[[iso]]$basis) ||
        !identical(old$catalog$First[old$catalog$ISO3==iso],verified$catalog$First[verified$catalog$ISO3==iso]))
      stop("Publication held for historical review: ",iso)
  }
}
stopifnot(nrow(verified$catalog) == 12L, length(verified$predictions) == 10L)
