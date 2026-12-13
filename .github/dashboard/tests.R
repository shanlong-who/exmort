# Integration fixtures use only public files and a temporary copy.
source(".github/dashboard/agency_sources.R")
source(".github/dashboard/sync.R")
source(".github/dashboard/public_tables.R", encoding = "UTF-8")
folder <- tempfile()
dir.create(folder)
fails <- function(expr) inherits(try(force(expr), silent = TRUE), "try-error")
fixture <- function(iso) {
  row <- calculator_catalog[calculator_catalog$ISO3 == iso,]
  src <- file.path("inst/app/XLSX/public", row$File)
  stopifnot(file.copy(src,folder,overwrite=TRUE))
  old <- read.xlsx(src,1)
  d <- total_rows(old,iso)
  d <- arrange(d, YEAR, PERIOD)
  list(row=row, old=old, d=d)
}
# Keep tests valid as the last published month moves. Truncate in a throwaway fixture.
f <- fixture("MNG")
old <- head(f$old,-3)
row <- f$row
row$Last <- max(month_id(old))
row$Months <- nrow(old)
book <- loadWorkbook(file.path(folder,row$File))
deleteData(book,1,cols=seq_len(ncol(f$old)),rows=(nrow(old)+2):(nrow(f$old)+1),gridExpand=TRUE)
saveWorkbook(book,file.path(folder,row$File),overwrite=TRUE)
item <- list(data=f$d, basis=row$Basis, urls="https://data.1212.mn/")
decide <- function(it) assess_series(row,old,it)
a <- decide(item)
stopifnot(a$status=="Extended", a$extra==3L, a$changes == 0L)
updated <- append_release(folder,row,old,item,a)
after <- read.xlsx(file.path(folder,row$File),1)
stopifnot(identical(updated$row$Last,f$row$Last),all(after$NO_DEATHS==f$d$NO_DEATHS),
          assess_series(updated$row,after,item)$status=="Matched")
bad <- item
bad$data$NO_DEATHS[1] <- bad$data$NO_DEATHS[1]+1
stopifnot(decide(bad)$status=="Review revision")
bad <- item
bad$basis <- "Changed basis"
stopifnot(fails(decide(bad)))
for (values in list(-1,1.5,NA_real_,Inf)) {
  bad <- item
  bad$data$NO_DEATHS[1] <- values
  stopifnot(fails(decide(bad)))
}
for (data in list(f$d[-3,], rbind(f$d,f$d[1,]), tail(f$d,3))) {
  bad <- item
  bad$data <- data
  stopifnot(fails(decide(bad)))
}
bad <- item
bad$data <- head(old,-1)
stopifnot(decide(bad)$status=="Earlier coverage")
bad$data <- transform(head(old,1),YEAR=as.integer(format(Sys.Date(),"%Y"))+1L)
stopifnot(fails(decide(bad)))
bad$data <- f$d
bad$data$NO_DEATHS[nrow(f$d)] <- 0
stopifnot(decide(bad)$status=="Review zero")
for (iso in names(public_basis)) {
  f <- fixture(iso)
  stopifnot(identical(f$row$Basis, public_basis[[iso]]))
  years <- month_id(f$d)
  item <- list(data=f$d,detail=f$old,urls="https://example.org/",basis=f$row$Basis)
  stopifnot(assess_series(f$row,f$old,item)$status=="Matched")
}
for (iso in names(manual_domains)) {
  f <- fixture(iso)
  anchor <- tail(month_id(f$d),2)
  data <- paste(anchor,tail(f$d$NO_DEATHS,2),sep=",")
  if (iso=="TUV") data <- paste(data,tail(f$old$NO_DEATHS[f$old$SEX=="Female"],2),
                              tail(f$old$NO_DEATHS[f$old$SEX=="Male"],2),sep=",")
  input <- paste(data, collapse=";")
  link <- paste0("https://www.", manual_domains[[iso]], "/public")
  item <- manual_series(iso,input,link)
  f$row$Last <- anchor[1]
  f$row$Months <- f$row$Months-1
  old <- f$old[month_id(f$old) <= anchor[1],]
  stopifnot(assess_series(f$row,old,item)$status=="Extended",
            fails(manual_series(iso,input,"https://example.org/invalid")),
            fails(manual_series(iso,"2023-03,1",link)))
}
stopifnot(fails(manual_series("TUV","2024-01,3,1,1;2024-02,2,1,1","https://stats.gov.tv/test")))
message("Passed public workbook checks, append/replay, revision, gap, duplicate, date, basis and manual tests.")

source(".github/dashboard/surveillance.R")
f <- fixture("SGP")
it <- list(data=f$d,basis=f$row$Basis,urls="https://tablebuilder.singstat.gov.sg/")
n <- nrow(it$data)
it$data$NO_DEATHS[n] <- it$data$NO_DEATHS[n]+1
check <- reconcile_release(f$row,f$old,it)
stopifnot(check$status=="Provisional revision",check$changes==1L)
append_release(folder,f$row,f$old,it,check)
stopifnot(identical(read.xlsx(file.path(folder,f$row$File),1)$NO_DEATHS,it$data$NO_DEATHS))
it$data$NO_DEATHS[n-12] <- it$data$NO_DEATHS[n-12]+1
stopifnot(reconcile_release(f$row,f$old,it)$status=="Review revision")
it$data$NO_DEATHS[n-12] <- f$d$NO_DEATHS[n-12]
it$data$NO_DEATHS[n] <- it$data$NO_DEATHS[n]*2
stopifnot(reconcile_release(f$row,f$old,it)$status=="Review revision")
d <- f$d
p <- rolling_path(d)
d$NO_DEATHS[n] <- 2*d$NO_DEATHS[n]
q <- rolling_path(d)
stopifnot(isTRUE(all.equal(head(p,-1),head(q,-1))),all(p$N_TRAIN==36L),all(p$TRAIN_LAST<month_number(p)))
message("Revision limits and out-of-sample prediction checks passed.")

# Simulate the English table being unavailable. The alternate table must have the same series keys.
meta <- list(title="НАС БАРАЛТ",variables=list(
  list(text="Бүс",code="r",valueTexts=list("Улсын дүн"),values=list("0")),
  list(text="Сар",code="m",valueTexts=list("2025-01","2025-02"),values=list("1","2"))))
official_json <- function(url,body=NULL) {
  if(grepl("/en/",url)) stop(structure(list(message="test"),class=c("httr2_http_400","error","condition")))
  if(is.null(body)) return(meta)
  list(data=list(list(key=list("0","1"),values=list("30")),list(key=list("0","2"),values=list("28"))))
}
stopifnot(sum(fetch_mongolia(tempdir())$data$NO_DEATHS)==58)
meta$variables[[1]]$valueTexts <- list("Not national")
stopifnot(fails(fetch_mongolia(tempdir())))
