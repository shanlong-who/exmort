# Public statistical tables. Keep the same definitions as the calculator workbooks.
# Read the national age/sex cells from the Australian and New Zealand releases.
abs_age_data <- function(item) {
  directory <- item$download_dir
  ages <- c("0-44","45-64","65-74","75-84","85 and over","all ages")
  sex.names <- c(Persons="Total",Males="Male",Females="Female")
  read_panel <- function(file,sheet,current) {
    d <- openxlsx::read.xlsx(file.path(directory,file),sheet,colNames=FALSE,skipEmptyRows=FALSE)
    month.row <- which(d[[3]]=="January")
    stopifnot(length(month.row)==1L,identical(as.character(d[month.row,3:14]),month.name))
    labels <- trimws(d[[1]])
    blocks <- which(grepl("^(Persons|Males|Females), ",labels))
    rows <- list()
    for (b in blocks) {
      label <- strsplit(labels[b],", ",fixed=TRUE)[[1]]
      sex <- sex.names[[label[1]]]
      if (current && !grepl("^[0-9]{4}$",label[2])) next
      if (!current && !tolower(label[2]) %in% ages) next
      ids <- if (current) b+2:7 else seq.int(b+1L,nrow(d))
      if (!current) ids <- head(ids,match(FALSE,grepl("^[0-9]{4}$",labels[ids]),nomatch=length(ids)+1L)-1L)
      for(i in ids) {
        age <- tolower(if(current) labels[i] else label[2])
        year <- as.integer(if(current) label[2] else labels[i])
        stopifnot(age %in% ages,trimws(d[[2]][i])=="no.")
        x <- suppressWarnings(as.numeric(as.character(d[i,3:14])))
        published <- item$data$PERIOD[item$data$YEAR==year]
        stopifnot(all(is.finite(x[published])),all(is.na(x[-published])))
        rows[[length(rows)+1L]] <- data.frame(SEX=sex,AGE_GROUP=switch(age,"all ages"="Total","85 and over"="85+",age),
                                      YEAR=year,PERIOD=published,NO_DEATHS=x[published])
      }
    }
    dplyr::bind_rows(rows)
  }
  old <- read_panel("abs_history.xlsx","Table 4.1",FALSE)
  recent <- read_panel("abs_current.xlsx","Table 2.1",TRUE)
  data <- bind_rows(anti_join(old,recent,by=c("YEAR","PERIOD","SEX","AGE_GROUP")),recent)
  control <- inner_join(filter(data,SEX=="Total",AGE_GROUP=="Total"),item$data,by=c("YEAR","PERIOD"))
  stopifnot(nrow(control)==nrow(item$data),all(control$NO_DEATHS.x==control$NO_DEATHS.y),
            nrow(data)==18L*nrow(control))
  data
}

nz_age_data <- function(item) {
  path <- file.path(item$download_dir,"nz_monthly.xlsx")
  d <- openxlsx::read.xlsx(path,"Data") %>% filter(ethnicity=="Total")
  stopifnot(all(d$sex %in% c("Male","Female")),!anyNA(d$count),
            !anyDuplicated(d[c("year_reg","month_reg","sex","age_group")]))
  data <- transmute(d,YEAR=year_reg,PERIOD=month_reg,SEX=sex,
                    AGE_GROUP=sub("_$","+",sub("_([0-9]+)$","-\\1",age_group)),NO_DEATHS=count)
  data$AGE_GROUP[data$AGE_GROUP=="00-00"] <- "0"
  total <- item$data %>% transmute(YEAR,PERIOD,SEX="Total",AGE_GROUP="All ages (sum of rounded cells)",NO_DEATHS)
  check <- inner_join(summarise(data,n=sum(NO_DEATHS),.by=c(YEAR,PERIOD)),total,by=c("YEAR","PERIOD"))
  stopifnot(nrow(check)==nrow(total),all(check$n==check$NO_DEATHS))
  bind_rows(data,total)
}

jpn.labels <- c(sprintf("%02d-%02d",seq(0,95,5),seq(4,99,5)),">=100","Unknown","Total")
jpn.labels[1] <- "0-04"
clean_jpn <- function(x) gsub("[[:space:]]","",stringi::stri_trans_nfkc(x))
age_names <- function(header) {
  h <- clean_jpn(header)
  h <- sub("\u6b73$","",h)
  h <- chartr("~","-",h)
  id <- match(h,c("100\u6b73\u4ee5\u4e0a","\u4e0d\u8a73"))
  h[!is.na(id)] <- c(">=100","Unknown")[id[!is.na(id)]]
  for(i in 1:20) {
    ages <- c((i-1)*5,i*5-1)
    h[h %in% c(paste(ages,collapse="-"),paste(sprintf("%02d",ages),collapse="-"),jpn.labels[i])] <- jpn.labels[i]
  }
  h
}
count_rows <- function(table,header,rows) {
  cols <- which(header %in% jpn.labels)
  vals <- as.matrix(table[rows,cols,drop=FALSE])
  vals[vals=="-"] <- "0"  # e-Stat's official zero symbol
  storage.mode(vals) <- "numeric"
  stopifnot(nrow(vals)==3L,all(is.finite(vals)),all(vals[1,]==vals[2,]+vals[3,]))
  data.frame(AGE_GROUP=rep(header[cols],each=3), SEX=rep(c("total","male","female"),length(cols)),
             NO_DEATHS=as.vector(vals))
}
read_jpn_month <- function(m, raw.dir) {
  name <- sprintf("%d-%02d.%s",m$year,m$month,if(m$format=="CSV") "csv" else "xls")
  path <- file.path(raw.dir,"japan",name)
  stopifnot(unname(tools::sha256sum(path))==m$sha256)
  if(m$format=="CSV") {
    s <- iconv(readLines(path,warn=FALSE,encoding="unknown"),from="CP932",to="UTF-8")
    n <- grep("0-04\u6b73",s,fixed=TRUE)[1]
    z <- read.csv(text=paste(s[n:length(s)],collapse="\n"),header=FALSE,colClasses="character",
                  check.names=FALSE,fill=TRUE,na.strings="")
    header <- age_names(as.character(z[1,]))
    total.col <- which(clean_jpn(as.character(z[1,]))=="\u7dcf\u6570")[1]
    header[total.col] <- "Total"
    col.sex <- total.col-1L
    row <- which(z[[col.sex]]=="\u7dcf\u6570" &
                 z[[col.sex-1L]] %in% c("\u7dcf\u6570","\u5168\u6b7b\u56e0"))[1]
    stopifnot(any(unlist(z[c(row-1L,row),1:col.sex]) %in% c("\u5f53\u6708",paste0(m$month,"\u6708"))))
    stopifnot(identical(z[[col.sex]][row+0:2],c("\u7dcf\u6570","\u7537","\u5973")))
    out <- count_rows(z,header,row+0:2)
  } else {
    read.sheet <- if (identical(readBin(path,"raw",2),charToRaw("PK"))) readxl::read_xlsx else readxl::read_xls
    out <- bind_rows(lapply(1:2,function(sh) {
      z <- as.data.frame(read.sheet(path,sheet=sh,col_names=FALSE,col_types="text",n_max=16,.name_repair="minimal"))
      cells <- matrix(clean_jpn(as.vector(as.matrix(z))),nrow=nrow(z))
      row <- which(cells=="\u5168\u6b7b\u56e0",arr.ind=TRUE)[1,1]
      stopifnot(any(cells[row+1L,]=="\u7537",na.rm=TRUE),any(cells[row+2L,]=="\u5973",na.rm=TRUE))
      heading <- which(apply(cells,1,function(v) any(grepl("^[0-9]+~[0-9]+$",v))))[1]
      header <- age_names(cells[heading,])
      if(sh==1L) {
        total.col <- which(cells[heading-1L,]=="\u7dcf\u6570")[1]
        stopifnot(!is.na(total.col))
        header[total.col] <- "Total"
      }
      count_rows(z,header,row+0:2)
    }))
  }
  stopifnot(setequal(out$AGE_GROUP,jpn.labels),nrow(out)==3L*length(jpn.labels))
  sums <- summarise(out,total=NO_DEATHS[AGE_GROUP=="Total"],parts=sum(NO_DEATHS[AGE_GROUP!="Total"]),.by=SEX)
  stopifnot(all(sums$total==sums$parts))
  mutate(out,YEAR=m$year,PERIOD=m$month)
}


query <- utils::URLencode("\u9078\u629e\u6b7b\u56e0\u5206\u985e", reserved = TRUE)
fetch_year <- function(year, raw.dir) {
  url <- paste0("https://www.e-stat.go.jp/stat-search/files?cycle=1&layout=dataset",
    "&tclass1=000001053058&tclass2=000001053060&toukei=00450011&tstat=000001028897",
    "&year=", year, "0&query=", query)
  listing <- file.path(raw.dir, sprintf("jpn-list-%d.html", year))
  official_request(url, path = listing)
  articles <- html_elements(read_html(listing), "article.stat-resource_list-item-dataset")
  if (!length(articles)) return(NULL)
  fields <- strsplit(html_text2(articles), "\n", fixed = TRUE)
  title <- vapply(fields, "[", "", 6L)
  month <- as.integer(sub(".*\u5e74([0-9]+)\u6708.*", "\\1", vapply(fields, "[", "", 3L)))
  keep <- grepl("\u9078\u629e\u6b7b\u56e0\u5206\u985e", title) &
    !grepl("(2)", title, fixed = TRUE)
  files <- html_element(articles[keep], "a[data-file_type]")
  links <- html_attr(files, "href")
  formats <- sub("[[:space:]].*$", "", html_attr(files, "data-file_type"))
  stopifnot(all(formats %in% c("EXCEL", "CSV")))
  data <- data.frame(year = year, month = month[keep], format = formats,
                     url = paste0("https://www.e-stat.go.jp", links))
  stopifnot(!anyNA(links), !anyDuplicated(data$month), setequal(data$month, seq_len(max(data$month))))
  data
}

fetch_japan <- function(year, directory) {
  dir.create(file.path(directory, "japan"), recursive = TRUE, showWarnings = FALSE)
  years <- seq(year, as.integer(format(Sys.Date(), "%Y")))
  manifest <- bind_rows(lapply(years, fetch_year, raw.dir = directory)) %>% arrange(year, month)
  stopifnot(nrow(manifest) > 0, all(startsWith(manifest$url, "https://www.e-stat.go.jp/stat-search/file-download?")))
  detail <- bind_rows(lapply(seq_len(nrow(manifest)), function(i) {
    m <- manifest[i, ]
    path <- sprintf("%d-%02d.%s", m$year, m$month, if (m$format == "CSV") "csv" else "xls")
    official_request(m$url, path = file.path(directory, "japan", path))
    read_jpn_month(m, directory)
  }))
  counts <- filter(detail, SEX == "total", AGE_GROUP == "Total")
  list(data = counts, detail = detail, urls = manifest$url)
}

fetch_un <- function(iso) {
  code <- switch(iso, BRN = "96", NIU = "570")
  country <- switch(iso, BRN = "Brunei Darussalam", NIU = "Niue")
  basis <- switch(iso, BRN = "registration", NIU = "occurrence")
  url <- paste0("https://data.un.org/Data.aspx?d=POP&f=tableCode%3A65%3BcountryCode%3A", code)
  tables <- html_table(read_html(httr2::resp_body_string(official_request(url))), convert = FALSE)
  d <- as.data.frame(tables[[2]])[, 1:8]
  stopifnot(identical(names(d), c("Country or Area","Year","Area","Month","Record Type",
                                   "Reliability","Source Year","Value")),
    all(d[[1]] == country), all(d$Area == "Total"),
    all(d[[5]] == paste("Data tabulated by year of", basis)),
    all(d$Reliability == "Final figure, complete"))
  # The final displayed year can be cut off by UNdata pagination.
  last <- min(as.integer(d$Year))
  if (sum(d$Year == last) < 13L) d <- d[d$Year != last, ]
  d$Value <- official_number(d$Value)
  series <- bind_rows(lapply(split(d, d$Year), function(x) {
    stopifnot(nrow(x) == 13L, setequal(x$Month, c("Total", month.name)),
              sum(x$Value[x$Month != "Total"]) == x$Value[x$Month == "Total"])
    data.frame(YEAR = as.integer(x$Year[1]), PERIOD = 1:12, NO_DEATHS = x$Value[match(month.name, x$Month)],
               RELIABILITY = "Final figure, complete")
  }))
  list(data = series, detail = series, urls = url)
}

fetch_korea <- function() {
  url <- "https://www.currentq.kr/indicators/deaths"
  page <- read_html(httr2::resp_body_string(official_request(url)))
  d <- html_table(page, convert = FALSE)[[1]]
  stopifnot(identical(html_text2(html_elements(page, "h1")), "사망자 수"), grepl("KOSIS", html_text2(page)),
            identical(names(d)[1:2], c("시점","값")), all(grepl("^[0-9]{4}[.][0-9]{2}$", d[[1]])),
            all(grepl("^[0-9,]+명$", d[[2]])), nrow(d) >= 24L)
  list(urls = url, data = data.frame(YEAR = as.integer(substr(d[[1]], 1, 4)),
    PERIOD = as.integer(substr(d[[1]], 6, 7)), NO_DEATHS = official_number(sub("명$", "", d[[2]]))))
}

retrieve_series <- function(iso, row) {
  result <- switch(iso,
    JPN = fetch_japan(as.integer(substr(row$Last, 1, 4)), tempfile()),
    BRN = , NIU = fetch_un(iso), KOR = fetch_korea(),
    fetch_official_data(iso, tempdir()))
  if (iso == "AUS") result$detail <- abs_age_data(result)
  if (iso == "NZL") result$detail <- nz_age_data(result)
  result$basis <- public_basis[[iso]]
  result
}
