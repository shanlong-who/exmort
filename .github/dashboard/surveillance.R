# Calendar-adjusted short-horizon candidates. Each call sees only earlier months.
month_number <- function(x) x$YEAR*12 + x$PERIOD - 1
calendar_frame <- function(k) {
  date <- as.Date(sprintf("%04d-%02d-01", k%/%12, k%%12+1))
  days <- as.numeric(as.Date(format(date + 32, "%Y-%m-01")) - date)
  data.frame(YEAR=k%/%12, PERIOD=k%%12+1, days=days)
}
stable_history <- function(d, origin, years=5L, exclude=TRUE, gap=0L) {
  k <- month_number(d)
  ok <- k < origin - gap & (!exclude | !d$YEAR %in% 2020:2022)
  tail(d[ok,,drop=FALSE],years*12L)
}
seasonal_fit <- function(d, target, trend=TRUE) {
  k <- month_number(d)
  stopifnot(nrow(d)>=36L, all(k < min(month_number(target))))
  x <- function(t) {
    a <- 2*pi*t/12
    cbind(1,(t-max(k))/12,sin(a),cos(a),sin(2*a),cos(2*a))
  }
  X <- x(k)
  z <- log((d$NO_DEATHS+.5)/calendar_frame(k)$days)
  w <- rep(1,length(z))
  for(i in 1:4) {
    fit <- lm.wfit(X,z,w)
    scale <- max(mad(fit$residuals),1/sqrt(mean(d$NO_DEATHS)+.5))
    w <- pmin(1,1.5*scale/pmax(abs(fit$residuals),1e-8))
  }
  X.new <- x(month_number(target))
  log.rate <- drop(X.new %*% fit$coefficients)
  if (!trend) {
    seasonal <- 3:6
    level <- median(tail(z-drop(X[,seasonal] %*% fit$coefficients[seasonal]),12))
    log.rate <- level + drop(X.new[,seasonal] %*% fit$coefficients[seasonal])
  }
  expected <- pmax(.5,exp(log.rate)*calendar_frame(month_number(target))$days-.5)
  variance <- rowSums((X.new %*% solve(crossprod(X,w*X))) * X.new)
  width <- 1.96*sqrt(pmax(1/expected,scale^2)*(1+variance))
  data.frame(EXP_DEATHS=expected,LOWER_LIMIT=expected*exp(-width),UPPER_LIMIT=expected*exp(width))
}

# Empirical scaling fixed before evaluation on 2026 observations.
screen_factor <- 1.515384
rolling_path <- function(d, years=3L) {
  k <- month_number(d)
  stopifnot(!anyDuplicated(k),all(diff(k)==1L))
  first <- max(2023*12,min(k)+36L)
  if (max(k)<first) return(NULL)
  times <- first:(max(k)+1)
  rows <- lapply(times,function(origin) {
    past <- stable_history(d,origin,years)
    if(nrow(past)<36L) return(NULL)
    target <- calendar_frame(origin)
    fit <- seasonal_fit(past,target)
    width <- log(fit$UPPER_LIMIT/fit$EXP_DEATHS)*screen_factor
    data.frame(YEAR=target$YEAR,PERIOD=target$PERIOD,EXP_DEATHS=fit$EXP_DEATHS,
        LOWER_LIMIT=fit$EXP_DEATHS*exp(-width),UPPER_LIMIT=fit$EXP_DEATHS*exp(width),
        TRAIN_FIRST=min(month_number(past)),TRAIN_LAST=max(month_number(past)),N_TRAIN=nrow(past))
  })
  do.call(rbind,rows)
}
monitor_labels <- c(short="Surveillance / rolling 36 months",long="Sensitivity / up to 60 months")
monitor_fits <- function(d) {
  list(short=rolling_path(d,3L),long=rolling_path(d,5L))
}
monitor_tables <- function(item, published=NULL) {
  d <- item$tables$raw_data
  if(!nrow(item$tables$prediction) || max(d$YEAR)<2023) return(item)
  fits <- if(is.null(published)) monitor_fits(d) else published
  paths <- lapply(names(monitor_labels),function(id) {
    p <- fits[[id]]
    if(is.null(p)) return(NULL)
    k <- month_number(p)
    stopifnot(all(diff(k)==1L),all(p$TRAIN_LAST<k),all(p$EXP_DEATHS>0),
      all(p$UPPER_LIMIT>=p$EXP_DEATHS),all(p$LOWER_LIMIT<=p$EXP_DEATHS),
      tail(k,1)==max(month_number(d))+1L,all(p$N_TRAIN>=36))
    ix <- match(k,month_number(d))
    stopifnot(!anyNA(head(ix,-1)))
    p$NO_DEATHS <- d$NO_DEATHS[ix]
    p$EXCESS_DEATHS <- p$NO_DEATHS-p$EXP_DEATHS
    p$P_SCORE <- 100*p$EXCESS_DEATHS/p$EXP_DEATHS
    p$Model <- unname(monitor_labels[id])
    p
  })
  paths <- dplyr::bind_rows(paths)
  if(nrow(paths)) {
    item$tables$forecast <- paths[is.na(paths$NO_DEATHS),]
    item$tables$monitor <- paths[!is.na(paths$NO_DEATHS),]
  }
  item
}


reference_labels <- c(nb="Pre-pandemic / NB (up to 5 years)",historical="Pre-pandemic / mean (up to 5 years)")
reference_paths <- function(d) {
  base <- d[d$YEAR>=2015 & d$YEAR<=2019,]
  post <- d[d$YEAR>=2020,]
  if(!nrow(post) || nrow(base)<36L || any(diff(month_number(base))!=1) ||
    max(month_number(base))!=2019*12+11 || min(base$PERIOD)!=1L) return(NULL)
  base <- tail(base,12L*(nrow(base)%/%12L))
  paths <- lapply(names(reference_labels),function(id){
    fit <- exmort_predict(exmort_fit(base,id),post)
    data.frame(YEAR=post$YEAR,PERIOD=post$PERIOD,fit,NO_DEATHS=post$NO_DEATHS,
      EXCESS_DEATHS=post$NO_DEATHS-fit$EXP_DEATHS,P_SCORE=100*(post$NO_DEATHS/fit$EXP_DEATHS-1),
      Model=unname(reference_labels[id]),BASELINE_START=min(base$YEAR),BASELINE_END=2019)
  })
  do.call(rbind,paths)
}
