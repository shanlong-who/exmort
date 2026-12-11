# Combine observed mortality counts across age groups before fitting

Combine observed mortality counts across age groups before fitting

## Usage

``` r
aggregate_age_groups(data, groups)
```

## Arguments

- data:

  A long mortality data frame with AGE_GROUP, YEAR, PERIOD and
  NO_DEATHS. Include WM_IDENTIFIER (Month or Week), country, sex, area
  and cause identifiers when available. Optional POPULATION is a
  period-specific count of persons. AGE_LOWER and AGE_UPPER are
  inclusive completed years.

- groups:

  Character vector of age labels present in the source.

## Value

A normalized data frame with one row per area, sex and period. Missing
counts, time gaps, overlapping bands and incompatible metadata raise
errors. An incomplete population yields a missing denominator.

## Examples

``` r
x <- data.frame(AGE_GROUP = c("70-74", "75+"), YEAR = 2024, PERIOD = 1,
                WM_IDENTIFIER = "Month", NO_DEATHS = c(30, 45))
aggregate_age_groups(x, c("70-74", "75+"))
#> 
#> Attaching package: ‘dplyr’
#> The following objects are masked from ‘package:stats’:
#> 
#>     filter, lag
#> The following objects are masked from ‘package:base’:
#> 
#>     intersect, setdiff, setequal, union
#> 
#> Attaching package: ‘lubridate’
#> The following objects are masked from ‘package:base’:
#> 
#>     date, intersect, setdiff, union
#>   YEAR PERIOD WM_IDENTIFIER             COUNTRY ISO3 CAUSE           AREA   SEX
#> 1 2024      1         Month Unspecified country  UNK Total National level Total
#>   DAYS NO_DEATHS AGE_GROUP
#> 1   31        75       70+
```
