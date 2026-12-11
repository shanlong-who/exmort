# Public Western Pacific mortality series

The catalogue covers 28 countries. Open the status, date basis and
source fields before selecting a series. A file column identifies
bundled data. Collection identifies ten default datasets, two
supplementary datasets and sixteen source records. Historical source
records retain their dates. Counts are national, all-cause monthly
observations. Coverage, revision status, completeness and available
subgroups vary by source.

## Usage

``` r
wpr_mortality_catalog()

wpr_mortality_data(iso3)
```

## Arguments

- iso3:

  A single three-letter country code from the catalogue.

## Value

`wpr_mortality_catalog()` returns one row per country.
`wpr_mortality_data()` returns the national mortality records used by
the calculator. Both functions read their inputs from the installed
package.

## Examples

``` r
catalog <- wpr_mortality_catalog()
subset(catalog, ISO3 == "JPN", c(Country, First, Last, Basis))
#>   Country   First    Last                                            Basis
#> 8   Japan 2015-01 2026-07 Month of occurrence; Japanese nationals in Japan
head(wpr_mortality_data("BRN"))
#>   YEAR PERIOD NO_DEATHS            RELIABILITY           COUNTRY ISO3
#> 1 2013      1       103 Final figure, complete Brunei Darussalam  BRN
#> 2 2013      2       101 Final figure, complete Brunei Darussalam  BRN
#> 3 2013      3       121 Final figure, complete Brunei Darussalam  BRN
#> 4 2013      4       112 Final figure, complete Brunei Darussalam  BRN
#> 5 2013      5       115 Final figure, complete Brunei Darussalam  BRN
#> 6 2013      6       114 Final figure, complete Brunei Darussalam  BRN
#>   WM_IDENTIFIER CAUSE           AREA AGE_GROUP   SEX DAYS
#> 1         Month Total National level     Total Total   31
#> 2         Month Total National level     Total Total   28
#> 3         Month Total National level     Total Total   31
#> 4         Month Total National level     Total Total   30
#> 5         Month Total National level     Total Total   31
#> 6         Month Total National level     Total Total   30
```
