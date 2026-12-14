# Expand date range to include all dates

Expand date range to include all dates

## Usage

``` r
expand_date_range(x, name = "date")
```

## Arguments

- x:

  `<date>` vector of dates

- name:

  `<chr>` new column name for vector of dates

## Value

`<tbl>` with expanded date range

## Examples

``` r
x = data.frame(
  date = seq.Date(
    from = Sys.Date(),
    to = Sys.Date() + 257,
    by = 5L
  )
)

expand_date_range(x)
#> ! Expressions will be optimised where possible.
#> 
#> Optimised expressions are independent from unoptimised ones and typical
#> data-masking rules may not apply
#> 
#> Run `fastplyr::fastplyr_disable_optimisations()` to disable optimisations
#> globally
#> 
#> Run `fastplyr::fastplyr_disable_informative_msgs()` to disable this and other
#> informative messages
#> This message is displayed once per session.
#> # A tibble: 52 × 10
#>    date        year quarter month month_l  week   day  yday  wday wday_l
#>    <date>     <int>   <int> <int> <ord>   <int> <int> <int> <int> <ord> 
#>  1 2026-12-14  2026       4    12 Dec        50    14   347     1 Mon   
#>  2 2026-12-19  2026       4    12 Dec        51    19   352     6 Sat   
#>  3 2026-12-24  2026       4    12 Dec        52    24   357     4 Thu   
#>  4 2026-12-29  2026       4    12 Dec        52    29   362     2 Tue   
#>  5 2027-01-03  2027       1     1 Jan         1     3     2     7 Sun   
#>  6 2027-01-08  2027       1     1 Jan         2     8     7     5 Fri   
#>  7 2027-01-13  2027       1     1 Jan         2    13    12     3 Wed   
#>  8 2027-01-18  2027       1     1 Jan         3    18    17     1 Mon   
#>  9 2027-01-23  2027       1     1 Jan         4    23    22     6 Sat   
#> 10 2027-01-28  2027       1     1 Jan         4    28    27     4 Thu   
#> # ℹ 42 more rows
```
