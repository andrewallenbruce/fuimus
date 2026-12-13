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
#>  1 2026-12-13  2026       4    12 Dec        50    13   346     7 Sun   
#>  2 2026-12-18  2026       4    12 Dec        51    18   351     5 Fri   
#>  3 2026-12-23  2026       4    12 Dec        51    23   356     3 Wed   
#>  4 2026-12-28  2026       4    12 Dec        52    28   361     1 Mon   
#>  5 2027-01-02  2027       1     1 Jan         1     2     1     6 Sat   
#>  6 2027-01-07  2027       1     1 Jan         1     7     6     4 Thu   
#>  7 2027-01-12  2027       1     1 Jan         2    12    11     2 Tue   
#>  8 2027-01-17  2027       1     1 Jan         3    17    16     7 Sun   
#>  9 2027-01-22  2027       1     1 Jan         4    22    21     5 Fri   
#> 10 2027-01-27  2027       1     1 Jan         4    27    26     3 Wed   
#> # ℹ 42 more rows
```
