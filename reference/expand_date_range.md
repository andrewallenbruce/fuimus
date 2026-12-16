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
#>  1 2026-12-16  2026       4    12 Dec        50    16   349     3 Wed   
#>  2 2026-12-21  2026       4    12 Dec        51    21   354     1 Mon   
#>  3 2026-12-26  2026       4    12 Dec        52    26   359     6 Sat   
#>  4 2026-12-31  2026       4    12 Dec        53    31   364     4 Thu   
#>  5 2027-01-05  2027       1     1 Jan         1     5     4     2 Tue   
#>  6 2027-01-10  2027       1     1 Jan         2    10     9     7 Sun   
#>  7 2027-01-15  2027       1     1 Jan         3    15    14     5 Fri   
#>  8 2027-01-20  2027       1     1 Jan         3    20    19     3 Wed   
#>  9 2027-01-25  2027       1     1 Jan         4    25    24     1 Mon   
#> 10 2027-01-30  2027       1     1 Jan         5    30    29     6 Sat   
#> # ℹ 42 more rows
```
