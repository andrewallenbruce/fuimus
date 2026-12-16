# Generate simple data frame for testing

Generate simple data frame for testing

## Usage

``` r
mock_provider(years)
```

## Arguments

- years:

  `<int>` vector (`c(2020, 2021, 2023)`) or sequence of years
  (`2010:2020`)

## Value

A [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)
containing the search results.

## See also

Other mock:
[`mock_forager()`](https://andrewallenbruce.github.io/fuimus/reference/mock_forager.md)

## Examples

``` r
mock_provider(2010:2020)
#> # A tibble: 22 × 3
#>     year group payment
#>    <int> <chr>   <int>
#>  1  2010 A       16671
#>  2  2011 A       16270
#>  3  2012 A       10974
#>  4  2013 A       13185
#>  5  2014 A       15375
#>  6  2015 A       18048
#>  7  2016 A       14519
#>  8  2017 A       11610
#>  9  2018 A       16095
#> 10  2019 A       17669
#> # ℹ 12 more rows

mock_provider(c(2020, 2021, 2023))
#> # A tibble: 6 × 3
#>    year group payment
#>   <dbl> <chr>   <int>
#> 1  2020 A       12526
#> 2  2021 A       13716
#> 3  2023 A       18286
#> 4  2020 B       16139
#> 5  2021 B       19149
#> 6  2023 B       17367
```
