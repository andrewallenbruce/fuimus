# Lagged rate of return

Lagged rate of return

## Usage

``` r
rate_of_return(df, col, n = 1, fill_na = 1L)
```

## Arguments

- df:

  data frame

- col:

  numeric column

- n:

  `<int>` values to offset

- fill_na:

  `<int>` fill value for any NAs; default is 1

## Examples

``` r
mock_provider(2020:2025) |>
  dplyr::group_by(group) |>
  rate_of_return(payment)
#> # A tibble: 12 × 4
#>     year group payment payment_ror
#>    <int> <chr>   <int>       <dbl>
#>  1  2020 A       13191       1    
#>  2  2021 A       12571       0.953
#>  3  2022 A       15283       1.22 
#>  4  2023 A       13783       0.902
#>  5  2024 A       17390       1.26 
#>  6  2025 A       13623       0.783
#>  7  2020 B       11656       1    
#>  8  2021 B       12024       1.03 
#>  9  2022 B       19293       1.60 
#> 10  2023 B       11514       0.597
#> 11  2024 B       19529       1.70 
#> 12  2025 B       13159       0.674
```
