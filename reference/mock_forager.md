# Generate mock coding/billing data frame

Generate mock coding/billing data frame

## Usage

``` r
mock_forager(rows = 10, nest = FALSE)
```

## Arguments

- rows:

  `<int>` number of rows to generate; default is 10

- nest:

  `<lgl>` whether to nest the dates column; default is `FALSE`

## Value

A [tibble](https://tibble.tidyverse.org/reference/tibble-package.html)

## See also

Other mock:
[`mock_provider()`](https://andrewallenbruce.github.io/fuimus/reference/mock_provider.md),
[`random_npi_generator()`](https://andrewallenbruce.github.io/fuimus/reference/random_npi_generator.md)

## Examples

``` r
mock_forager(rows = 5)
#> # A tibble: 5 × 9
#>   id    payer   class balance date_of_service date_of_release date_of_submission
#>   <chr> <fct>   <ord>   <dbl> <date>          <date>          <date>            
#> 1 0001  Cigna   Seco…   145.  2026-03-13      2026-03-24      2026-03-25        
#> 2 0002  Medica… Seco…   330.  2026-04-13      2026-04-28      2026-05-01        
#> 3 0003  UHC     Seco…    21.4 2026-10-13      2026-10-24      2026-10-25        
#> 4 0004  BCBS    Prim…    33.4 2026-11-13      2026-11-19      2026-11-20        
#> 5 0005  MAO     Seco…    55.0 2026-02-13      2026-02-21      2026-02-23        
#> # ℹ 2 more variables: date_of_acceptance <date>, date_of_adjudication <date>
```
