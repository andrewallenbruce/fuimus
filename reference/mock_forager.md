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
#> 1 0001  Cigna   Seco…   145.  2026-03-14      2026-03-25      2026-03-26        
#> 2 0002  Medica… Seco…   330.  2026-04-14      2026-04-29      2026-05-02        
#> 3 0003  UHC     Seco…    21.4 2026-10-14      2026-10-25      2026-10-26        
#> 4 0004  BCBS    Prim…    33.4 2026-11-14      2026-11-20      2026-11-21        
#> 5 0005  MAO     Seco…    55.0 2026-02-14      2026-02-22      2026-02-24        
#> # ℹ 2 more variables: date_of_acceptance <date>, date_of_adjudication <date>
```
