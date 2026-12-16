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
[`mock_provider()`](https://andrewallenbruce.github.io/fuimus/reference/mock_provider.md)

## Examples

``` r
mock_forager(rows = 5)
#> # A tibble: 5 × 9
#>   id    payer   class balance date_of_service date_of_release date_of_submission
#>   <chr> <fct>   <ord>   <dbl> <date>          <date>          <date>            
#> 1 0001  Medica… Seco…   109.  2026-04-16      2026-04-24      2026-04-29        
#> 2 0002  MAO     Prim…   125.  2026-08-16      2026-08-24      2026-08-29        
#> 3 0003  Humana  Seco…    43.8 2026-03-16      2026-03-30      2026-04-03        
#> 4 0004  Cigna   Prim…   194.  2026-11-16      2026-12-02      2026-12-03        
#> 5 0005  Cigna   Prim…    76.5 2026-12-16      2026-12-30      2026-12-30        
#> # ℹ 2 more variables: date_of_acceptance <date>, date_of_adjudication <date>
```
