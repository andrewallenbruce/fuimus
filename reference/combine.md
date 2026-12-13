# Combine multiple columns into one

Combine multiple columns into one

## Usage

``` r
combine(data, name = combined, columns, sep = "-")
```

## Arguments

- data:

  `<data.frame>` or `<tibble>`

- name:

  new column name, unquoted, default is `combined`

- columns:

  `<chr>` vector of columns to combine

- sep:

  separator between combined row data, default is `"-"`

## Value

A `<tibble>` with combined columns

## Examples

``` r
x <- mock_forager()

x[1, 1] <- ""

combine(x, payer, c("payer", "id"))
#> # A tibble: 10 × 8
#>    payer        class balance date_of_service date_of_release date_of_submission
#>    <chr>        <ord>   <dbl> <date>          <date>          <date>            
#>  1 BCBS-        Seco… 102.    2026-06-13      2026-07-04      2026-07-08        
#>  2 Anthem-00002 Seco… 102.    2026-05-13      2026-05-20      2026-05-22        
#>  3 Anthem-00003 Prim… 150.    2026-11-13      2026-11-16      2026-11-24        
#>  4 Cigna-00004  Seco…   0.513 2026-05-13      2026-05-21      2026-05-21        
#>  5 MAO-00005    Seco… 100.    2026-04-13      2026-04-27      2026-04-30        
#>  6 Medicaid-00… Seco… 171.    2026-10-13      2026-10-20      2026-10-21        
#>  7 Centene-000… Prim… 130.    2026-04-13      2026-04-20      2026-04-26        
#>  8 Medicare-00… Seco… 114.    2026-02-13      2026-02-22      2026-02-25        
#>  9 Medicare-00… Seco… 247.    2026-07-13      2026-07-21      2026-07-22        
#> 10 BCBS-00010   Seco…  52.2   2026-04-13      2026-04-29      2026-05-02        
#> # ℹ 2 more variables: date_of_acceptance <date>, date_of_adjudication <date>
```
