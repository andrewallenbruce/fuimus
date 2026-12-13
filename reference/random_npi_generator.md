# Generate random NPIs

Generate random NPIs

## Usage

``` r
random_npi_generator(n)
```

## Arguments

- n:

  `<integer>` Number of NPIs to generate

## Value

`<character>` vector of `n` NPIs

## See also

Other mock:
[`mock_forager()`](https://andrewallenbruce.github.io/fuimus/reference/mock_forager.md),
[`mock_provider()`](https://andrewallenbruce.github.io/fuimus/reference/mock_provider.md)

## Examples

``` r
random_npi_generator(10)
#>  [1] "2675828234" "2748164942" "2600648337" "2075297146" "2157046473"
#>  [6] "2185882406" "2749232706" "1683507194" "2880451692" "2829386838"

x <- random_npi_generator(100)

x[collapse::whichv(purrr::map_lgl(x, is_valid_npi), TRUE)]
#> [1] "1042288948" "1318886078" "2162607651" "1814750372"
```
