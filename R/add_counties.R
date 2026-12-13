#' Add county, FIPS, and geometry to data frame with zip codes
#'
#' @param x `<data.frame>` with at least two columns: state abbreviations & zip codes
#' @param col_state `<character>` name of column containing state abbreviations
#' @param col_zip `<character>` name of column containing zip codes
#' @param fips `<logical>` add county FIPS code column, default is `FALSE`
#' @param geo `<logical>` add county geometry column, default is `FALSE`
#' @param sf `<logical>` convert to an `sf` object, default is `FALSE`
#' @examples
#' (x <- dplyr::tibble(state = "GA", zip = "31605"))
#'
#' # Add county and latitude/longitude
#' x |> add_counties("state", "zip")
#'
#' # Add county FIPS
#' x |> add_counties("state", "zip", fips = TRUE)
#'
#' # Add county `geometry` column
#' x |> add_counties("state", "zip", fips = TRUE, geo = TRUE)
#'
#' # Convert to an `sf` object
#' x |> add_counties("state", "zip", fips = TRUE, geo = TRUE, sf = TRUE)
#' @export
add_counties <- function(
  x,
  col_state = "state",
  col_zip = "zip",
  fips = FALSE,
  geo = FALSE,
  sf = FALSE
) {
  collapse::gv(x, col_zip) <- zipcodeR::normalize_zip(x[[col_zip]])

  x <- collapse::join(
    x,
    cheapr::fast_df(
      .args = list(
        zip = zipcodeR::zip_code_db[["zipcode"]],
        county = gsub(
          " County",
          "",
          zipcodeR::zip_code_db[["county"]],
          fixed = TRUE
        ),
        state = zipcodeR::zip_code_db[["state"]],
        lat = zipcodeR::zip_code_db[["lat"]],
        lng = zipcodeR::zip_code_db[["lng"]]
      )
    ),
    on = rlang::set_names(c("state", "zip"), c(col_state, col_zip)),
    verbose = 0L
  )

  if (fips) {
    x <- collapse::av(
      x,
      county_fips = purrr::map2_chr(x$lng, x$lat, maybe_fips)
    )
    if (geo) {
      x$geometry <- purrr::map_vec(x$county_fips, maybe_geo)
    }
  }

  if (sf) {
    x <- sf::st_as_sf(
      x,
      coords = c("lng", "lat"),
      crs = sf::st_crs(4326),
      na.fail = FALSE
    )
  }
  return(x)
}

#' @noRd
maybe_fips <- purrr::possibly(fipio::coords_to_fips, NA_character_)

#' @noRd
maybe_geo <- purrr::possibly(fipio::fips_geometry, NA_character_)

# dplyr::tibble(
#   city = c('Mount Zion', 'Montezuma', 'Thomaston'),
#   state = fct_stabb(rep('GA', 3)),
#   county = c('Carroll', 'Macon', 'Upson'),
#   zip = c('30150', '31063', '30286'),
#   county_fips = c('13045', '13193', '13293')
# )
