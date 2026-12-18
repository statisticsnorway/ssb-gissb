# -*- coding: utf-8 -*-

#' Convert coordinates to Google Maps
#'
#' @title Convert coordinates to Google Maps format
#' @description The function `coords_to_google` converts the coordinates of
#'   an `sf` point object to a `"lat, lon"` character column (`coords_google` in
#'   WGS84 / EPSG:4326) that can be copied directly into Google Maps.
#'
#' @param coords An `sf` object with a point geometry column that will be
#'   converted to CRS 4326.
#' @param crs_out Numeric EPSG code for the coordinate reference system (CRS) of
#'   the geometry column in the returned `sf` object. Default is `25833`.
#'
#' @return An `sf` object with a new column added (`coords_google`), and a
#'   geometry column in the chosen `crs_out`.
#'
#' @examples
#' coords_to_google(nodes_sampledata[1:5, ])
#'
#' \donttest{
#' address_to_coords(zip_code = "0185", address = "Schweigaards gate 10") %>%
#'   coords_to_google()
#' }
#'
#' @encoding UTF-8
#' @export
coords_to_google <- function(coords, crs_out = 25833) {
  if (is.null(coords)) {
    message("`coords` is NULL. Returning NULL.")
    return(invisible(NULL))
  }
  coords_4326 <- sf::st_transform(sf::st_geometry(coords), crs = 4326)
  xy_4326 <- sf::st_coordinates(coords_4326)

  coords$coords_google <- paste0(
    as.numeric(as.character(xy_4326[, "Y"])),
    ", ",
    as.numeric(as.character(xy_4326[, "X"]))
  )

  geom_col <- attr(coords, "sf_column")
  other_cols <- setdiff(names(coords), geom_col)
  coords <- coords[, c(other_cols, geom_col)]

  if (!identical(sf::st_crs(coords)$epsg, as.integer(crs_out))) {
    coords <- sf::st_transform(coords, crs = crs_out)
  }

  return(coords)
}
