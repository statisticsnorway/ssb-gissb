#' Rename the active geometry column of an sf object
#'
#' @param x An `sf` object.
#' @param name Character string with the new geometry column name.
#'
#' @return The input `sf` object with the active geometry column renamed.
rename_geometry <- function(x, name = "geometry") {
  
  if (!inherits(x, "sf")) {
    stop("x must be an sf object.")
  }
  
  if (!is.character(name) || length(name) != 1 || is.na(name)) {
    stop("name must be a single character string.")
  }
  
  geometry_col <- attr(x, "sf_column")
  
  names(x)[names(x) == geometry_col] <- name
  sf::st_geometry(x) <- name
  
  x
}
