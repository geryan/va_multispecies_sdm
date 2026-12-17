#' Outline of the land a raster covers
#'
#' The cells of the first layer that are not NA, dissolved into one polygon.
#' The Iris maps draw it as a thin line in the ink colour: the paper colour of
#' zero cells is close to white, and on a projector the Sahara would otherwise
#' merge with the slide. It also rings the large lakes. ~0.1 s for the
#' continental 10 km grid.
#'
#' @param r SpatRaster
#' @return SpatVector of polygons, or NULL if every cell is NA
#' @author geryan
#' @export
land_outline <- function(r){

  land <- terra::as.polygons(
    !is.na(r[[1]]),
    dissolve = TRUE
  )

  land <- land[land[[1]][, 1] == 1]

  if (nrow(land) == 0) {
    return(NULL)
  }

  land

}
