#' Set the area north of the Sahara to zero, for the maps
#'
#' For each layer (species) not in `keep`, cells north of the Sahara that have
#' a value are set to 0, so the Iris maps draw them in the paper colour. NA
#' cells (sea) stay NA. Layers in `keep` are unchanged. For the maps only: the
#' prediction rasters, cubes and country rasters are not zeroed.
#'
#' Works on the continental rasters and on the country crops of them: `north`
#' is cropped to `r`, and resampled (nearest cell) only if the grids differ.
#'
#' @param r SpatRaster, one layer per species (a 0 / 1 binary raster works too)
#' @param north SpatRaster from make_north_of_sahara()
#' @param keep species to leave unchanged, e.g.
#'   find_north_of_sahara_species()$species
#' @return `r` with the area zeroed
#' @author geryan
#' @export
zero_north_of_sahara <- function(
    r,
    north,
    keep = character()
){

  if (all(names(r) %in% keep)) {
    return(r)
  }

  overlap <- terra::intersect(
    terra::ext(north),
    terra::ext(r)
  )

  if (is.null(overlap)) {
    return(r)
  }

  n <- terra::crop(
    north,
    r,
    snap = "near"
  )

  if (!terra::compareGeom(n, r[[1]], stopOnError = FALSE)) {
    n <- terra::resample(
      north,
      r[[1]],
      method = "near"
    )
  }

  if (all(is.na(terra::values(n)))) {
    return(r)
  }

  layers <- lapply(
    names(r),
    function(sp){
      l <- r[[sp]]
      if (sp %in% keep) {
        return(l)
      }
      terra::ifel(
        !is.na(n) & !is.na(l),
        0,
        l
      )
    }
  )

  out <- terra::rast(layers)

  names(out) <- names(r)

  out

}
