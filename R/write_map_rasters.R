#' Write the continental rasters the maps are drawn from
#'
#' The layers of the maps, panels and atlases as GeoTIFFs, so the rasters
#' handed out match the maps: the predictions masked by the expert ranges
#' (incl. the Wiebe et al. 2017 range for coluzzii) and (1 − bare), with
#' the area north of the Sahara set to zero for species without presence
#' records there (zero_north_of_sahara()). Written to `outputdir` as
#'
#' - vector_atlas_abundance.tif: relative abundance
#' - vector_atlas_distribution.tif: probability of occurrence
#' - vector_atlas_cv.tif: CV of the probability of occurrence
#'
#' one band per species, named for the species, on the 10 km prediction grid;
#' the same names as the country rasters (write_country_rasters()).
#'
#' @param abundance,distribution,cv SpatRaster, one layer per species, e.g.
#'   pred_lambda_map, pred_p_map, pred_cv_map
#' @param outputdir directory to write to
#' @param prefix put before every file name (the user's request, 2026-12-09)
#' @return the three file paths
#' @author geryan
#' @export
write_map_rasters <- function(
    abundance,
    distribution,
    cv,
    outputdir = "outputs/rasters/africa",
    prefix = "vector_atlas_"
){

  dir.create(
    outputdir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  layers <- list(
    abundance = abundance,
    distribution = distribution,
    cv = cv
  )

  if (!identical(names(abundance), names(distribution)) ||
      !identical(names(cv), names(distribution))) {
    stop(
      "write_map_rasters(): the three rasters must have the same species, in the same order",
      call. = FALSE
    )
  }

  files <- file.path(
    outputdir,
    paste0(
      prefix,
      names(layers),
      ".tif"
    )
  )

  for (i in seq_along(layers)) {
    terra::writeRaster(
      layers[[i]],
      filename = files[i],
      overwrite = TRUE
    )
  }

  files

}
