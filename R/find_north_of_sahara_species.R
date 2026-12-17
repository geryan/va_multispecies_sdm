#' Species with presence records north of the Sahara
#'
#' The species the maps still draw north of the Sahara; for every other species
#' zero_north_of_sahara() sets that area to zero. Found from the model's data
#' at each run rather than listed: on the 2026-11-22 fit, pharoensis (180
#' records, Egypt) and ziemanni (22, Morocco).
#'
#' A presence is a presence-absence or count record with presence == 1, or any
#' presence-only record; background points are left out.
#'
#' @param model_data_spatial the model's data, e.g. model_data_spatial_cx
#' @param north SpatRaster from make_north_of_sahara()
#' @return tibble of species and n, the number of presence records north of
#'   the Sahara
#' @author geryan
#' @export
find_north_of_sahara_species <- function(
    model_data_spatial,
    north
){

  presences <- model_data_spatial |>
    dplyr::filter(
      data_type != "bg",
      presence == 1 | data_type == "po"
    )

  in_north <- terra::extract(
    north,
    as.matrix(
      presences[, c("longitude", "latitude")]
    )
  )[, 1]

  presences |>
    dplyr::filter(
      !is.na(in_north)
    ) |>
    dplyr::count(species)

}
