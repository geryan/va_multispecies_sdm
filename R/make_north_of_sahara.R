#' The area north of the Sahara, on the prediction grid
#'
#' The 10 km cells over half in the three One Earth bioregions north of the
#' Sahara:
#'
#' - South Mediterranean Mixed Woodlands & Forests (the Maghreb)
#' - Northern Sahara Deserts, Savannas, & Marshes (incl. the Nile valley and
#'   delta)
#' - Red Seas, Arabian Deserts & Salt Marshes (Egypt's Red Sea coast)
#'
#' The maps set this area to zero for every species without presence records
#' in it (find_north_of_sahara_species(), zero_north_of_sahara()). The southern
#' Sahara is not included: arabiensis has presences there. As first drawn for
#' the Iris portrait panels (extras/colour_schemes/brand/08_portrait_panels.R,
#' 2026-12-04).
#'
#' @param bioregion_layers SpatRaster of bioregion fractions, one layer per
#'   bioregion, named by bioregion
#' @param template SpatRaster on the prediction grid, e.g. pred_p
#' @param bioregions names of the bioregions that make up the area
#' @return one-layer SpatRaster on the grid of `template`: 1 north of the
#'   Sahara, NA elsewhere
#' @author geryan
#' @export
make_north_of_sahara <- function(
    bioregion_layers,
    template,
    bioregions = c(
      "South Mediterranean Mixed Woodlands & Forests",
      "Northern Sahara Deserts, Savannas, & Marshes",
      "Red Seas, Arabian Deserts & Salt Marshes"
    )
){

  missing <- setdiff(
    bioregions,
    names(bioregion_layers)
  )

  if (length(missing)) {
    stop(
      sprintf(
        "make_north_of_sahara(): not in bioregion_layers: %s",
        paste(missing, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  fraction <- terra::resample(
    sum(bioregion_layers[[bioregions]]),
    template[[1]],
    method = "average"
  )

  north <- terra::classify(
    fraction > 0.5,
    cbind(0, NA)
  )

  names(north) <- "north_of_sahara"

  north

}
