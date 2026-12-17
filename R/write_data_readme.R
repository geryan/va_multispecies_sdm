#' Write the README for the released maps and rasters
#'
#' A short guide to the folders of the data release (the Figshare layout the
#' user arranges by hand, 2026-12-09: pdfs/ and rasters/), for navigation
#' only; the methods are in the paper. The species band order is read from
#' the rasters.
#'
#' @param map_files the continental rasters, from write_map_rasters()
#' @param file where to write the README
#' @return the README's path
#' @author geryan
#' @export
write_data_readme <- function(
    map_files,
    file = "outputs/README.txt"
){

  species <- names(terra::rast(map_files[1]))

  species_lines <- strwrap(
    paste(
      species,
      collapse = ", "
    ),
    width = 76,
    indent = 2,
    exdent = 2
  )

  lines <- c(
    "Vector Atlas: predicted distribution and abundance of Anopheles species",
    "in Africa",
    "",
    "pdfs/",
    "  vector_atlas_species_atlas.pdf        maps of each species across Africa",
    "  vector_atlas_all_country_atlas.pdf    the Africa maps, then every country",
    "  individual_country_atlases/           one atlas per country:",
    "                                        vector_atlas_<ISO3>_<Country>.pdf",
    "",
    "rasters/",
    "  vector_atlas_abundance.tif            relative abundance, Africa",
    "  vector_atlas_distribution.tif         probability of occurrence, Africa",
    "  vector_atlas_cv.tif                   uncertainty: coefficient of",
    "                                        variation of the probability of",
    "                                        occurrence, Africa",
    "  countries/<ISO3>/                     the same three rasters cut to one",
    "                                        country, plus",
    "                                        vector_atlas_traveltime.tif (travel",
    "                                        time from research facilities,",
    "                                        in minutes)",
    "",
    "The rasters are GeoTIFFs with one band per species, named for the species,",
    "in this order:",
    species_lines,
    "",
    "Country folders and the country atlases are named by ISO 3166-1 alpha-3",
    "code (e.g. KEN = Kenya); each country atlas's file name also gives the",
    "country's name."
  )

  dir.create(
    dirname(file),
    recursive = TRUE,
    showWarnings = FALSE
  )

  writeLines(
    lines,
    con = file
  )

  file

}
