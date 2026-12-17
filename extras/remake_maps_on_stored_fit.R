# Rebuild the maps, panels and atlases on the stored fit, without a refit.
#
# Builds run_tag, plot_dir, everything under plot_dir, the north-of-Sahara
# map rasters (north_of_sahara and what it feeds) and the atlas countries
# (atlas_countries and what it feeds: boundaries, country rasters, country
# pages and atlases), with shortcut = TRUE: every
# other target is read from the store as it is, so a change upstream (e.g. a
# new raw_data_file) does not trigger a refit. Used on 2026-12-08 to draw the
# 2026-11-22 fit in Iris into distn_20261208 (29 targets, ~22 min).
#
# Bump run_tag in _targets.R first if the maps should go to a new folder;
# run_tag and plot_dir are in the names, so the new folder is used.
#
# atlas_country_boundaries downloads any GADM country file not yet in
# data/raster/geodata/gadm/; it fails if geodata.ucdavis.edu is down (as on
# 2026-12-08, when Egypt, Libya, Morocco, Tunisia and Western Sahara were
# added).
#
# Run from the project root:
#   Rscript extras/remake_maps_on_stored_fit.R

library(targets)

edges <- tar_network(targets_only = TRUE)$edges

downstream <- function(x){
  out <- character()
  frontier <- x
  while (length(frontier)) {
    nxt <- setdiff(
      edges$to[edges$from %in% frontier],
      out
    )
    out <- c(out, nxt)
    frontier <- nxt
  }
  out
}

map_names <- unique(
  c(
    "run_tag",
    "plot_dir",
    downstream("plot_dir"),
    "north_of_sahara",
    downstream("north_of_sahara"),
    "atlas_countries",
    downstream("atlas_countries")
  )
)

# validation_dir and resids_and_rhats are under run_tag too, but read the fit
# image: leave them out
map_names <- setdiff(
  map_names,
  c(
    "validation_dir",
    "resids_and_rhats"
  )
)

# the names are injected, because tar_outdated() and tar_make() evaluate
# `names` in their own callr process
to_build <- eval(
  bquote(
    tar_outdated(
      names = .(map_names),
      shortcut = TRUE
    )
  )
)

message(
  length(to_build),
  " targets to build: ",
  paste(sort(to_build), collapse = ", ")
)

eval(
  bquote(
    tar_make(
      names = .(map_names),
      shortcut = TRUE
    )
  )
)
