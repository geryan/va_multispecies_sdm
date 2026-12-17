# Distribution map of An. coluzzii without the expert range mask.
#
#   Rscript extras/plot_coluzzii_no_expert.R
#
# Run from the project root. Reads the store read-only and is not part of the
# pipeline. Writes to outputs/figures/distribution_plots/coluzzii_no_expert/:
#   no_expert_coluzzii.png          the map, as distribution_coluzzii.png
#   no_expert_borders_coluzzii.png  with country borders, as
#                                   distribution_borders_coluzzii.png
#
# pred_p is the model's probability x expert offset x (1 - bare)
# (mask_landcover_and_expert_offset()). This drops only the expert factor (the
# Wiebe et al. 2017 range, tapering to 0 at 1000 km). Bare ground is a land
# cover mask applied to every species, not an expert range, so it stays unless
# mask_bare is FALSE.
#
# The maps come from whatever fit is in the store: rerun after a refit.

library(targets)
library(terra)
library(ggplot2)
library(tidyterra)

tar_source()

mask_bare <- TRUE

out_dir <- "outputs/figures/distribution_plots/coluzzii_no_expert"

sp <- "coluzzii"

p_raw <- tar_read(pred_dist_not_masked)[[sp]]

p_no_expert <- if (mask_bare) {
  p_raw * (1 - tar_read(landcover_bare_10))
} else {
  p_raw
}

names(p_no_expert) <- sp

# putting the expert factor back should give the pipeline's pred_p exactly
if (mask_bare) {

  max_diff <- terra::global(
    abs(
      p_no_expert * tar_read(expert_offset_maps_10)[[sp]] -
        tar_read(pred_p)[[sp]]
    ),
    fun = "max",
    na.rm = TRUE
  )[[1]]

  stopifnot(max_diff < 1e-6)

  message(
    sprintf(
      "no-expert x expert vs pred_p: max abs difference %.2g",
      max_diff
    )
  )

}

prefix <- if (mask_bare) "no_expert" else "no_expert_no_bare"

saveplotlist(
  plots = setNames(
    list(
      distplot(
        p_no_expert,
        sp,
        colscheme = "va",
        guide = "prob"
      )
    ),
    sp
  ),
  dir = out_dir,
  prefix = prefix
)

make_distribution_plot_borders(
  pred_dist = p_no_expert,
  species = sp,
  boundaries = tar_read(atlas_country_boundaries),
  plot_dir = out_dir,
  prefix = paste0(
    prefix,
    "_borders"
  )
)

message(
  "written to ",
  out_dir
)
