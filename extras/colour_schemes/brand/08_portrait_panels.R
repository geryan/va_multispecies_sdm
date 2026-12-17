# The portrait featured panels of all 18 species (as the pipeline's
# plot_pred_panels_featured_portrait: the four main vectors 2 x 2 in the top
# half, the other 14 in rows of four below, the colour bar in the last row) in
# Iris, on the chosen scales:
# - probability: Iris Violet, square root, 0 to 1
# - relative abundance: Iris Periwinkle, square root, 0 to >=5 (the linear
#   scale's cap)
# - CV: Iris Mulberry, linear, 0 to >=1 (the chosen spec keeps CV linear)
#
# North of the Sahara is drawn only for the species with presence records
# there. "North of the Sahara" is the three One Earth bioregions north of it:
# South Mediterranean Mixed Woodlands & Forests (the Maghreb), Northern Sahara
# Deserts, Savannas & Marshes (incl. the Nile valley and delta) and Red Seas,
# Arabian Deserts & Salt Marshes (Egypt's Red Sea coast): 10 km cells over
# half in them. The species kept are found from the model's presence records
# (on the 2026-11-22 fit: pharoensis and ziemanni). For the others those cells
# are set to zero, so they take the paper colour.
#
# Not part of the pipeline. Run from the project root after a fit:
#   Rscript extras/colour_schemes/brand/08_portrait_panels.R
# Writes brand_out_dir/portrait_panels/panel_<map>_featured_portrait_iris.png
# ~1 min.

source("extras/colour_schemes/brand/brand.R")
source("R/make_distribution_panels_featured.R")

out_dir <- file.path(
  brand_out_dir,
  "portrait_panels"
)

r <- list(
  prob = tar_read(pred_p),
  abundance = tar_read(pred_lambda),
  cv = tar_read(pred_cv)
)

land <- brand_land(r$prob)

cap <- abundance_limits(
  r$abundance,
  log_scale = FALSE
)[2]

# ---- north of the Sahara ----------------------------------------------------

north_bioregions <- c(
  "South Mediterranean Mixed Woodlands & Forests",
  "Northern Sahara Deserts, Savannas, & Marshes",
  "Red Seas, Arabian Deserts & Salt Marshes"
)

north_fraction <- terra::resample(
  sum(tar_read(bioregion_layers)[[north_bioregions]]),
  r$prob,
  method = "average"
)

# 1 north of the Sahara, NA elsewhere, for terra::mask(inverse = TRUE)
north <- terra::classify(
  north_fraction > 0.5,
  cbind(0, NA)
)

presences <- tar_read(model_data_spatial_cx) |>
  dplyr::filter(
    data_type != "bg",
    presence == 1 | data_type == "po"
  )

in_north <- terra::extract(
  north,
  as.matrix(presences[, c("longitude", "latitude")])
)[, 1]

north_species <- presences |>
  dplyr::filter(!is.na(in_north)) |>
  dplyr::count(species)

message(
  "species with presences north of the Sahara: ",
  paste(
    sprintf("%s (%d)", north_species$species, north_species$n),
    collapse = ", "
  )
)

# ---- scales -----------------------------------------------------------------

scale_spec <- list(
  prob = list(
    limits = c(0, 1),
    transform = "sqrt",
    # 0.01 but not 0.05: with both, 0.01, 0.05 and 0.1 crowd each other at
    # panel size, even on the taller bar
    breaks = c(0, 0.01, 0.1, 0.25, 0.5, 1)
  ),
  abundance = list(
    limits = c(0, cap),
    transform = "sqrt",
    breaks = c(0, 0.1, 0.5, 1, 2, cap)
  ),
  cv = list(
    limits = c(0, 1),
    transform = "identity",
    breaks = seq(0, 1, by = 0.2)
  )
)

# "≥" on the top break of abundance and CV, whose tops are caps.
# (brand_labels() would also put "≤" on abundance's 0: it assumes the log
# scale's floor)
top_labels <- function(
    guide,
    limits
){
  function(x){
    lab <- as.character(signif(x, 2))
    top <- guide != "prob" & !is.na(x) & x >= limits[2] * (1 - 1e-9)
    lab[top] <- paste0("≥", lab[top])
    lab
  }
}

# ---- maps -------------------------------------------------------------------

iris_map <- function(
    sp,
    guide
){
  s <- scale_spec[[guide]]
  layer <- terra::subset(
    r[[guide]],
    sp
  )
  if (!sp %in% north_species$species) {
    layer <- terra::ifel(
      !is.na(north) & !is.na(layer),
      0,
      layer
    )
  }
  ramp <- brand_ramp(
    "iris",
    guide
  )
  ggplot() +
    geom_spatraster(
      data = layer,
      maxcell = Inf
    ) +
    geom_spatvector(
      data = land,
      fill = NA,
      colour = utils::tail(ramp, 1),
      linewidth = 0.12
    ) +
    scale_fill_gradientn(
      colours = ramp,
      limits = s$limits,
      transform = s$transform,
      breaks = s$breaks,
      labels = top_labels(
        guide,
        s$limits
      ),
      oob = scales::squish,
      na.value = "transparent",
      name = cs_legend_titles[[guide]]
    ) +
    theme_void() +
    labs(
      title = bquote(italic(.(paste0("Anopheles ", sp))))
    ) +
    cs_theme() +
    # a taller bar than the default (~3 cm), so 0.01 clears 0 on the
    # square-root probability scale. A colour bar is 5 keys long, so this
    # makes it ~3.75 cm, which fits the 2-inch cell of the last row under the
    # legend title
    theme(
      legend.key.height = unit(
        0.75,
        "cm"
      )
    )
}

prefix <- c(
  prob = "distribution",
  abundance = "lambda",
  cv = "cv"
)

for (g in brand_guides) {
  plots <- sapply(
    names(r[[g]]),
    iris_map,
    guide = g,
    simplify = FALSE
  )
  f <- make_distribution_panels_featured(
    pred_dist = r[[g]],
    plot_dir = out_dir,
    guide = g,
    prefix = prefix[[g]],
    featured_per_row = 2,
    suffix = "featured_portrait_iris",
    plots = plots
  )
  message(f)
}
