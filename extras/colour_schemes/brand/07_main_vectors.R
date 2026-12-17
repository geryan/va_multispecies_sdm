# The four main vectors' probability of occurrence, laid out as the pipeline's
# plot_pred_panel_main_vectors (make_distribution_panels_featured(): 2 x 2,
# colour bar on the right), in:
# - Iris (Violet), square-root scale
# - Iris (Violet), linear scale
# - the current colours (grey90 to navy), square-root scale
# Run from the project root:
#   Rscript extras/colour_schemes/brand/07_main_vectors.R
# Writes brand_out_dir/main_vectors/panel_distribution_main_vectors_<version>.png

source("extras/colour_schemes/brand/brand.R")
source("R/make_distribution_panels_featured.R")

out_dir <- file.path(brand_out_dir, "main_vectors")

main <- c(
  "arabiensis",
  "coluzzii",
  "funestus",
  "gambiae"
)

p <- tar_read(pred_p)[[main]]
land <- brand_land(p)

iris_linear <- function(sp){
  brand_map(
    p,
    sp,
    "iris",
    "prob",
    limits = c(0, 1),
    land = land
  ) +
    scale_fill_gradientn(
      colours = brand_ramp("iris", "prob"),
      limits = c(0, 1),
      breaks = seq(0, 1, by = 0.25),
      oob = scales::squish,
      na.value = "transparent",
      name = cs_legend_titles[["prob"]]
    )
}

versions <- list(
  iris_sqrt = function(sp){
    brand_map(
      p,
      sp,
      "iris",
      "prob",
      limits = c(0, 1),
      land = land
    )
  },
  iris_linear = iris_linear,
  current_sqrt = function(sp){
    cs_map(
      p,
      sp,
      "current",
      "prob",
      stretch = TRUE,
      limits = c(0, 1)
    )
  }
)

# legend breaks for the square-root scale: without 0.01 and 0.05, which crowd
# 0 and 0.1 on a legend this size
set_breaks <- function(p, breaks){
  # the scale is a ggproto object, so this changes it in place
  sc <- p$scales$get_scales("fill")
  sc$breaks <- breaks
  p
}

for (v in names(versions)) {
  plots <- sapply(
    main,
    versions[[v]],
    simplify = FALSE
  )
  if (grepl("sqrt", v)) {
    plots <- lapply(
      plots,
      set_breaks,
      breaks = c(0, 0.1, 0.25, 0.5, 1)
    )
  }
  f <- make_distribution_panels_featured(
    pred_dist = p,
    plot_dir = out_dir,
    guide = "prob",
    featured_per_row = 2,
    suffix = paste0("main_vectors_", v),
    plots = plots
  )
  message(f)
}
