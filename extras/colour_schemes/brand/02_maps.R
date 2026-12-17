# Maps in the branded families. Run from the project root:
#   Rscript extras/colour_schemes/brand/02_maps.R
# Reads pred_p, pred_lambda and pred_cv from the store and writes to
# brand_out_dir:
# - triptychs/triptych_<species>_<family>.png: one species' three maps side by
#   side in each family, and as now ("current": linear scales, grey zero)
# - same_data.png: one probability layer drawn in all three siblings of each
#   family, so only the colour differs
# - panels/panel_<map>_<family>.png: the featured panel of each map type in
#   the recommended family
# ~4 min.

source("extras/colour_schemes/brand/brand.R")

r <- list(
  prob = tar_read(pred_p),
  abundance = tar_read(pred_lambda),
  cv = tar_read(pred_cv)
)
land <- brand_land(r$prob)
limits <- lapply(
  setNames(brand_guides, brand_guides),
  function(g){
    brand_limits(r[[g]], g)
  }
)

species <- c(
  "funestus",
  "coustani"
)

# ---- triptychs --------------------------------------------------------------

for (sp in species) {
  for (f in names(brand_families)) {
    brand_triptych(
      r,
      sp,
      f,
      limits,
      land,
      file.path(brand_out_dir, "triptychs", sprintf("triptych_%s_%s.png", sp, f))
    )
  }
  # as now: distplot()'s colours on linear scales
  plots <- lapply(
    brand_guides,
    function(g){
      cs_map(
        r[[g]],
        sp,
        "current",
        g,
        stretch = FALSE,
        limits = cs_limits(r[[g]], g, stretch = FALSE)
      ) +
        labs(title = brand_map_names[[g]]) +
        theme(
          plot.title = element_text(size = 13),
          legend.key.height = unit(1.1, "cm"),
          legend.title = element_text(size = 9),
          legend.text = element_text(size = 8)
        )
    }
  )
  ggsave(
    file.path(brand_out_dir, "triptychs", sprintf("triptych_%s_current.png", sp)),
    wrap_plots(plots, nrow = 1) +
      plot_annotation(
        title = bquote(italic(.(paste0("Anopheles ", sp))) ~ "|" ~ "Now (linear scales)"),
        theme = theme(plot.title = element_text(size = 16))
      ),
    width = 15,
    height = 5.6,
    dpi = 200,
    bg = "white"
  )
  message(sp, " triptychs done")
}

# ---- one layer in all three siblings ----------------------------------------

same <- list()
for (f in names(brand_families)) {
  for (g in brand_guides) {
    same[[paste(f, g)]] <- brand_map(
      r$prob,
      "funestus",
      f,
      "prob",
      limits$prob,
      land,
      title = paste(brand_families[[f]]$names[[g]], "ramp"),
      legend = FALSE,
      maxcell = 2e5
    ) +
      scale_fill_gradientn(
        colours = brand_ramp(f, g),
        limits = limits$prob,
        transform = "sqrt",
        oob = scales::squish,
        na.value = "transparent",
        guide = "none"
      ) +
      theme(plot.title = element_text(size = 12))
  }
}
ggsave(
  file.path(brand_out_dir, "same_data.png"),
  wrap_plots(same, ncol = 3) +
    plot_annotation(
      title = "The same map (An. funestus, probability of occurrence) in each family's three ramps",
      theme = theme(plot.title = element_text(size = 15))
    ),
  width = 12,
  height = 12.5,
  dpi = 170,
  bg = "white"
)
message("same-data sheet done")

# ---- featured panels --------------------------------------------------------

for (g in brand_guides) {
  plots <- sapply(
    names(r[[g]]),
    function(sp){
      brand_map(
        r[[g]],
        sp,
        brand_recommended,
        g,
        limits[[g]],
        land
      )
    },
    simplify = FALSE
  )
  cs_panel_featured(
    plots,
    file.path(brand_out_dir, "panels", sprintf("panel_%s_%s.png", g, brand_recommended))
  )
  message(g, " panel done")
}
