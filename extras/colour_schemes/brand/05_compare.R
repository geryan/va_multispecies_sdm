# The current colours against Iris, each on the linear scales used now and on
# the proposed stretched scales, so colour and scale can be compared one at a
# time. Run from the project root after 01:
#   Rscript extras/colour_schemes/brand/05_compare.R
# Writes to brand_out_dir/compare/:
# - grid_<species>_<map>.png: one species' map in a 2 x 2 grid, colours down,
#   scales across (CV: 2 x 1, linear only)
# - panel_<map>_<colours>_<scale>.png: the featured panel of all 18 species
# - compare_deck.pptx: the deck
# ~4 min.
#
# Scales:
# - linear, as now: probability 0-1, abundance 0 to the cap (>=5), CV 0 to >=1
# - stretched: probability square root, 0 to 1; abundance square root, 0 to
#   >=5 (the user's choice, 2026-12-03, over the log scale, which made the
#   low-density species look dense); CV stays linear
# Colours:
# - current: distplot()'s two-colour ramps (grey90 to navy, grey97 to dark
#   orchid and to firebrick), zero as their first colour, no outline, as now
# - Iris: paper to ink, zero as the paper, the thin ink land outline

source("extras/colour_schemes/brand/brand.R")

library(officer)

compare_dir <- file.path(brand_out_dir, "compare")
dir.create(
  compare_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

r <- list(
  prob = tar_read(pred_p),
  abundance = tar_read(pred_lambda),
  cv = tar_read(pred_cv)
)
land <- brand_land(r$prob)
cap <- brand_limits(r$abundance, "abundance")[2]

colour_sets <- c(
  current = "Current colours",
  iris = "Iris"
)
scale_sets <- c(
  linear = "Linear scale (as now)",
  stretched = "Stretched scale (proposed)"
)
scale_detail <- list(
  prob = c(linear = "linear, 0 to 1", stretched = "square root, 0 to 1"),
  abundance = c(
    linear = sprintf("linear, 0 to ≥%s", cap),
    stretched = sprintf("square root, 0 to ≥%s", cap)
  ),
  cv = c(linear = "linear, 0 to ≥1")
)

# the scales each map type is drawn on (CV only linear)
map_scales <- list(
  prob = c("linear", "stretched"),
  abundance = c("linear", "stretched"),
  cv = "linear"
)

scale_spec <- function(guide, scale){
  if (scale == "linear") {
    lim <- switch(guide, abundance = c(0, cap), c(0, 1))
    list(
      limits = lim,
      transform = "identity",
      breaks = switch(
        guide,
        prob = seq(0, 1, by = 0.25),
        abundance = pretty(lim),
        cv = seq(0, 1, by = 0.2)
      )
    )
  } else if (guide == "abundance") {
    list(
      limits = c(0, cap),
      transform = "sqrt",
      breaks = c(0, 0.1, 0.5, 1, 2, cap)
    )
  } else {
    lim <- brand_limits(r[[guide]], guide)
    list(
      limits = lim,
      transform = brand_transform[[guide]],
      breaks = brand_breaks(guide, lim)
    )
  }
}

compare_map <- function(
    sp,
    colours,
    guide,
    scale,
    title = bquote(italic(.(paste0("Anopheles ", sp)))),
    maxcell = 5e5
){
  s <- scale_spec(guide, scale)
  layer <- terra::subset(r[[guide]], sp)
  if (s$transform == "log10") {
    layer <- terra::clamp(
      layer,
      lower = s$limits[1],
      values = TRUE
    )
  }
  ramp <- if (colours == "current") {
    cs_schemes$current[[guide]]
  } else {
    brand_ramp("iris", guide)
  }
  labeller <- function(x){
    lab <- as.character(signif(x, 2))
    top <- guide != "prob" & !is.na(x) & x >= s$limits[2] * (1 - 1e-9)
    bottom <- s$transform == "log10" & !is.na(x) & x <= s$limits[1] * (1 + 1e-9)
    lab[top] <- paste0("≥", lab[top])
    lab[bottom] <- paste0("≤", lab[bottom])
    lab
  }
  p <- ggplot() +
    geom_spatraster(
      data = layer,
      maxcell = maxcell
    )
  if (colours == "iris") {
    p <- p +
      geom_spatvector(
        data = land,
        fill = NA,
        colour = utils::tail(ramp, 1),
        linewidth = 0.12
      )
  }
  p +
    scale_fill_gradientn(
      colours = ramp,
      limits = s$limits,
      transform = s$transform,
      breaks = s$breaks,
      labels = labeller,
      oob = scales::squish,
      na.value = "transparent",
      name = cs_legend_titles[[guide]]
    ) +
    theme_void() +
    labs(title = title) +
    cs_theme()
}

# ---- grids: one species, colours down, scales across ------------------------

for (sp in c("funestus", "coustani")) {
  for (g in brand_guides) {
    sc <- map_scales[[g]]
    cells <- list()
    for (cl in names(colour_sets)) {
      for (s in sc) {
        cells[[paste(cl, s)]] <- compare_map(
          sp,
          cl,
          g,
          s,
          title = sprintf("%s  ·  %s", colour_sets[[cl]], scale_detail[[g]][[s]])
        ) +
          theme(
            plot.title = element_text(size = 13),
            legend.key.height = unit(1.2, "cm"),
            legend.title = element_text(size = 10),
            legend.text = element_text(size = 9)
          )
      }
    }
    p <- wrap_plots(
      cells,
      ncol = length(sc),
      byrow = TRUE
    ) +
      plot_annotation(
        title = bquote(italic(.(paste0("Anopheles ", sp))) ~ "|" ~ .(brand_map_names[[g]])),
        theme = theme(plot.title = element_text(size = 17))
      )
    ggsave(
      file.path(compare_dir, sprintf("grid_%s_%s.png", sp, g)),
      p,
      width = 6.5 * length(sc) + 0.5,
      height = 11,
      dpi = 170,
      bg = "white"
    )
  }
  message(sp, " grids done")
}

# ---- featured panels --------------------------------------------------------

for (g in brand_guides) {
  for (cl in names(colour_sets)) {
    for (s in map_scales[[g]]) {
      plots <- sapply(
        names(r[[g]]),
        function(sp){
          compare_map(sp, cl, g, s)
        },
        simplify = FALSE
      )
      cs_panel_featured(
        plots,
        file.path(compare_dir, sprintf("panel_%s_%s_%s.png", g, cl, s))
      )
      message(g, " ", cl, " ", s, " panel done")
    }
  }
}

# ---- deck -------------------------------------------------------------------

src <- readLines("extras/colour_schemes/04_deck.R")
helpers <- src[
  grep("^slide_w <- 13.333", src):(grep("^scale_label <- c\\(", src) - 1)
]
eval(parse(text = helpers))

path <- function(...) file.path(compare_dir, ...)

template <- widescreen_template(file.path(tempdir(), "wide.pptx"))
deck <- read_pptx(template)

deck <- add_slide(deck, layout = "Blank", master = "Office Theme")
deck <- text_box(
  deck,
  "Current colours and Iris, on linear and stretched scales",
  top = 1.6,
  size = 32,
  colour = "#222222",
  height = 0.9,
  bold = TRUE
)
deck <- text_box(
  deck,
  c(
    "Colour and scale vary one at a time. In each grid the colours run down (current, Iris) and the scales across (linear as now, stretched as proposed).",
    sprintf(
      "Linear, as now: probability 0 to 1; abundance 0 to %s and above; CV 0 to 1 and above. Stretched, proposed: square-root scales, probability 0 to 1 and abundance 0 to %s and above. CV stays linear, so it is compared on colour only.",
      cap,
      cap
    ),
    "Current colours: grey to navy, dark orchid and firebrick, as distplot() draws them now. Iris: Violet for probability, Periwinkle for abundance, Mulberry for CV, with zero as the paper colour and a thin outline of the land.",
    "For each map: An. funestus and An. coustani in a 2 x 2 grid, then all 18 species in each combination. Maps of the 2026-11-22 fit; deck made 3 December 2026."
  ),
  top = 2.7,
  size = 18,
  colour = "#444444",
  height = 4
)

for (g in brand_guides) {
  for (sp in c("funestus", "coustani")) {
    deck <- image_slide(
      deck,
      path(sprintf("grid_%s_%s.png", sp, g)),
      sprintf("%s  |  An. %s", brand_map_names[[g]], sp),
      half = FALSE
    )
  }
  for (cl in names(colour_sets)) {
    for (s in map_scales[[g]]) {
      deck <- image_slide(
        deck,
        path(sprintf("panel_%s_%s_%s.png", g, cl, s)),
        sprintf(
          "%s  |  %s  |  %s",
          brand_map_names[[g]],
          colour_sets[[cl]],
          scale_detail[[g]][[s]]
        )
      )
    }
  }
}

out <- path("compare_deck.pptx")
print(deck, target = out)
message(out, ": ", length(deck), " slides, ", round(file.size(out) / 1e6, 1), " MB")
