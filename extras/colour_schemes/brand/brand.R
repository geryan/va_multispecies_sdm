# Branded colour families for the probability, abundance and CV maps
# (2026-12-03). Sourced by the other scripts in this folder; reuses the colour
# helpers of ../schemes.R.
#
# A family is one "spine": a route of OKLCH control points from a shared light
# "paper" to a shared near-black "ink". Its three siblings (probability,
# abundance, CV) each turn the spine's hue by a fixed offset, held across the
# body of the bar and eased to 0 at the paper and the ink. So the three maps
# share their lightest and darkest colours and their lightness at every point
# of the bar (one series), and differ in their middle tones (told apart side
# by side). Labels, not colour, say which map is which.
#
# Map rules:
# - zero cells take the paper colour, the lowest colour of the ramp: no
#   separate grey for masked or zero land
# - a thin outline of the land in the ink, because a projector washes the
#   paper out to nearly the white of the slide
# - probability on a square-root scale; abundance on a log scale from 0.001 to
#   a cap (the linear scale's cap, the largest species 99th percentile rounded
#   up: 5); CV linear, 0 to >=1

source("extras/colour_schemes/schemes.R")

library(patchwork)

brand_out_dir <- "outputs/figures/colour_schemes/20261203_brand"

brand_guides <- c(
  "prob",
  "abundance",
  "cv"
)

brand_map_names <- c(
  prob = "Probability of occurrence",
  abundance = "Relative abundance",
  cv = "Uncertainty (CV of probability)"
)

brand_lightness <- c(0.92, 0.86, 0.76, 0.65, 0.54, 0.43, 0.31, 0.19)

# the families: spine chroma and hue at brand_lightness, the siblings' hue
# offsets (degrees), and names for the family, its paper and ink, and each
# sibling
brand_families <- list(
  iris = list(
    label = "Iris",
    about = "blush to violet, periwinkle and mulberry, to midnight",
    c = c(0.045, 0.0715, 0.1105, 0.1495, 0.135, 0.135, 0.11, 0.06),
    h = c(80, 20, -20, -40, -52, -62, -70, -75),
    # periwinkle for abundance and mulberry for CV: the user's choice,
    # 2026-12-03 (the first version had them the other way round)
    dh = c(prob = 0, abundance = -36.4, cv = 33.6),
    names = c(
      paper = "Papyrus",
      ink = "Midnight",
      prob = "Iris Violet",
      abundance = "Iris Periwinkle",
      cv = "Iris Mulberry"
    )
  ),
  dusk = list(
    label = "Dusk",
    about = "apricot to coral, amber and rose, to aubergine",
    c = c(0.045, 0.117, 0.1625, 0.1885, 0.15, 0.135, 0.10, 0.055),
    h = c(80, 62, 45, 28, 10, -8, -25, -35),
    dh = c(prob = 0, abundance = 25.2, cv = -30.8),
    names = c(
      paper = "Papyrus",
      ink = "Aubergine",
      prob = "Dusk Coral",
      abundance = "Dusk Amber",
      cv = "Dusk Rose"
    )
  ),
  lagoon = list(
    label = "Lagoon",
    about = "sage to teal, jade and cerulean, to deep navy",
    c = c(0.045, 0.0845, 0.1105, 0.1235, 0.095, 0.09, 0.08, 0.05),
    h = c(95, 135, 170, 192, 210, 228, 248, 262),
    dh = c(prob = 0, abundance = -36.4, cv = 36.4),
    names = c(
      paper = "Linen",
      ink = "Deep Navy",
      prob = "Lagoon Teal",
      abundance = "Lagoon Jade",
      cv = "Lagoon Cerulean"
    )
  )
)

brand_recommended <- "iris"

# how much of a sibling's hue offset applies at each lightness: 0 at the paper,
# full by 8% of the way along the bar, held, and back to 0 over the last 30%
brand_offset_weight <- function(l){
  t <- (max(l) - l) / (max(l) - min(l))
  up <- pmin(1, t / 0.08)
  down <- pmin(1, (1 - t) / 0.30)
  sin(pi / 2 * pmin(up, down))^2
}

# a sibling as n colours, paper to ink
brand_ramp <- function(
    family,
    guide,
    n = 25
){
  f <- brand_families[[family]]
  spec <- data.frame(
    l = brand_lightness,
    c = f$c,
    h = f$h + f$dh[[guide]] * brand_offset_weight(brand_lightness)
  )
  cs_custom_colours(
    spec,
    n = n
  )
}

brand_limits <- function(
    r,
    guide
){
  switch(
    guide,
    prob = c(0, 1),
    cv = c(0, 1),
    # the linear scale's cap, put on a log scale with a floor of 0.001
    abundance = c(
      1e-3,
      abundance_limits(
        r,
        log_scale = FALSE
      )[2]
    )
  )
}

brand_transform <- c(
  prob = "sqrt",
  abundance = "log10",
  cv = "identity"
)

brand_breaks <- function(
    guide,
    limits
){
  b <- switch(
    guide,
    prob = c(0, 0.01, 0.05, 0.1, 0.25, 0.5, 1),
    abundance = c(
      10^seq(
        log10(limits[1]),
        floor(log10(limits[2]))
      ),
      limits[2]
    ),
    cv = seq(0, 1, by = 0.2)
  )
  unique(b[b >= limits[1] & b <= limits[2]])
}

brand_labels <- function(
    guide,
    limits
){
  function(x){
    lab <- as.character(signif(x, 2))
    top <- guide != "prob" & !is.na(x) & x >= limits[2] * (1 - 1e-9)
    bottom <- guide == "abundance" & !is.na(x) & x <= limits[1] * (1 + 1e-9)
    lab[top] <- paste0("≥", lab[top])
    lab[bottom] <- paste0("≤", lab[bottom])
    lab
  }
}

# the land outline, from the cells a prediction covers
brand_land <- function(r){
  land <- terra::as.polygons(
    !is.na(r[[1]]),
    dissolve = TRUE
  )
  land[land[[1]][, 1] == 1]
}

# one species' map: zero and anything below the log floor take the paper
# colour, values above the cap the ink
brand_map <- function(
    r,
    sp,
    family,
    guide,
    limits,
    land,
    title = bquote(italic(.(paste0("Anopheles ", sp)))),
    legend = TRUE,
    maxcell = 5e5
){
  layer <- terra::subset(
    r,
    sp
  )
  if (guide == "abundance") {
    layer <- terra::clamp(
      layer,
      lower = limits[1],
      values = TRUE
    )
  }
  ramp <- brand_ramp(
    family,
    guide
  )
  ggplot() +
    geom_spatraster(
      data = layer,
      maxcell = maxcell
    ) +
    geom_spatvector(
      data = land,
      fill = NA,
      colour = utils::tail(ramp, 1),
      linewidth = 0.12
    ) +
    scale_fill_gradientn(
      colours = ramp,
      limits = limits,
      transform = brand_transform[[guide]],
      breaks = brand_breaks(
        guide,
        limits
      ),
      labels = brand_labels(
        guide,
        limits
      ),
      oob = scales::squish,
      na.value = "transparent",
      name = cs_legend_titles[[guide]],
      guide = if (legend) "colourbar" else "none"
    ) +
    theme_void() +
    labs(title = title) +
    cs_theme()
}

# the three maps of one species side by side, in one family. Writes `file`
brand_triptych <- function(
    r,
    sp,
    family,
    limits,
    land,
    file
){
  plots <- lapply(
    brand_guides,
    function(g){
      brand_map(
        r[[g]],
        sp,
        family,
        g,
        limits[[g]],
        land,
        title = brand_map_names[[g]]
      ) +
        theme(
          plot.title = element_text(size = 13),
          legend.key.height = unit(1.1, "cm"),
          legend.title = element_text(size = 9),
          legend.text = element_text(size = 8)
        )
    }
  )
  p <- wrap_plots(
    plots,
    nrow = 1
  ) +
    plot_annotation(
      title = bquote(italic(.(paste0("Anopheles ", sp))) ~ "|" ~ .(brand_families[[family]]$label)),
      theme = theme(
        plot.title = element_text(size = 16)
      )
    )
  dir.create(
    dirname(file),
    recursive = TRUE,
    showWarnings = FALSE
  )
  ggsave(
    file,
    p,
    width = 15,
    height = 5.6,
    dpi = 200,
    bg = "white"
  )
  file
}
