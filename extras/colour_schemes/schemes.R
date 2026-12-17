# Colour families for the probability, abundance and CV maps: the current
# scheme and five alternatives, with the functions that draw a map and a
# featured panel in any of them, and the colour checks. Each family is three
# ramps that start from the same or a nearly matching light colour and fall
# in lightness together, by complementary hue routes; the map type is told by
# its label, not its colour. Sourced by the numbered scripts in this folder,
# from the project root. Nothing here touches the pipeline: maps come from
# tar_read(), files go to cs_out_dir.

stopifnot(file.exists("_targets.R"))

suppressPackageStartupMessages({
  library(targets)
  library(terra)
  library(tidyterra)
  library(ggplot2)
  library(dplyr)
  library(patchwork)
})

source("R/abundance_limits.R")
source("R/add_pa_points.R")
source("R/add_pa_points_list.R")

cs_out_dir <- "outputs/figures/colour_schemes/20261202_families"

cs_featured <- c(
  "arabiensis",
  "coluzzii",
  "funestus",
  "gambiae"
)

# masked cells and zero, in every map type of the new families: grey80, not
# the grey90 the probability maps use now. A projector washes grey90 out to
# nearly the white of the slide and the sea (metrics_mask.csv), and grey80
# sits as far from the families' light ends. The current scheme keeps its own
# greys
cs_zero <- "#CCCCCC"

# the value at which the zero grey has blended into the first tint: below it
# a cell reads as grey, "effectively none", on any scale, and masked edges fade
# out rather than end in a line. On the log scale abundance starts at its
# floor, 0.001, so its blend runs from the floor to 0.002
cs_blend <- c(
  prob = 0.001,
  abundance = 0.002,
  cv = 0.01
)

# ---- the families -----------------------------------------------------------

# a ramp as control points in OKLCH (lightness l 0-1, chroma c, hue h in
# degrees), keyed by lightness, light to dark. Hues may run below 0 or above
# 360 to fix which way round the colour wheel a route goes
cs_route <- function(
    anchor,
    l,
    c,
    h
){
  rbind(
    cs_anchors[[anchor]],
    data.frame(
      l = l,
      c = c,
      h = h
    )
  )
}

# the shared light end of the custom families: each of their ramps starts
# here, at L 0.90 (the light end of the bar), so low values look the same in
# all three map types. Only yellows, limes and cyans keep strong chroma this
# light, and cyan fades for deuteranopes, so it is a gold
cs_anchors <- list(
  gold = data.frame(
    l = c(0.97, 0.935, 0.90),
    c = c(0.08, 0.14, 0.17),
    h = c(100, 100, 99)
  )
)

# each family: a label, a line on what it is, and the three ramps, either as
# viridisLite palette names or as OKLCH routes. Every ramp runs from L 0.90 to
# L 0.20, or to the palette's own darkest colour where that is lighter
# (viridis and plasma stop near 0.28, cividis at 0.25). The current scheme is
# the two colours distplot() runs between
cs_schemes <- list(
  current = list(
    label = "Current",
    about = "grey to navy, dark orchid and firebrick",
    prob = c("grey90", "navy"),
    abundance = c("grey97", "darkorchid4"),
    cv = c("grey97", "firebrick")
  ),
  viridis = list(
    label = "1. Viridis set",
    about = "viridis, plasma and cividis: published, built for even steps and colour-blind viewers",
    prob = "viridis",
    abundance = "plasma",
    cv = "cividis"
  ),
  inferno = list(
    label = "2. Inferno set",
    about = "viridis, inferno and cividis: as 1, with inferno, which runs on to near-black, for abundance",
    prob = "viridis",
    abundance = "inferno",
    cv = "cividis"
  ),
  mako_rocket = list(
    label = "3. Mako and rocket",
    about = "mako and rocket, a matched cool and warm pair from pale to near-black; the CV shares mako",
    prob = "mako",
    abundance = "rocket",
    cv = "mako"
  ),
  gold_ink = list(
    label = "4. Gold and ink",
    about = "gold to the same near-black indigo by a cool, a warm and a neutral route, more colourful than viridis",
    # chroma close to the most sRGB holds along each route (cs_max_chroma()),
    # but eased where the gamut narrows (teal) and widens again (blue): a
    # sudden vivid band reads on a map as a boundary that isn't there
    prob = cs_route(
      "gold",
      l = c(0.80, 0.66, 0.52, 0.40, 0.28, 0.20),
      c = c(0.19, 0.13, 0.11, 0.14, 0.15, 0.105),
      h = c(132, 172, 225, 262, 288, 292)
    ),
    abundance = cs_route(
      "gold",
      l = c(0.80, 0.66, 0.52, 0.40, 0.28, 0.20),
      c = c(0.16, 0.19, 0.19, 0.165, 0.15, 0.105),
      h = c(68, 42, 16, -15, -75, -70)
    ),
    cv = cs_route(
      "gold",
      l = c(0.80, 0.66, 0.52, 0.40, 0.28, 0.20),
      c = c(0.10, 0.04, 0.03, 0.07, 0.13, 0.10),
      h = c(97, 95, 240, 268, 283, 290)
    )
  ),
  classic = list(
    label = "5. Classic atlas",
    about = "gold to navy through green and blue, to brown through orange, to black through grey",
    prob = cs_route(
      "gold",
      l = c(0.85, 0.76, 0.66, 0.54, 0.42, 0.30, 0.20),
      c = c(0.17, 0.15, 0.12, 0.11, 0.13, 0.14, 0.10),
      h = c(116, 148, 185, 228, 252, 263, 266)
    ),
    abundance = cs_route(
      "gold",
      l = c(0.80, 0.68, 0.56, 0.44, 0.32, 0.20),
      c = c(0.17, 0.17, 0.15, 0.12, 0.085, 0.06),
      h = c(76, 56, 46, 41, 38, 35)
    ),
    cv = cs_route(
      "gold",
      l = c(0.80, 0.66, 0.52, 0.40, 0.28, 0.20),
      c = c(0.08, 0.02, 0.006, 0.006, 0.006, 0.006),
      h = rep(96, 6)
    )
  )
)

cs_guides <- c(
  "prob",
  "abundance",
  "cv"
)

cs_guide_names <- c(
  prob = "Probability of occurrence",
  abundance = "Relative abundance",
  cv = "CV of probability of occurrence"
)

cs_legend_titles <- c(
  prob = "Prob. of\noccurrence",
  abundance = "Relative\nabundance",
  cv = "CV of prob.\nof occurrence"
)

# ---- colour helpers ---------------------------------------------------------

cs_oklch <- function(hex){
  farver::convert_colour(
    farver::decode_colour(hex),
    from = "rgb",
    to = "oklch"
  )
}

# distance between colours: Euclidean in OKLab x 100, the measure the
# palette checks use (2 is about the smallest difference anyone can see)
cs_de <- function(a, b){
  A <- farver::convert_colour(
    farver::decode_colour(a),
    from = "rgb",
    to = "oklab"
  )
  B <- farver::convert_colour(
    farver::decode_colour(b),
    from = "rgb",
    to = "oklab"
  )
  sqrt(rowSums((A - B)^2)) * 100
}

srgb_to_linear <- function(x){
  ifelse(
    x <= 0.04045,
    x / 12.92,
    ((x + 0.055) / 1.055)^2.4
  )
}

linear_to_srgb <- function(x){
  x <- pmin(pmax(x, 0), 1)
  ifelse(
    x <= 0.0031308,
    12.92 * x,
    1.055 * x^(1 / 2.4) - 0.055
  )
}

# a rough projector in a lit room: the brightness boost clips pale tints to
# white, room light lifts the blacks, and colours lose a fifth of their
# chroma. Takes and returns a matrix of sRGB values in 0-1, one row per colour
cs_projector_rgb <- function(
    rgb,
    boost = 1.2,
    lift = 0.08,
    chroma = 0.8
){
  lin <- pmin(srgb_to_linear(rgb) * boost, 1)
  lin <- lift + (1 - lift) * lin
  lch <- farver::convert_colour(
    linear_to_srgb(lin) * 255,
    from = "rgb",
    to = "oklch"
  )
  lch[, "c"] <- lch[, "c"] * chroma
  farver::convert_colour(
    lch,
    from = "oklch",
    to = "rgb"
  ) / 255
}

# Machado, Oliveira and Fernandes (2009), severity 1, as colorspace uses
cs_cvd_matrix <- list(
  deutan = matrix(
    c(
      0.367322, 0.860646, -0.227968,
      0.280085, 0.672501, 0.047413,
      -0.011820, 0.042940, 0.968881
    ),
    nrow = 3,
    byrow = TRUE
  ),
  protan = matrix(
    c(
      0.152286, 1.052583, -0.204868,
      0.114503, 0.786281, 0.099216,
      -0.003882, -0.048116, 1.051998
    ),
    nrow = 3,
    byrow = TRUE
  )
)

# simulate a view of sRGB colours (rows of a 0-1 matrix)
cs_simulate_rgb <- function(
    rgb,
    view = c("normal", "deutan", "protan", "projector", "grey")
){
  view <- match.arg(view)
  switch(
    view,
    normal = rgb,
    deutan = ,
    protan = linear_to_srgb(
      srgb_to_linear(rgb) %*% t(cs_cvd_matrix[[view]])
    ),
    projector = cs_projector_rgb(rgb),
    grey = {
      lch <- farver::convert_colour(
        rgb * 255,
        from = "rgb",
        to = "oklch"
      )
      lch[, "c"] <- 0
      farver::convert_colour(
        lch,
        from = "oklch",
        to = "rgb"
      ) / 255
    }
  )
}

cs_simulate <- function(
    hex,
    view = "normal"
){
  rgb <- cs_simulate_rgb(
    farver::decode_colour(hex) / 255,
    view = view
  )
  farver::encode_colour(
    pmin(pmax(rgb, 0), 1) * 255
  )
}

# ---- ramps ------------------------------------------------------------------

# whether OKLCH colours (a matrix with columns l, c, h) lie inside sRGB.
# farver clamps its RGB output to 0-255, so it cannot tell; this converts to
# linear sRGB with Ottosson's OKLab matrices instead
cs_in_gamut <- function(
    lch,
    tol = 1e-4
){
  a <- lch[, "c"] * cos(lch[, "h"] * pi / 180)
  b <- lch[, "c"] * sin(lch[, "h"] * pi / 180)
  lms <- cbind(
    lch[, "l"] + 0.3963377774 * a + 0.2158037573 * b,
    lch[, "l"] - 0.1055613458 * a - 0.0638541728 * b,
    lch[, "l"] - 0.0894841775 * a - 1.2914855480 * b
  )^3
  to_rgb <- matrix(
    c(
      4.0767416621, -3.3077115913, 0.2309699292,
      -1.2684380046, 2.6097574011, -0.3413193965,
      -0.0041960863, -0.7034186147, 1.7076147010
    ),
    nrow = 3,
    byrow = TRUE
  )
  rgb <- lms %*% t(to_rgb)
  rowSums(rgb < -tol | rgb > 1 + tol) == 0
}

# the largest chroma that fits sRGB at each lightness and hue, by bisection
cs_max_chroma <- function(
    l,
    h
){
  lo <- rep(0, length(l))
  hi <- rep(0.4, length(l))
  for (k in 1:30) {
    mid <- (lo + hi) / 2
    fits <- cs_in_gamut(
      cbind(
        l = l,
        c = mid,
        h = h %% 360
      )
    )
    lo[fits] <- mid[fits]
    hi[!fits] <- mid[!fits]
  }
  lo
}

# a route of OKLCH control points (cs_route()) as n colours, light to dark:
# lightness falls evenly, chroma and hue follow smooth curves through the
# points (monotone between them, so no overshoot), and where a colour falls
# outside sRGB its chroma is cut until it fits
cs_custom_colours <- function(
    spec,
    n = 1001
){
  L <- seq(
    max(spec$l),
    min(spec$l),
    length.out = n
  )
  lch <- cbind(
    l = L,
    c = pmax(
      stats::splinefun(
        spec$l,
        spec$c,
        method = "monoH.FC"
      )(L),
      0
    ),
    h = stats::splinefun(
      spec$l,
      spec$h,
      method = "monoH.FC"
    )(L) %% 360
  )
  in_gamut <- cs_in_gamut
  # the largest share of the asked chroma that fits, by bisection
  lo <- ifelse(in_gamut(lch), 1, 0)
  hi <- rep(1, n)
  for (k in 1:25) {
    mid <- (lo + hi) / 2
    m <- lch
    m[, "c"] <- lch[, "c"] * mid
    fits <- in_gamut(m)
    lo[fits] <- mid[fits]
    hi[!fits] <- mid[!fits]
  }
  lch[, "c"] <- lch[, "c"] * lo
  rgb <- farver::convert_colour(
    lch,
    from = "oklch",
    to = "rgb"
  )
  farver::encode_colour(
    pmin(pmax(rgb, 0), 255)
  )
}

# a palette as n colours, light to dark: a viridisLite option, an
# hcl.colors() palette, or a route of control points
cs_palette_colours <- function(
    pal,
    n = 1001
){
  if (is.data.frame(pal)) {
    return(
      cs_custom_colours(
        pal,
        n = n
      )
    )
  }
  viridis_options <- c(
    "mako",
    "rocket",
    "viridis",
    "magma",
    "inferno",
    "plasma",
    "cividis"
  )
  cols <- if (pal %in% viridis_options) {
    viridisLite::viridis(
      n,
      option = pal
    )
  } else {
    grDevices::hcl.colors(
      n,
      palette = pal
    )
  }
  L <- cs_oklch(cols)[, "l"]
  if (L[1] < L[n]) {
    cols <- rev(cols)
  }
  cols
}

# the part of a palette between two lightnesses (OKLCH L, 0-1), from the
# shared light end at `light` to a dark colour at `end` (or the palette's own
# darkest colour, if it stops short), resampled to n colours: enough that
# ggplot's interpolation between them follows the hue route
cs_ramp <- function(
    pal,
    light = 0.90,
    end = 0.20,
    n = 25
){
  cols <- cs_palette_colours(pal)
  L <- cs_oklch(cols)[, "l"]
  i0 <- which(L <= light)[1]
  i1 <- utils::tail(which(L >= end), 1)
  if (is.na(i0)) i0 <- 1
  if (!length(i1)) i1 <- length(cols)
  grDevices::colorRampPalette(
    cols[i0:i1],
    space = "Lab"
  )(n)
}

# the ramp proper of one map type of a scheme, low to high, without the zero
# grey
cs_ramp_colours <- function(
    scheme,
    guide
){
  s <- cs_schemes[[scheme]]
  if (scheme == "current") {
    return(s[[guide]])
  }
  cs_ramp(s[[guide]])
}

# where a value sits on the colour bar (0-1, after the scale's transform)
cs_bar_position <- function(
    x,
    guide,
    stretch,
    limits,
    log_floor = 1e-3
){
  tr <- cs_transform(guide, stretch)
  if (tr == "log10") {
    x <- pmax(x, log_floor)
    limits[1] <- log_floor
  }
  f <- switch(
    tr,
    identity = identity,
    sqrt = sqrt,
    log10 = log10
  )
  pmin(
    pmax(
      (f(x) - f(limits[1])) / (f(limits[2]) - f(limits[1])),
      0
    ),
    1
  )
}

# colours and their positions on the colour bar for one map type of a scheme,
# drawn on a given scale: the zero grey at 0, blending into the ramp's first
# tint by the value cs_blend gives. The current scheme is its two colours
cs_scale_colours <- function(
    scheme,
    guide,
    stretch = FALSE,
    limits = c(0, 1)
){
  ramp <- cs_ramp_colours(
    scheme,
    guide
  )
  if (scheme == "current") {
    return(
      list(
        colours = ramp,
        values = c(0, 1),
        zero = ramp[1]
      )
    )
  }
  b <- cs_bar_position(
    cs_blend[[guide]],
    guide,
    stretch,
    limits
  )
  list(
    colours = c(cs_zero, ramp),
    values = c(
      0,
      b + (1 - b) * seq(0, 1, length.out = length(ramp))
    ),
    zero = cs_zero
  )
}

# the colour a value gets, as the fill scale draws it (ggplot interpolates
# between the colours in CIELAB)
cs_value_colour <- function(
    x,
    scheme,
    guide,
    stretch = FALSE,
    limits
){
  sc <- cs_scale_colours(
    scheme,
    guide,
    stretch = stretch,
    limits = limits
  )
  scales::pal_gradient_n(
    sc$colours,
    values = sc$values
  )(
    cs_bar_position(
      x,
      guide,
      stretch,
      limits
    )
  )
}

# what "stretched" means for each map type: square root for probability, log
# for abundance; CV stays linear
cs_transform <- function(
    guide,
    stretch
){
  if (!stretch || guide == "cv") {
    return("identity")
  }
  switch(
    guide,
    prob = "sqrt",
    abundance = "log10"
  )
}

# shared colour-bar limits for a map type, from all species' layers, as
# distplotlist() sets them
cs_limits <- function(
    r,
    guide,
    stretch = FALSE
){
  switch(
    guide,
    prob = c(0, 1),
    cv = c(0, 1),
    abundance = abundance_limits(
      r,
      log_scale = cs_transform("abundance", stretch) == "log10"
    )
  )
}

# ---- maps -------------------------------------------------------------------

# one species' map in a scheme: distplot() with the fill scale swapped. Same
# title, legend titles, caps ("≥") and log floor ("≤") as distplot()
cs_map <- function(
    r,
    sp,
    scheme,
    guide = c("prob", "abundance", "cv"),
    stretch = FALSE,
    limits,
    maxcell = 5e5,
    log_floor = 1e-3,
    legend = TRUE
){

  guide <- match.arg(guide)

  layer <- terra::subset(
    r,
    sp
  )

  tr <- cs_transform(
    guide,
    stretch
  )

  if (tr == "log10") {
    limits[1] <- log_floor
    layer <- terra::clamp(
      layer,
      lower = log_floor,
      values = TRUE
    )
  }

  capped_top <- guide %in% c("abundance", "cv") && tr != "log10"

  breaks <- switch(
    tr,
    identity = if (guide == "prob") {
      seq(0, 1, by = 0.25)
    } else {
      pretty(limits)
    },
    sqrt = c(0, 0.01, 0.05, 0.1, 0.25, 0.5, 1),
    log10 = unique(
      c(
        10^seq(
          ceiling(log10(limits[1])),
          floor(log10(limits[2]))
        ),
        limits[2]
      )
    )
  )

  breaks <- breaks[breaks >= limits[1] & breaks <= limits[2]]

  labeller <- function(x){
    lab <- as.character(signif(x, 2))
    top <- capped_top & !is.na(x) & x >= limits[2] * (1 - 1e-9)
    bottom <- tr == "log10" & !is.na(x) & x <= limits[1] * (1 + 1e-9)
    lab[top] <- paste0("≥", lab[top])
    lab[bottom] <- paste0("≤", lab[bottom])
    lab
  }

  sc <- cs_scale_colours(
    scheme,
    guide,
    stretch = stretch,
    limits = limits
  )

  fill_scale <- scale_fill_gradientn(
    colours = sc$colours,
    values = sc$values,
    limits = limits,
    oob = scales::squish,
    breaks = breaks,
    labels = labeller,
    transform = tr,
    na.value = "transparent",
    name = cs_legend_titles[[guide]],
    guide = if (legend) "colourbar" else "none"
  )

  ggplot() +
    geom_spatraster(
      data = layer,
      maxcell = maxcell
    ) +
    fill_scale +
    theme_void() +
    labs(
      title = bquote(italic(.(paste0("Anopheles ", sp))))
    ) +
    cs_theme()

}

cs_theme <- function(){
  theme(
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    legend.background = element_rect(
      fill = "white",
      colour = NA
    ),
    text = element_text(
      colour = "black"
    )
  )
}

cs_map_list <- function(
    r,
    scheme,
    guide,
    stretch = FALSE,
    maxcell = 5e5
){
  limits <- cs_limits(
    r,
    guide,
    stretch
  )
  sapply(
    names(r),
    function(sp){
      cs_map(
        r,
        sp,
        scheme = scheme,
        guide = guide,
        stretch = stretch,
        limits = limits,
        maxcell = maxcell
      )
    },
    simplify = FALSE
  )
}

# the featured panel of make_distribution_panels_featured() (the four main
# vectors large across the top, the other 14 in two rows of 8 below, the
# colour bar in the last cells). Writes `file`
cs_panel_featured <- function(
    plots,
    file,
    featured = cs_featured,
    small_size = 2
){

  others <- setdiff(names(plots), featured)
  ncol <- 2 * length(featured)
  n_small_rows <- ceiling(length(others) / ncol)
  n_empty <- n_small_rows * ncol - length(others)
  area <- LETTERS[seq_len(length(featured) + length(others) + (n_empty > 0))]

  design <- paste(
    c(
      rep(
        paste(
          rep(area[seq_along(featured)], each = 2),
          collapse = ""
        ),
        2
      ),
      vapply(
        split(
          c(
            area[length(featured) + seq_along(others)],
            rep(utils::tail(area, 1), n_empty)
          ),
          ceiling(seq_len(n_small_rows * ncol) / ncol)
        ),
        paste,
        character(1),
        collapse = ""
      )
    ),
    collapse = "\n"
  )

  panels <- c(
    lapply(
      plots[featured],
      function(p){
        p + theme(plot.title = element_text(size = 12))
      }
    ),
    lapply(
      plots[others],
      function(p){
        p + theme(plot.title = element_text(size = 8))
      }
    ),
    if (n_empty > 0) list(patchwork::guide_area())
  )

  # a longer colour bar than the default, so the labels of a stretched scale,
  # bunched at the low end, don't touch
  p <- patchwork::wrap_plots(
    panels,
    design = design,
    guides = "collect"
  ) &
    cs_theme() &
    theme(
      legend.key.height = unit(0.75, "cm")
    )

  dir.create(
    dirname(file),
    recursive = TRUE,
    showWarnings = FALSE
  )

  ggsave(
    filename = file,
    plot = p,
    width = ncol * small_size,
    height = (2 + n_small_rows) * small_size,
    dpi = 300,
    units = "in",
    bg = "white"
  )

  file

}

# ---- images -----------------------------------------------------------------

# a PNG as another viewer would see it, downsampled by `step` (every step-th
# pixel), written to `out`
cs_simulate_png <- function(
    file,
    out,
    view,
    step = 2
){
  img <- png::readPNG(file)
  img <- img[
    seq(1, dim(img)[1], by = step),
    seq(1, dim(img)[2], by = step),
    1:3
  ]
  d <- dim(img)
  rgb <- matrix(
    img,
    ncol = 3
  )
  # map unique colours only: the maps have far fewer colours than pixels
  k <- round(rgb * 255)
  key <- k[, 1] * 65536 + k[, 2] * 256 + k[, 3]
  u <- !duplicated(key)
  sim <- cs_simulate_rgb(
    rgb[u, , drop = FALSE],
    view = view
  )
  sim <- pmin(pmax(sim, 0), 1)
  rgb <- sim[match(key, key[u]), , drop = FALSE]
  dir.create(
    dirname(out),
    recursive = TRUE,
    showWarnings = FALSE
  )
  png::writePNG(
    array(rgb, dim = d),
    out
  )
  out
}
