# Colour checks of the families in schemes.R, and the palette overview figure.
# Run from the project root: Rscript extras/colour_schemes/01_metrics.R
# (~40 s; reads pred_p, pred_lambda and pred_cv from the store).
#
# Distances are Euclidean in OKLab x 100 ("dE"; about 2 is the smallest
# difference anyone can see). Each is computed for normal vision, both
# red-green deficiencies (Machado et al. 2009, full severity) and a rough
# projector. Writes to cs_out_dir:
# - palettes_overview.png: each family's three colour bars in those views and
#   in greyscale
# - metrics_background.csv: the light end of each ramp against the masked
#   grey and against white
# - secondary_upper.csv: each secondary species' 90th percentile of
#   probability and abundance, over the cells where it is predicted at all
# - metrics_secondary.csv: each secondary species' upper cells against the
#   masked grey, and how much colour change their values span
# - metrics_range.csv: the colour change along each whole bar, and in its
#   smallest and largest tenth
# - metrics_viridislite.csv: every viridisLite option but turbo, cut as the
#   ramps are: colour change, weakest tenth, light end against the masked grey
#   and white
# - metrics_ramps.csv: the no-rainbow checks of each ramp
# - metrics_family.csv: how alike a family's three ramps are
# - metrics_mask.csv: grey90 (the masked grey now), grey85 and grey80 (the
#   new families' masked grey), against white and the light ends
# - scheme_colours.csv: the stops of each new ramp
# - metrics_points.csv, point_colour_suggestions.csv: point colours on the
#   probability maps

source("extras/colour_schemes/schemes.R")

dir.create(
  cs_out_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

r <- list(
  prob = tar_read(pred_p),
  abundance = tar_read(pred_lambda),
  cv = tar_read(pred_cv)
)

secondary <- setdiff(
  names(r$prob),
  cs_featured
)

views <- c(
  "normal",
  "deutan",
  "protan",
  "projector"
)

# colours at positions t (0-1) along the ramp proper, from its first tint to
# the top of the bar, as ggplot draws them (interpolated in CIELAB)
ramp_at <- function(scheme, guide, t){
  scales::pal_gradient_n(
    cs_ramp_colours(scheme, guide)
  )(t)
}

# the colour change travelled along a ramp (its stops, low to high) between
# positions a and b
stops_path <- function(stops, a = 0, b = 1, view = "normal", n = 200){
  cols <- cs_simulate(
    scales::pal_gradient_n(stops)(seq(a, b, length.out = n)),
    view
  )
  lab <- farver::convert_colour(
    farver::decode_colour(cols),
    from = "rgb",
    to = "oklab"
  )
  sum(sqrt(rowSums(diff(lab)^2))) * 100
}

path_de <- function(scheme, guide, a = 0, b = 1, view = "normal", n = 200){
  stops_path(
    cs_ramp_colours(scheme, guide),
    a,
    b,
    view,
    n
  )
}

# where a value sits on the ramp proper: its place on the bar, less the part
# of the bar the zero grey blends over (none in the current scheme)
ramp_position <- function(x, scheme, guide, stretch, limits){
  pos <- cs_bar_position(
    x,
    guide,
    stretch,
    limits
  )
  b <- if (scheme == "current") {
    0
  } else {
    cs_bar_position(
      cs_blend[[guide]],
      guide,
      stretch,
      limits
    )
  }
  pmin(
    pmax(
      (pos - b) / (1 - b),
      0
    ),
    1
  )
}

new_schemes <- setdiff(
  names(cs_schemes),
  "current"
)

# ---- against the background -------------------------------------------------

white <- "#FFFFFF"

background <- expand.grid(
  scheme = names(cs_schemes),
  guide = cs_guides,
  view = views,
  stringsAsFactors = FALSE
) |>
  as_tibble() |>
  rowwise() |>
  mutate(
    light_end = ramp_at(scheme, guide, 0),
    vs_mask = cs_de(
      cs_simulate(light_end, view),
      cs_simulate(cs_scale_colours(scheme, guide)$zero, view)
    ),
    vs_white = cs_de(
      cs_simulate(light_end, view),
      cs_simulate(white, view)
    )
  ) |>
  ungroup() |>
  mutate(
    across(c(vs_mask, vs_white), \(x) round(x, 1))
  )

write.csv(
  background,
  file.path(cs_out_dir, "metrics_background.csv"),
  row.names = FALSE
)

# ---- the secondary species --------------------------------------------------

# each secondary species' 90th percentile over the cells where it is predicted
# at all (value > 0): the value its top tenth of cells reach
upper <- lapply(
  r[c("prob", "abundance")],
  function(x){
    v <- terra::values(x[[secondary]])
    apply(
      v,
      2,
      function(z){
        stats::quantile(
          z[!is.na(z) & z > 0],
          0.9,
          names = FALSE
        )
      }
    )
  }
)

write.csv(
  tibble(
    species = secondary,
    prob = upper$prob,
    abundance = upper$abundance
  ),
  file.path(cs_out_dir, "secondary_upper.csv"),
  row.names = FALSE
)

# vs_mask: how far the colour of those upper cells sits from the masked grey.
# span: the colour change from the first tint up to that colour, the room
# there is to show differences within the species' range; share: span as a
# share of the change along the whole bar
secondary_metrics <- expand.grid(
  scheme = names(cs_schemes),
  guide = c("prob", "abundance"),
  stretch = c(FALSE, TRUE),
  view = views,
  stringsAsFactors = FALSE
) |>
  as_tibble() |>
  rowwise() |>
  mutate(
    limits = list(cs_limits(r[[guide]], guide, stretch)),
    vs_mask = list(
      cs_de(
        cs_simulate(
          cs_value_colour(
            upper[[guide]],
            scheme = scheme,
            guide = guide,
            stretch = stretch,
            limits = limits
          ),
          view
        ),
        cs_simulate(
          rep(cs_scale_colours(scheme, guide)$zero, length(secondary)),
          view
        )
      )
    ),
    t90 = list(ramp_position(upper[[guide]], scheme, guide, stretch, limits)),
    span = list(
      vapply(
        t90,
        function(b){
          path_de(scheme, guide, 0, b, view, n = 100)
        },
        numeric(1)
      )
    ),
    whole = path_de(scheme, guide, 0, 1, view),
    vs_mask_median = median(vs_mask),
    vs_mask_min = min(vs_mask),
    bar_share_median = median(t90),
    span_median = median(span),
    span_min = min(span),
    span_share_median = median(span) / whole
  ) |>
  ungroup() |>
  select(scheme, guide, stretch, view, vs_mask_median, vs_mask_min, bar_share_median, span_median, span_min, span_share_median) |>
  mutate(
    across(c(vs_mask_median, vs_mask_min, span_median, span_min), \(x) round(x, 1)),
    across(c(bar_share_median, span_share_median), \(x) round(x, 3))
  )

write.csv(
  secondary_metrics,
  file.path(cs_out_dir, "metrics_secondary.csv"),
  row.names = FALSE
)

# ---- across the range -------------------------------------------------------

range_metrics <- expand.grid(
  scheme = names(cs_schemes),
  guide = cs_guides,
  view = views,
  stringsAsFactors = FALSE
) |>
  as_tibble() |>
  rowwise() |>
  mutate(
    whole = path_de(scheme, guide, 0, 1, view),
    tenths = list(
      vapply(
        0:9,
        function(k){
          path_de(scheme, guide, k / 10, (k + 1) / 10, view, n = 40)
        },
        numeric(1)
      )
    ),
    tenth_min = min(tenths),
    tenth_max = max(tenths)
  ) |>
  ungroup() |>
  select(-tenths) |>
  mutate(
    across(where(is.numeric), \(x) round(x, 1))
  )

write.csv(
  range_metrics,
  file.path(cs_out_dir, "metrics_range.csv"),
  row.names = FALSE
)

# ---- the viridisLite options ------------------------------------------------

# every viridisLite palette but turbo (a rainbow), cut as the families' ramps
# are (L 0.90 to 0.20, or the palette's own darkest colour): the colour change
# it holds, its weakest tenth, and how far its light end sits from the masked
# grey and from white
viridis_options <- c(
  "viridis",
  "plasma",
  "inferno",
  "magma",
  "cividis",
  "mako",
  "rocket"
)

option_ramps <- lapply(
  setNames(viridis_options, viridis_options),
  cs_ramp
)

viridislite <- expand.grid(
  option = viridis_options,
  view = views,
  stringsAsFactors = FALSE
) |>
  as_tibble() |>
  rowwise() |>
  mutate(
    light_end = option_ramps[[option]][1],
    dark_end = utils::tail(option_ramps[[option]], 1),
    dark_lightness = round(cs_oklch(dark_end)[, "l"], 2),
    whole = stops_path(
      option_ramps[[option]],
      view = view
    ),
    tenth_min = min(
      vapply(
        0:9,
        function(k){
          stops_path(option_ramps[[option]], k / 10, (k + 1) / 10, view, n = 40)
        },
        numeric(1)
      )
    ),
    vs_mask = cs_de(
      cs_simulate(light_end, view),
      cs_simulate(cs_zero, view)
    ),
    vs_white = cs_de(
      cs_simulate(light_end, view),
      cs_simulate(white, view)
    )
  ) |>
  ungroup() |>
  mutate(
    across(c(whole, tenth_min, vs_mask, vs_white), \(x) round(x, 1))
  )

write.csv(
  viridislite,
  file.path(cs_out_dir, "metrics_viridislite.csv"),
  row.names = FALSE
)

# ---- no rainbow: the ramp checks --------------------------------------------

# lightness_falls: lightness only falls from low to high values (checked at 21
# points). hue_turn: how far round the colour wheel the ramp travels, counted
# where the colour has chroma (a ramp through grey jumps across it).
# peak_chroma: the most saturated point
hue_turn <- function(cols){
  lch <- cs_oklch(cols)
  h <- lch[lch[, "c"] > 0.03, "h"]
  if (length(h) < 2) {
    return(0)
  }
  d <- diff(h)
  d <- ((d + 180) %% 360) - 180
  abs(sum(d))
}

ramp_checks <- expand.grid(
  scheme = names(cs_schemes),
  guide = cs_guides,
  stringsAsFactors = FALSE
) |>
  as_tibble() |>
  rowwise() |>
  mutate(
    light_end = ramp_at(scheme, guide, 0),
    dark_end = ramp_at(scheme, guide, 1),
    lightness_falls = all(diff(cs_oklch(ramp_at(scheme, guide, seq(0, 1, length.out = 21)))[, "l"]) < 0),
    hue_turn = round(hue_turn(ramp_at(scheme, guide, seq(0, 1, length.out = 201)))),
    peak_chroma = round(max(cs_oklch(ramp_at(scheme, guide, seq(0, 1, length.out = 201)))[, "c"]), 3)
  ) |>
  ungroup()

write.csv(
  ramp_checks,
  file.path(cs_out_dir, "metrics_ramps.csv"),
  row.names = FALSE
)

# ---- the colours ------------------------------------------------------------

# each new ramp's 25 stops, low to high, as the maps use them, with the grey
# of masked cells and zero, which blends into the first stop by the values in
# cs_blend: what distplot() would need
stops <- expand.grid(
  scheme = new_schemes,
  guide = cs_guides,
  stringsAsFactors = FALSE
) |>
  as_tibble() |>
  rowwise() |>
  mutate(
    hex = list(cs_ramp_colours(scheme, guide))
  ) |>
  ungroup() |>
  tidyr::unnest_longer(
    hex,
    indices_to = "stop"
  ) |>
  mutate(
    zero = cs_zero,
    blend = unname(cs_blend[guide])
  )

write.csv(
  stops,
  file.path(cs_out_dir, "scheme_colours.csv"),
  row.names = FALSE
)

# ---- one family -------------------------------------------------------------

# light_ends, dark_ends: the largest dE between the three ramps' first or last
# colours. lightness_gap: the largest difference in lightness (x 100) between
# the three ramps at the same point of the bar, over 21 points
max_pairwise <- function(cols){
  max(
    cs_de(cols[1], cols[2]),
    cs_de(cols[1], cols[3]),
    cs_de(cols[2], cols[3])
  )
}

family <- tibble(
  scheme = names(cs_schemes)
) |>
  rowwise() |>
  mutate(
    light_ends = max_pairwise(vapply(cs_guides, \(g) ramp_at(scheme, g, 0), character(1))),
    dark_ends = max_pairwise(vapply(cs_guides, \(g) ramp_at(scheme, g, 1), character(1))),
    lightness_gap = 100 * max(
      apply(
        sapply(
          cs_guides,
          function(g){
            cs_oklch(ramp_at(scheme, g, seq(0, 1, length.out = 21)))[, "l"]
          }
        ),
        1,
        function(x) diff(range(x))
      )
    )
  ) |>
  ungroup() |>
  mutate(
    across(where(is.numeric), \(x) round(x, 1))
  )

write.csv(
  family,
  file.path(cs_out_dir, "metrics_family.csv"),
  row.names = FALSE
)

# ---- the masked grey ---------------------------------------------------------

# a projector washes grey90 out to nearly white (the slide), so masked land
# and sea merge; darker greys hold. vs_light_ends: the smallest dE between a
# grey and the light ends of the new families, less mako and rocket, whose
# pale ends sit close to any light grey (metrics_background.csv).
# vs_secondary: the smallest, over the same families and both scales, of the
# median dE between
# a grey and the colour of the secondary species' upper cells on the
# probability map (mid-light greens on the square root scale come closest to
# a darker grey)
masks <- c(
  grey90 = "#E5E5E5",
  grey85 = "#D9D9D9",
  grey80 = "#CCCCCC"
)

mask_schemes <- setdiff(
  new_schemes,
  "mako_rocket"
)

light_ends <- unique(
  unlist(
    lapply(
      mask_schemes,
      function(s){
        vapply(cs_guides, \(g) ramp_at(s, g, 0), character(1))
      }
    )
  )
)

mask_metrics <- expand.grid(
  mask = names(masks),
  view = views,
  stringsAsFactors = FALSE
) |>
  as_tibble() |>
  rowwise() |>
  mutate(
    hex = masks[[mask]],
    vs_white = cs_de(
      cs_simulate(hex, view),
      cs_simulate(white, view)
    ),
    vs_light_ends = min(
      cs_de(
        cs_simulate(light_ends, view),
        cs_simulate(rep(hex, length(light_ends)), view)
      )
    ),
    vs_secondary = min(
      sapply(
        mask_schemes,
        function(s){
          sapply(
            c(FALSE, TRUE),
            function(st){
              cols <- cs_value_colour(
                upper$prob,
                scheme = s,
                guide = "prob",
                stretch = st,
                limits = c(0, 1)
              )
              median(
                cs_de(
                  cs_simulate(cols, view),
                  cs_simulate(rep(hex, length(cols)), view)
                )
              )
            }
          )
        }
      )
    )
  ) |>
  ungroup() |>
  mutate(
    across(c(vs_white, vs_light_ends, vs_secondary), \(x) round(x, 1))
  )

write.csv(
  mask_metrics,
  file.path(cs_out_dir, "metrics_mask.csv"),
  row.names = FALSE
)

# ---- point colours on the probability maps ---------------------------------

# now: what every map with records uses (make_distribution_plots() and
# render_species_pages() pass these; add_pa_points()'s own defaults, deep pink
# and grey80, are always overridden). black_white: presences that stand out,
# absences that stay quiet
point_sets <- list(
  now = c(present = "cadetblue2", absent = "yellow"),
  black_white = c(present = "black", absent = "white")
)

as_hex <- function(col){
  grDevices::rgb(
    t(grDevices::col2rgb(col)),
    maxColorValue = 255
  )
}

# add_pa_points() draws points at alpha 0.7, so what shows is the point colour
# mixed with the map beneath it
point_on <- function(point, under, alpha = 0.7){
  p <- farver::decode_colour(as_hex(point)) / 255
  u <- farver::decode_colour(under) / 255
  mix <- alpha * p[rep(1, nrow(u)), , drop = FALSE] + (1 - alpha) * u
  farver::encode_colour(mix * 255)
}

# smallest dE between a point and the map beneath, over the probability colour
# bar (masked grey included) and the given views
point_contrast <- function(point, scheme, views = c("normal", "deutan", "protan", "projector")){
  under <- ramp_at(scheme, "prob", seq(0, 1, by = 0.01))
  under <- c(cs_scale_colours(scheme, "prob")$zero, under)
  min(
    sapply(
      views,
      function(v){
        cs_de(
          cs_simulate(point_on(point, under), v),
          cs_simulate(under, v)
        )
      }
    )
  )
}

points <- expand.grid(
  scheme = names(cs_schemes),
  set = names(point_sets),
  point = c("present", "absent"),
  view = views,
  stringsAsFactors = FALSE
) |>
  as_tibble() |>
  rowwise() |>
  mutate(
    colour = point_sets[[set]][[point]],
    min_de = point_contrast(colour, scheme, view)
  ) |>
  ungroup() |>
  mutate(
    min_de = round(min_de, 1)
  )

write.csv(
  points,
  file.path(cs_out_dir, "metrics_points.csv"),
  row.names = FALSE
)

# point colours that stay visible on a scheme's probability map: the pair of
# candidates whose worst contrast (with the map, under normal vision, both
# red-green deficiencies and on a projector, and with each other) is largest
point_candidates <- c(
  "deeppink",
  "magenta",
  "red",
  "orangered",
  "#D55E00",
  "#E69F00",
  "gold",
  "yellow",
  "#F0E442",
  "white",
  "grey80",
  "grey50",
  "black",
  "cadetblue2",
  "cyan",
  "#56B4E9",
  "#0072B2",
  "#CC79A7",
  "darkorchid",
  "purple"
)

point_pair_score <- function(present, absent, scheme){
  under <- c(
    cs_scale_colours(scheme, "prob")$zero,
    ramp_at(scheme, "prob", seq(0, 1, by = 0.02))
  )
  apart <- min(
    sapply(
      views,
      function(v){
        cs_de(
          cs_simulate(point_on(present, under), v),
          cs_simulate(point_on(absent, under), v)
        )
      }
    )
  )
  min(
    point_contrast(present, scheme),
    point_contrast(absent, scheme),
    apart
  )
}

contrast_table <- expand.grid(
  scheme = names(cs_schemes),
  colour = point_candidates,
  stringsAsFactors = FALSE
) |>
  as_tibble() |>
  rowwise() |>
  mutate(
    contrast = point_contrast(colour, scheme)
  ) |>
  ungroup()

# pairs from each scheme's ten best single colours
point_suggestions <- contrast_table |>
  group_by(scheme) |>
  slice_max(contrast, n = 10) |>
  summarise(
    pairs = list(
      t(utils::combn(colour, 2))
    ),
    .groups = "drop"
  ) |>
  rowwise() |>
  mutate(
    scored = list(
      tibble(
        a = pairs[, 1],
        b = pairs[, 2]
      ) |>
        rowwise() |>
        mutate(
          score = point_pair_score(a, b, scheme),
          contrast_a = point_contrast(a, scheme),
          contrast_b = point_contrast(b, scheme)
        ) |>
        ungroup() |>
        slice_max(score, n = 1, with_ties = FALSE)
    )
  ) |>
  ungroup() |>
  select(scheme, scored) |>
  tidyr::unnest(scored) |>
  # the colour with more contrast marks presences
  mutate(
    present = if_else(contrast_a >= contrast_b, a, b),
    absent = if_else(contrast_a >= contrast_b, b, a),
    score = round(score, 1)
  ) |>
  select(scheme, present, absent, score)

write.csv(
  point_suggestions,
  file.path(cs_out_dir, "point_colour_suggestions.csv"),
  row.names = FALSE
)

# ---- palette overview -------------------------------------------------------

view_names <- c(
  normal = "Normal vision",
  deutan = "Deuteranopia",
  protan = "Protanopia",
  projector = "Projector (rough)",
  grey = "Greyscale"
)

strips <- expand.grid(
  scheme = names(cs_schemes),
  guide = cs_guides,
  view = names(view_names),
  x = seq(0, 1, length.out = 160),
  stringsAsFactors = FALSE
) |>
  as_tibble() |>
  group_by(scheme, guide, view) |>
  mutate(
    colour = cs_simulate(
      scales::pal_gradient_n(
        cs_scale_colours(scheme[1], guide[1])$colours,
        values = cs_scale_colours(scheme[1], guide[1])$values
      )(x),
      view[1]
    )
  ) |>
  ungroup() |>
  mutate(
    scheme = factor(
      scheme,
      levels = names(cs_schemes),
      labels = vapply(cs_schemes, `[[`, character(1), "label")
    ),
    guide = factor(
      guide,
      levels = rev(cs_guides),
      labels = rev(c("Probability", "Abundance", "CV"))
    ),
    view = factor(
      view,
      levels = names(view_names),
      labels = view_names
    )
  )

p <- ggplot(
  strips,
  aes(
    x = x,
    y = guide,
    fill = colour
  )
) +
  geom_tile(
    height = 0.85
  ) +
  scale_fill_identity() +
  facet_grid(
    scheme ~ view,
    switch = "y"
  ) +
  scale_x_continuous(
    breaks = NULL,
    expand = c(0, 0)
  ) +
  labs(
    x = NULL,
    y = NULL,
    title = "Colour families for the probability, abundance and CV maps",
    subtitle = "Each bar runs from the masked-cell grey (left edge) to the top of the scale; each family's three ramps start from the same or a similar light colour and fall in lightness together.\nSimulations: Machado et al. (2009) at full severity; the projector is a rough model (pale tints clipped, blacks lifted, less chroma)"
  ) +
  theme_minimal(
    base_size = 9
  ) +
  theme(
    panel.grid = element_blank(),
    strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold"),
    strip.placement = "outside",
    axis.text.y = element_text(size = 7),
    plot.subtitle = element_text(size = 7),
    plot.background = element_rect(fill = "white", colour = NA)
  )

ggsave(
  file.path(cs_out_dir, "palettes_overview.png"),
  p,
  width = 13,
  height = 7,
  dpi = 200
)

# ---- summary ----------------------------------------------------------------

options(width = 220)
wide <- function(d, value, id = c("scheme", "guide")){
  d |>
    tidyr::pivot_wider(
      id_cols = all_of(id),
      names_from = view,
      values_from = all_of(value)
    )
}
cat("\nLight end against the masked grey (dE)\n")
print(wide(background, "vs_mask"), n = Inf)
cat("\nLight end against white (dE)\n")
print(wide(background, "vs_white"), n = Inf)
cat("\nSecondary species: upper cells against the masked grey, median of 14 (dE)\n")
print(wide(secondary_metrics, "vs_mask_median", c("scheme", "guide", "stretch")) |> arrange(guide, stretch), n = Inf)
cat("\nSecondary species: colour change within their range (first tint to 90th percentile), median of 14 (dE)\n")
print(wide(secondary_metrics, "span_median", c("scheme", "guide", "stretch")) |> arrange(guide, stretch), n = Inf)
cat("\nSecondary species: median share of the bar below their 90th percentile (normal view)\n")
print(secondary_metrics |> filter(view == "normal") |> select(scheme, guide, stretch, bar_share_median, span_share_median) |> arrange(guide, stretch), n = Inf)
cat("\nColour change along the whole bar (dE)\n")
print(wide(range_metrics, "whole"), n = Inf)
cat("\nSmallest tenth of the bar (dE)\n")
print(wide(range_metrics, "tenth_min"), n = Inf)
cat("\nLargest tenth of the bar (dE)\n")
print(wide(range_metrics, "tenth_max"), n = Inf)
cat("\nRamp checks\n")
print(ramp_checks, n = Inf)
cat("\nFamily\n")
print(family, n = Inf)
cat("\nMasked greys\n")
print(mask_metrics, n = Inf)
cat("\nPoints (drawn at alpha 0.7): smallest dE between a point and the probability map beneath it\n")
print(
  points |>
    tidyr::pivot_wider(
      id_cols = c(scheme),
      names_from = c(set, point, view),
      values_from = min_de
    ),
  n = Inf
)
cat("\nSuggested point colours (worst contrast with the map, in four views, and with each other)\n")
print(
  point_suggestions,
  n = Inf
)
