# The recommended family as other viewers see it: colour blindness and
# desaturation. Run from the project root after 02:
#   Rscript extras/colour_schemes/brand/04_views.R
# Writes to brand_out_dir/views/:
# - bars_<family>.png: the three sibling ramps in every view
# - triptych_<species>_<family>_<view>.png: the triptychs of 02 in each view
# - sheet_<species>_<family>.png: those triptychs stacked, one row per view
# ~1 min.
#
# Views:
# - deuteranopia, protanopia and tritanopia at full severity (Machado,
#   Oliveira and Fernandes 2009). Deuteranomaly and protanomaly, the common
#   mild forms (about 1 man in 12 of northern European ancestry has one of the
#   red-green forms), sit between normal vision and these
# - half desaturated: OKLCH chroma halved, as a dull projector or a faded
#   print might show it
# - greyscale: chroma removed, lightness kept, as a greyscale printout

source("extras/colour_schemes/brand/brand.R")

family <- brand_recommended
views_dir <- file.path(brand_out_dir, "views")
dir.create(
  views_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

brand_views <- c(
  normal = "Normal vision",
  deutan = "Deuteranopia",
  protan = "Protanopia",
  tritan = "Tritanopia",
  desat = "Half desaturated",
  grey = "Greyscale"
)

tritan_matrix <- matrix(
  c(
    1.255528, -0.076749, -0.178779,
    -0.078411, 0.930809, 0.147602,
    0.004733, 0.691367, 0.303900
  ),
  nrow = 3,
  byrow = TRUE
)

# sRGB colours (rows of a 0-1 matrix) as seen in a view
brand_simulate_rgb <- function(
    rgb,
    view
){
  out <- switch(
    view,
    tritan = linear_to_srgb(
      srgb_to_linear(rgb) %*% t(tritan_matrix)
    ),
    desat = {
      lch <- farver::convert_colour(
        rgb * 255,
        from = "rgb",
        to = "oklch"
      )
      lch[, "c"] <- lch[, "c"] / 2
      farver::convert_colour(
        lch,
        from = "oklch",
        to = "rgb"
      ) / 255
    },
    cs_simulate_rgb(
      rgb,
      view = view
    )
  )
  pmin(pmax(out, 0), 1)
}

brand_simulate_hex <- function(
    hex,
    view
){
  farver::encode_colour(
    brand_simulate_rgb(
      farver::decode_colour(hex) / 255,
      view
    ) * 255
  )
}

# ---- bars -------------------------------------------------------------------

n <- 201
bars <- bind_rows(
  lapply(
    names(brand_views),
    function(v){
      bind_rows(
        lapply(
          brand_guides,
          function(g){
            tibble(
              view = brand_views[[v]],
              sibling = paste0(
                brand_families[[family]]$names[[g]],
                " (",
                brand_map_names[[g]],
                ")"
              ),
              x = seq(0, 1, length.out = n),
              hex = brand_simulate_hex(
                brand_ramp(family, g, n = n),
                v
              )
            )
          }
        )
      )
    }
  )
) |>
  mutate(
    view = factor(view, brand_views),
    sibling = factor(sibling, rev(unique(sibling)))
  )

p <- ggplot(bars, aes(x, sibling, fill = hex)) +
  geom_tile(height = 0.85) +
  scale_fill_identity() +
  facet_wrap(~view, ncol = 2) +
  scale_x_continuous(
    breaks = c(0, 1),
    labels = c("zero", "highest")
  ) +
  labs(
    title = paste(brand_families[[family]]$label, "as other viewers see it")
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    strip.text = element_text(hjust = 0, face = "bold", size = 12),
    plot.title = element_text(size = 16),
    plot.background = element_rect(fill = "white", colour = NA)
  )

ggsave(
  file.path(views_dir, sprintf("bars_%s.png", family)),
  p,
  width = 14,
  height = 7,
  dpi = 180,
  bg = "white"
)

# ---- triptychs --------------------------------------------------------------

# a PNG as seen in a view, mapping unique colours only
simulate_image <- function(
    img,
    view
){
  d <- dim(img)
  rgb <- matrix(
    img,
    ncol = 3
  )
  k <- round(rgb * 255)
  key <- k[, 1] * 65536 + k[, 2] * 256 + k[, 3]
  u <- !duplicated(key)
  sim <- brand_simulate_rgb(
    rgb[u, , drop = FALSE],
    view
  )
  array(
    sim[match(key, key[u]), , drop = FALSE],
    dim = d
  )
}

for (sp in c("funestus", "coustani")) {
  img <- png::readPNG(
    file.path(brand_out_dir, "triptychs", sprintf("triptych_%s_%s.png", sp, family))
  )[, , 1:3]
  rows <- list()
  for (v in names(brand_views)) {
    sim <- if (v == "normal") img else simulate_image(img, v)
    if (v != "normal") {
      png::writePNG(
        sim,
        file.path(views_dir, sprintf("triptych_%s_%s_%s.png", sp, family, v))
      )
    }
    # half size for the stacked sheet
    half <- sim[
      seq(1, dim(sim)[1], by = 2),
      seq(1, dim(sim)[2], by = 2),
    ]
    rows[[v]] <- wrap_elements(
      full = grid::rasterGrob(half)
    ) +
      labs(title = brand_views[[v]]) +
      theme(
        plot.title = element_text(size = 15, face = "bold")
      )
  }
  ggsave(
    file.path(views_dir, sprintf("sheet_%s_%s.png", sp, family)),
    wrap_plots(rows, ncol = 2),
    width = 20,
    height = 3 * 4.3,
    dpi = 150,
    bg = "white"
  )
  message(sp, " views done")
}
