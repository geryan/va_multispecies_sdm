# Alternative scales for the abundance maps, in Iris (Periwinkle). On the log
# scale from 0.001 to >=5 the low-density species look fairly dense across the
# board; these are the alternatives. Run from the project root:
#   Rscript extras/colour_schemes/brand/06_abundance_scales.R
# Writes to brand_out_dir/abundance_scales/:
# - panel_<option>.png: the featured panel of all 18 species on each scale
# - sheet.png: four species (two main, two secondary) on every scale
# - positions.csv: how far up the bar each species' cells sit on each scale
# - abundance_scales_deck.pptx: the deck
# ~4 min.
#
# All scales run to the same cap (>=5, the linear scale's) and draw zero as the
# paper. The log base alone changes nothing on the map: log2(x) is log10(x)
# times a constant, so on the same range every cell gets the same colour; only
# the legend labels differ. What sets how dense low values look is where the
# bar starts (the log floor) and the shape of the stretch. A lower floor
# makes low values look denser, not sparser: each decade added below pushes
# every value above it further up the bar.

source("extras/colour_schemes/brand/brand.R")

library(officer)

out_dir <- file.path(brand_out_dir, "abundance_scales")
dir.create(
  out_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

lambda <- tar_read(pred_lambda)
land <- brand_land(lambda)
cap <- brand_limits(lambda, "abundance")[2]

cube_root <- scales::trans_new(
  "cube_root",
  transform = function(x) sign(x) * abs(x)^(1 / 3),
  inverse = function(x) x^3
)

# each option: a label, the transform, the bottom of the bar (a floor below
# which cells are drawn as zero, for the logs), and legend breaks
scale_options <- list(
  linear = list(
    label = "Linear, 0 to ≥5 (as now)",
    transform = "identity",
    floor = 0,
    breaks = 0:5
  ),
  sqrt = list(
    label = "Square root, 0 to ≥5",
    transform = "sqrt",
    floor = 0,
    breaks = c(0, 0.1, 0.5, 1, 2, 5)
  ),
  cube_root = list(
    label = "Cube root, 0 to ≥5",
    transform = cube_root,
    floor = 0,
    breaks = c(0, 0.01, 0.1, 0.5, 1, 5)
  ),
  pseudo_log = list(
    label = "Pseudo-log (linear below 0.01, log above), 0 to ≥5",
    transform = scales::transform_pseudo_log(
      sigma = 0.01,
      base = 10
    ),
    floor = 0,
    breaks = c(0, 0.01, 0.1, 1, 5)
  ),
  log10_1e2 = list(
    label = "Log10, ≤0.01 to ≥5 (raised floor)",
    transform = "log10",
    floor = 1e-2,
    breaks = c(1e-2, 1e-1, 0.5, 1, 5)
  ),
  log10_1e3 = list(
    label = "Log10, ≤0.001 to ≥5 (proposed last round)",
    transform = "log10",
    floor = 1e-3,
    breaks = c(1e-3, 1e-2, 1e-1, 1, 5)
  ),
  log2_1e3 = list(
    label = "Log2, ≤0.001 to ≥5 (same colours as log10; labels in powers of 2)",
    transform = "log2",
    floor = 1e-3,
    breaks = c(1e-3, 2^c(-8, -6, -4, -2, 0), 5)
  ),
  log10_1e4 = list(
    label = "Log10, ≤0.0001 to ≥5",
    transform = "log10",
    floor = 1e-4,
    breaks = c(1e-4, 1e-3, 1e-2, 1e-1, 1, 5)
  ),
  log10_1e5 = list(
    label = "Log10, ≤0.00001 to ≥5",
    transform = "log10",
    floor = 1e-5,
    breaks = c(1e-5, 1e-4, 1e-3, 1e-2, 1e-1, 1, 5)
  )
)

as_trans <- function(t){
  if (is.character(t)) scales::as.transform(t) else t
}

option_map <- function(
    sp,
    option,
    title = bquote(italic(.(paste0("Anopheles ", sp)))),
    legend = TRUE
){
  o <- scale_options[[option]]
  layer <- terra::subset(lambda, sp)
  is_log <- o$floor > 0
  if (is_log) {
    layer <- terra::clamp(
      layer,
      lower = o$floor,
      values = TRUE
    )
  }
  lim <- c(o$floor, cap)
  labeller <- function(x){
    lab <- format(signif(x, 2), scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
    top <- !is.na(x) & x >= lim[2] * (1 - 1e-9)
    bottom <- is_log & !is.na(x) & x <= lim[1] * (1 + 1e-9)
    lab[top] <- paste0("≥", lab[top])
    lab[bottom] <- paste0("≤", lab[bottom])
    lab
  }
  ramp <- brand_ramp("iris", "abundance")
  ggplot() +
    geom_spatraster(
      data = layer,
      maxcell = 5e5
    ) +
    geom_spatvector(
      data = land,
      fill = NA,
      colour = utils::tail(ramp, 1),
      linewidth = 0.12
    ) +
    scale_fill_gradientn(
      colours = ramp,
      limits = lim,
      transform = o$transform,
      breaks = o$breaks,
      labels = labeller,
      oob = scales::squish,
      na.value = "transparent",
      name = "Relative\nabundance",
      guide = if (legend) "colourbar" else "none"
    ) +
    theme_void() +
    labs(title = title) +
    cs_theme()
}

# ---- where cells sit on each bar --------------------------------------------

main <- cs_featured
bar_position <- function(x, option){
  o <- scale_options[[option]]
  tr <- as_trans(o$transform)
  x <- pmin(pmax(x, o$floor), cap)
  (tr$transform(x) - tr$transform(o$floor)) / (tr$transform(cap) - tr$transform(o$floor))
}
v <- terra::values(lambda)
positions <- bind_rows(
  lapply(
    names(scale_options),
    function(op){
      bind_rows(
        lapply(
          colnames(v),
          function(sp){
            x <- v[, sp]
            x <- x[!is.na(x) & x > 0]
            tibble(
              option = op,
              species = sp,
              group = if (sp %in% main) "main" else "secondary",
              median = bar_position(stats::median(x), op),
              p90 = bar_position(stats::quantile(x, 0.9), op)
            )
          }
        )
      )
    }
  )
)
write.csv(
  positions,
  file.path(out_dir, "positions.csv"),
  row.names = FALSE
)
summary_tab <- positions |>
  group_by(option, group) |>
  summarise(
    median = stats::median(median),
    p90 = stats::median(p90),
    .groups = "drop"
  ) |>
  tidyr::pivot_wider(
    names_from = group,
    values_from = c(median, p90)
  ) |>
  mutate(option = factor(option, names(scale_options))) |>
  arrange(option)
print(summary_tab |> mutate(across(where(is.numeric), \(x) round(100 * x))))

# ---- the sheet: four species on every scale ---------------------------------

sheet_species <- c("gambiae", "funestus", "coustani", "pharoensis")
cells <- list()
for (op in names(scale_options)) {
  for (k in seq_along(sheet_species)) {
    sp <- sheet_species[k]
    cells[[paste(op, sp)]] <- option_map(
      sp,
      op,
      title = if (op == names(scale_options)[1]) bquote(italic(.(paste0("An. ", sp)))) else NULL,
      legend = k == length(sheet_species)
    ) +
      theme(
        plot.title = element_text(size = 14),
        legend.key.height = unit(0.9, "cm"),
        legend.text = element_text(size = 8),
        legend.title = element_blank()
      )
  }
}
rows <- lapply(
  names(scale_options),
  function(op){
    wrap_plots(
      cells[paste(op, sheet_species)],
      nrow = 1
    ) +
      plot_annotation(title = scale_options[[op]]$label)
  }
)
ggsave(
  file.path(out_dir, "sheet.png"),
  wrap_plots(
    lapply(rows, wrap_elements),
    ncol = 1
  ),
  width = 14,
  height = 3.3 * length(rows),
  dpi = 130,
  bg = "white",
  limitsize = FALSE
)
message("sheet done")

# ---- featured panels --------------------------------------------------------

for (op in names(scale_options)) {
  plots <- sapply(
    names(lambda),
    function(sp){
      option_map(sp, op)
    },
    simplify = FALSE
  )
  cs_panel_featured(
    plots,
    file.path(out_dir, sprintf("panel_%s.png", op))
  )
  message(op, " panel done")
}

# ---- deck -------------------------------------------------------------------

src <- readLines("extras/colour_schemes/04_deck.R")
eval(parse(text = src[
  grep("^slide_w <- 13.333", src):(grep("^scale_label <- c\\(", src) - 1)
]))

pct <- function(op, col){
  round(100 * summary_tab[[col]][summary_tab$option == op])
}

template <- widescreen_template(file.path(tempdir(), "wide.pptx"))
deck <- read_pptx(template)

deck <- add_slide(deck, layout = "Blank", master = "Office Theme")
deck <- text_box(
  deck,
  "Abundance: alternative scales",
  top = 0.6,
  size = 32,
  colour = "#222222",
  height = 0.8,
  bold = TRUE
)
deck <- text_box(
  deck,
  c(
    "All in Iris (Periwinkle), all to the same cap (5 and above), zero drawn as the paper. Only the scale changes.",
    "The log base alone changes nothing: log2 is log10 times a constant, so on the same range every cell gets the same colour and only the labels differ. What sets how dense low values look is where the bar starts and the shape of the stretch. A lower floor makes low values look denser, not sparser: each tenfold band added at the bottom pushes everything above it up the bar.",
    "How far up the bar the cells sit (median over species of each species' median non-zero cell; main vectors / secondary species):"
  ),
  top = 1.5,
  size = 17,
  colour = "#444444",
  height = 2.2
)
deck <- text_box(
  deck,
  vapply(
    names(scale_options),
    function(op){
      sprintf(
        "%s:  %d%% / %d%%",
        scale_options[[op]]$label,
        pct(op, "median_main"),
        pct(op, "median_secondary")
      )
    },
    character(1)
  ),
  top = 3.9,
  size = 15,
  colour = "#333333",
  height = 3.3
)

deck <- image_slide(
  deck,
  file.path(out_dir, "sheet.png"),
  "Two main vectors (gambiae, funestus) and two secondary species (coustani, pharoensis) on every scale",
  half = FALSE
)

for (op in names(scale_options)) {
  deck <- image_slide(
    deck,
    file.path(out_dir, sprintf("panel_%s.png", op)),
    sprintf("Relative abundance  |  %s", scale_options[[op]]$label)
  )
}

out <- file.path(out_dir, "abundance_scales_deck.pptx")
print(deck, target = out)
message(out, ": ", length(deck), " slides, ", round(file.size(out) / 1e6, 1), " MB")
