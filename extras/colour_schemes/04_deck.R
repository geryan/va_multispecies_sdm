# A 16:9 test deck of the colour schemes, to project in the room where the
# maps will be shown. Run from the project root after 01-03:
#   Rscript extras/colour_schemes/04_deck.R
# Writes cs_out_dir/colour_scheme_test_deck.pptx: one figure per slide, the
# schemes of each figure on neighbouring slides, so flipping back and forth
# compares them. Images are halved to 2400 px wide, still more than a
# projector shows.

source("extras/colour_schemes/schemes.R")

library(officer)

# the recommended families, which get simulation slides
recommended <- c(
  "gold_ink",
  "inferno"
)

slide_w <- 13.333
slide_h <- 7.5

# officer's template is 4:3; the same file with a 16:9 slide size
widescreen_template <- function(out){
  src <- system.file(
    "template",
    "template.pptx",
    package = "officer"
  )
  dir <- tempfile("pptx_")
  utils::unzip(
    src,
    exdir = dir
  )
  pres <- file.path(dir, "ppt", "presentation.xml")
  xml <- paste(
    readLines(pres, warn = FALSE),
    collapse = "\n"
  )
  xml <- sub(
    '<p:sldSz[^>]*/>',
    '<p:sldSz cx="12192000" cy="6858000"/>',
    xml
  )
  writeLines(xml, pres)
  out <- normalizePath(out, mustWork = FALSE)
  old <- setwd(dir)
  on.exit(setwd(old))
  utils::zip(
    out,
    files = list.files(".", recursive = TRUE, all.files = TRUE),
    flags = "-r9Xq"
  )
  out
}

# width and height of a PNG, from its header
png_dim <- function(f){
  con <- file(f, "rb")
  on.exit(close(con))
  b <- as.integer(readBin(con, "raw", 24))
  c(
    w = sum(b[17:20] * 256^(3:0)),
    h = sum(b[21:24] * 256^(3:0))
  )
}

# a PNG at half size, each pixel the mean of a 2 x 2 block
half_png <- function(f, out){
  img <- png::readPNG(f)[, , 1:3]
  rows <- seq(1, 2 * floor(dim(img)[1] / 2), by = 2)
  cols <- seq(1, 2 * floor(dim(img)[2] / 2), by = 2)
  small <- (img[rows, cols, ] + img[rows + 1, cols, ] + img[rows, cols + 1, ] + img[rows + 1, cols + 1, ]) / 4
  dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
  png::writePNG(small, out)
  out
}

text_box <- function(deck, lines, top, size, colour, height = 0.5, bold = FALSE){
  ph_with(
    deck,
    value = do.call(
      block_list,
      lapply(
        lines,
        function(l){
          fpar(
            ftext(
              l,
              fp_text(
                font.size = size,
                color = colour,
                bold = bold
              )
            )
          )
        }
      )
    ),
    location = ph_location(
      left = 0.4,
      top = top,
      width = slide_w - 0.8,
      height = height
    )
  )
}

image_slide <- function(deck, img, title, half = TRUE){
  deck <- add_slide(
    deck,
    layout = "Blank",
    master = "Office Theme"
  )
  deck <- text_box(
    deck,
    title,
    top = 0.12,
    size = 16,
    colour = "#222222"
  )
  if (half) {
    img <- half_png(
      img,
      file.path(tempdir(), "deck", basename(img))
    )
  }
  d <- png_dim(img)
  aspect <- d[["w"]] / d[["h"]]
  w <- min(slide_w - 0.3, 6.7 * aspect)
  h <- w / aspect
  ph_with(
    deck,
    external_img(img),
    location = ph_location(
      left = (slide_w - w) / 2,
      top = 0.7 + (6.75 - h) / 2,
      width = w,
      height = h
    )
  )
}

scale_label <- c(
  prob_stretched = "square-root scale",
  prob_linear = "linear scale (as now)",
  abundance_stretched = "log scale",
  abundance_linear = "linear scale (as now)",
  cv_linear = "linear scale (as now)"
)

template <- widescreen_template(file.path(tempdir(), "wide.pptx"))
deck <- read_pptx(template)

deck <- add_slide(deck, layout = "Blank", master = "Office Theme")
deck <- text_box(
  deck,
  "Map colour families: test deck",
  top = 2.0,
  size = 36,
  colour = "#222222",
  height = 0.9,
  bold = TRUE
)
deck <- text_box(
  deck,
  c(
    "The current probability, abundance and CV colours, and five alternative families: three from the viridisLite palettes, two built here.",
    "In each family the three ramps start from the same or a similar light colour and fall in lightness together, by complementary routes; labels say which map is which.",
    "Judged first on how many values a normal-sighted viewer can tell apart along the bar, and on low values standing out from the masked grey and the white slide; then on the same for colour-blind viewers and on a projector.",
    "Each figure appears once per scheme, on neighbouring slides: flip back and forth to compare. Stretched scales: probability on a square root, abundance on a log scale; CV stays linear.",
    "Masked land is grey80 in the new families. Maps of the 2026-11-22 fit; deck made 2 December 2026."
  ),
  top = 3.1,
  size = 18,
  colour = "#444444",
  height = 3.2
)

deck <- add_slide(deck, layout = "Blank", master = "Office Theme")
deck <- text_box(
  deck,
  "Recommendation",
  top = 0.5,
  size = 28,
  colour = "#222222",
  height = 0.7,
  bold = TRUE
)
# the numbers on the recommendation slide, from the metric files
rng <- read.csv(file.path(cs_out_dir, "metrics_range.csv"))
bg <- read.csv(file.path(cs_out_dir, "metrics_background.csv"))
sec <- read.csv(file.path(cs_out_dir, "metrics_secondary.csv"))
pts <- read.csv(file.path(cs_out_dir, "point_colour_suggestions.csv"))
whole <- function(scheme, guide){
  rng$whole[rng$scheme == scheme & rng$guide == guide & rng$view == "normal"]
}
light_vs_mask <- function(scheme, views){
  min(bg$vs_mask[bg$scheme == scheme & bg$view %in% views])
}
new_sec <- sec[sec$scheme != "current" & sec$view == "normal", ]
bar_share <- function(guide){
  100 * median(new_sec$bar_share_median[new_sec$guide == guide & !new_sec$stretch])
}
span_range <- function(stretch, guide = c("prob", "abundance")){
  range(new_sec$span_median[new_sec$stretch == stretch & new_sec$guide %in% guide])
}
span <- function(scheme, guide){
  new_sec$span_median[new_sec$scheme == scheme & new_sec$guide == guide & new_sec$stretch]
}
three <- function(scheme){
  sprintf(
    "%.1f, %.1f and %.1f",
    whole(scheme, "prob"),
    whole(scheme, "abundance"),
    whole(scheme, "cv")
  )
}
# the smallest colour change in a tenth of a bar, over views and map types
tenth_floor <- function(scheme, guide = cs_guides){
  min(rng$tenth_min[rng$scheme == scheme & rng$guide %in% guide])
}
pair <- function(scheme){
  x <- pts[pts$scheme == scheme, ]
  sprintf("%s presences with %s absences", x$present, x$absent)
}

deck <- text_box(
  deck,
  c(
    "First choice: 4. Gold and ink. Low values are gold in every map and the highest the same near-black indigo; probability runs through green, teal and blue, abundance through orange, red and crimson, CV through stone and slate.",
    sprintf(
      "   The most colour change along the probability and abundance bars, level with mako on CV: %s dE (inferno set %s; viridis set %s; now %s); the most for colour-blind viewers on probability and abundance; every tenth of every bar changes by at least %.1f dE in every view (plasma: %.1f).",
      three("gold_ink"),
      three("inferno"),
      three("viridis"),
      three("current"),
      tenth_floor("gold_ink"),
      tenth_floor("viridis", "abundance")
    ),
    sprintf(
      "   For the secondary species it gains little: on the stretched scales their range spans %.1f dE on probability and %.1f on abundance, against %.1f and %.1f in the inferno set. Most of the extra change is higher up the bars, where the main vectors sit.",
      span("gold_ink", "prob"),
      span("gold_ink", "abundance"),
      span("inferno", "prob"),
      span("inferno", "abundance")
    ),
    sprintf(
      "Second choice: 2. Inferno set (viridis, inferno, cividis), if a published palette is preferred: nearly as good for the secondary species on the stretched scales, and inferno's weakest tenth holds %.1f dE where plasma, in the viridis set, blurs to %.1f for protanopes. Viridis and cividis stop short of near-black, so they change less along the probability and CV bars.",
      tenth_floor("inferno", "abundance"),
      tenth_floor("viridis", "abundance")
    ),
    sprintf(
      "Not mako and rocket: their pale low ends sit %.1f dE from the masked grey (%.1f for colour-blind viewers), so the secondary species fade into it.",
      light_vs_mask("mako_rocket", "normal"),
      light_vs_mask("mako_rocket", c("deutan", "protan"))
    ),
    sprintf(
      "Use the stretched scales. On the linear scales the secondary species' values fill the bottom %.1f%% of the probability bar and %.1f%% of the abundance bar, where no ramp changes by more than %.1f dE; the square-root and log scales give them %.1f–%.1f.",
      bar_share("prob"),
      bar_share("abundance"),
      span_range(FALSE)[2],
      span_range(TRUE)[1],
      span_range(TRUE)[2]
    ),
    sprintf(
      "Masked land in grey80, not grey90, which a projector washes out to the white of the slide. New point colours: the yellow absences vanish on a gold or yellow low end; %s stay visible in every view.",
      pair("gold_ink")
    ),
    "Details and numbers: extras/colour_schemes/README.md"
  ),
  top = 1.3,
  size = 15,
  colour = "#333333",
  height = 6
)

deck <- image_slide(
  deck,
  file.path(cs_out_dir, "palettes_overview.png"),
  "The current scheme and five families: colour bars, with colour-blind, projector and greyscale views",
  half = FALSE
)

for (figure in names(scale_label)) {
  guide <- sub("_.*", "", figure)
  for (scheme in names(cs_schemes)) {
    deck <- image_slide(
      deck,
      file.path(
        cs_out_dir,
        "panels",
        sprintf("panel_%s_%s.png", figure, scheme)
      ),
      sprintf(
        "%s, %s  |  %s",
        cs_guide_names[[guide]],
        scale_label[[figure]],
        cs_schemes[[scheme]]$label
      )
    )
  }
}

halves <- c(
  "current, 1, 2",
  "3, 4, 5"
)

for (scale in c("linear", "stretched")) {
  for (k in 1:2) {
    deck <- image_slide(
      deck,
      file.path(
        cs_out_dir,
        "species",
        "slides",
        sprintf("species_coustani_%s_%d.png", scale, k)
      ),
      sprintf(
        "One secondary species: An. coustani, %s  |  schemes %s",
        if (scale == "linear") "linear scales (as now)" else "square-root and log scales",
        halves[k]
      )
    )
  }
}

for (sp in c("coustani", "funestus")) {
  for (k in 1:2) {
    deck <- image_slide(
      deck,
      file.path(
        cs_out_dir,
        "points",
        "slides",
        sprintf("points_%s_%d.png", sp, k)
      ),
      sprintf(
        "Point colours: An. %s records  |  schemes %s  |  white keys don't show on white",
        sp,
        halves[k]
      )
    )
  }
}

for (scheme in c("current", recommended)) {
  deck <- image_slide(
    deck,
    file.path(cs_out_dir, "simulated", sprintf("sim_%s.png", scheme)),
    sprintf(
      "As seen with deuteranopia and on a projector (rough)  |  %s",
      cs_schemes[[scheme]]$label
    ),
    half = FALSE
  )
}

out <- file.path(cs_out_dir, "colour_scheme_test_deck.pptx")
print(deck, target = out)
message(out, ": ", length(deck), " slides, ", round(file.size(out) / 1e6, 1), " MB")
